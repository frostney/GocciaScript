unit Goccia.HostAPI;
{ The CLI host: what GocciaRunner and GocciaTestRunner give a script beyond the language. The API surfaces
  are JS preludes (prelude/host.js, prelude/testing.js) called with the natives they need from here; this unit
  installs them on the thread's realm, keeps what the host reads back, and reports a test file's results.

  The conformance host (goccia --test262) installs none of this: its realm keeps print, eval and the Annex B
  globals the CLIs leave out. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}

interface

uses
  SysUtils, Classes, Goccia.Core, Goccia.Capabilities, Goccia.ModuleResolver, Goccia.Builtins.Testing.Snapshots,
  Goccia.Promise;

type
  { an audited read decision of the read policy (the engine's Audit, gckReadFile); False when the audit sink failed }
  TGocciaReadAudit = function(Allow: Boolean; const Subject, Reason: string): Boolean of object;

{ the read capability over this thread's module graph (ADR 0122), as GocciaScript's loader judges it: a request's
  every host candidate, and the file it resolves to, is readable when no deny covers it and it is a literal import
  inside ProjectRoot or inside the node_modules package a literal bare import resolved in (for the package's own files
  too, whose literal imports stay in it), outside every .goccia cache there, or covered by a read grant; a refusal
  throws PermissionDenied naming the specifier. Off: no judgment. A sandbox's own files are never judged, nor are the
  loads a host makes for itself (Goccia.Modules TLoadRules). }
procedure SetReadPolicy(On: Boolean; const Caps: TGocciaCapabilities; const ProjectRoot: string;
  Audit: TGocciaReadAudit);
{ while On, what the host loads for a config (its module manifests, globals and host-environment modules) is read
  as the script's: the read policy judges it, and the modules it imports }
procedure SetGuestLoads(On: Boolean);
{ the directory of the config naming what is loaded next ('' none): inside its own tree that needs no grant }
procedure SetGuestScope(const Dir: string);
{ a file a config names, read under the read policy while guest loads are on: False with Err the refusal }
function GuestReadAllowed(const Path: UnicodeString; var Err: UnicodeString): Boolean;
{ the error the host's last failed load threw (a globals module's, a manifest's), taken: undefined for none }
function TakeHostError: TValue;

{ the host's globals on this thread's realm (after EngineInit): the const Goccia, and the conformance host's
  extras removed; TestMode lists the test runner's globals in Goccia.runtimeGlobals. Bare: GocciaScriptLoaderBare's
  surface, the core engine without a runtime (Goccia, DOMException, atob, btoa, PermissionDenied and the conformance
  host's print; no console, performance, timers, web APIs or host modules). AnnexB keeps the conformance host's
  Annex B globals escape and unescape (B.2.1.1, B.2.1.2) in this realm and every realm made after it }
function InstallHostGlobals(ShadowRealm, TestMode: Boolean; const ConfigJson: UnicodeString;
  var Err: UnicodeString; ExposeTimers: Boolean = True; Bare: Boolean = False; AnnexB: Boolean = False): Boolean;
{ after InstallHostGlobals, a further realm of the engine with the host's web globals of its own (console, URL, the
  encoders, structuredClone, performance, EventTarget and its events, Blob, Headers, Response): R its index
  (Goccia.VM SwitchRealm), the running realm unchanged. It has neither timers nor fetch, whose queues are the first
  realm's, nor the Goccia object, and its imports load as the running realm's do. Rejected promises are the engine's:
  the first realm's unhandledrejection has them all. False with the exception pending when it could not be made: the
  host has no web globals to give it (a Bare one), there are too many realms, it does not fit under the memory limit,
  or a limit or the host has ended the run already. Making it charges no other limit of the run, as no deferred set-up
  does (Goccia.VM RunSetup). A realm lives as long as its engine does }
function CreateHostRealm(var R: Integer): Boolean;
{ the heap limit when none is given: half the memory available to the process, at most 8 GB (700 MB on a 32-bit
  build) }
function DefaultHeapCeiling: Int64;

const
  { console output's object inspection depth (--inspect-depth): the default, and the deepest it may be set }
  DEFAULT_INSPECT_DEPTH = 5;
  MAX_INSPECT_DEPTH = 64;
{ this thread's console inspection depth: ADepth levels, 1 to MAX_INSPECT_DEPTH (0 or less: the default) }
procedure SetInspectDepth(ADepth: Integer);

type
  { a console line with the method that wrote it (log, warn, error, ...), in place of writing it to stdout }
  TConsoleSink = procedure(const Method, Line: UnicodeString) of object;
{ this thread's console sink (nil: lines go to stdout) }
procedure SetConsoleSink(Sink: TConsoleSink);
type
  { told of a promise rejected with Reason that nothing had handled once the ready promise callbacks and the rejection
    events had run. False, with an exception pending, ends the run }
  TRejectionSink = function(Reason: TValue): Boolean of object;
{ this thread's sink of unhandled rejections (nil: none); each rejection it is given is the host's from then on. AHolds:
  the promises that the host holds, which it is not told of (Goccia.Promise THostHolds) }
procedure SetRejectionSink(Sink: TRejectionSink; AHolds: THostHolds);
{ the resolver of this thread's imports: a host's, configured with its import map, aliases and node_modules grant
  (Goccia.Modules.Resolver, not owned); nil for the plain one, which resolves relative and absolute paths only }
procedure SetHostResolver(R: TModuleResolver);
{ the REPL's display of V (host.js replFormat, Goccia.REPL.Formatter's rules), with ANSI colors when Color; False
  with an exception pending when a getter it ran threw }
function ReplFormat(V: TValue; Color: Boolean; var Text: UnicodeString): Boolean;
type
  { a host's refusal of an import by its capability policy (a provider package or node_modules the import
    capability does not grant), raised from the host resolver's grant: the resolution throws the host realm's
    PermissionDenied "<Capability>: <Scope>" with Suggestion, as GocciaScript's ThrowPermissionDenied does }
  EGocciaPermissionDenied = class(Exception)
  public
    Capability, Scope, Suggestion: string;
    constructor CreateDenied(const ACapability, AScope, ASuggestion: string);
  end;
type
  { whether Path is a file of a materialized provider package reached as that package: resolved through its
    import-map entry (PackageRoot its root) or imported by one of its own files (ImportingFile); such a file is
    pinned and verified as it loads, so the import grant covers it without a read grant (ADR 0122) }
  TProviderGraphCheck = function(const Path, ImportingFile, PackageRoot: string): Boolean of object;
{ this thread's provider package check (nil: none) }
procedure SetProviderGraphCheck(Check: TProviderGraphCheck);
{ frees this thread's module resolution state (the plain resolver, the specifiers each module was first imported
  by): an engine's teardown, so the next engine on the thread starts without them }
procedure HostModulesDone;
{ what the last failed resolution tried, taken: a path (EModuleNotFound's ResolvedCandidatePath), or the address for a
  relative import in a virtual module; '' for none }
function TakeResolveCandidate: UnicodeString;
{ globals injection, after InstallHostGlobals: Text, a data file's (Ext its extension: .json; .json5 and .jsonc;
  .toml; .yaml and .yml), is parsed by that format's parser into an object whose own enumerable properties become
  const global bindings (Goccia.VM InjectGlobalBinding); False with Err the message when the text does not parse, is
  not an object, or a name is refused }
function InjectDataGlobals(const Text, Ext, Path: UnicodeString; var Err: UnicodeString): Boolean;
{ one global from ValueText read as JSON, or as that string when it is not JSON (--global name=value) }
function InjectInlineGlobal(const Name, ValueText: UnicodeString; var Err: UnicodeString): Boolean;
{ virtual modules (docs/virtual-modules.md), after InstallHostGlobals: a config file's "modules" (a module map, a
  manifest path or an array of them) and "module" (one definition string or an array of them); a manifest file (a
  module map in JSON, JSON5, TOML or YAML); one definition, "address=source", or address= followed by a JSON descriptor. Relative
  addresses and paths resolve from the declaring file's directory (Base for a definition). False with Err. }
function DefineConfigVirtualModules(const ConfigPath: UnicodeString; var Err: UnicodeString): Boolean;
{ the same for a config the host has read already (a pipe, which cannot be read again): Bytes are its contents, and
  ConfigPath names its format and the directory its relative paths resolve from }
function DefineConfigVirtualModulesFromBytes(const ConfigPath: UnicodeString; const Bytes: RawByteString;
  var Err: UnicodeString): Boolean;
function DefineManifestVirtualModules(const ManifestPath: UnicodeString; var Err: UnicodeString): Boolean;
function DefineInlineVirtualModule(const Definition, Base: UnicodeString; var Err: UnicodeString): Boolean;
{ the config's manifest, or the config it extends, that a spent limit stopped since the last call, and '' for none:
  the file a set-up step names as the one that spent it (TGocciaEngine.SetupAbortFile) }
function TakeAbortedSetUpFile: UnicodeString;
{ whether a host data file's parse (a globals file, a manifest, a config, a --global value) failed since the last call
  while the memory limit refused it: a refusal no script could catch (TGocciaEngine.EndSetUp) }
function TakeDataRefused: Boolean;
type
  { A fresh list of alternating export names and values in the requesting realm. False with a pending error. }
  TNativeModuleFactory = function(var ExportList: TValue): Boolean of object;
function DefineNativeModule(const Specifier: UnicodeString; Factory: TNativeModuleFactory;
  var Err: UnicodeString): Boolean;
type
  { what a host supplies a module with: the module's JavaScript source text; a bytecode file (CompileArtifact's bytes,
    loaded and checked against the engine's settings as an imported .gbc file is); that the module comes later, which
    imports wait for until SupplyModule or ResumeImports; that it cannot be had, for the reason ErrorMessage gives; or
    that there is no such module, which the import then says as it says it for any other name }
  TModuleProviderAnswerKind = (mpaSource, mpaBytecode, mpaLater, mpaFailed, mpaUnknown);
  TModuleProviderAnswer = record
    Kind: TModuleProviderAnswerKind;
    Source: UnicodeString;
    Bytecode: TBytes;
    { mpaFailed: the error the imports get, an Error unless ErrorName is TypeError, RangeError, SyntaxError,
      ReferenceError, URIError or EvalError }
    ErrorName, ErrorMessage: UnicodeString;
  end;
  { Specifier's module, asked for when it is first imported. False with a pending error. }
  TModuleProvider = function(const Specifier: UnicodeString; var Answer: TModuleProviderAnswer): Boolean of object;
  { the same for every name nothing else supplies, with the path or address of the module that imports it, '' for none }
  TModuleFallback = function(const Specifier, Importer: UnicodeString; var Answer: TModuleProviderAnswer): Boolean
    of object;
function DefineModuleProvider(const Specifier: UnicodeString; Provider: TModuleProvider;
  var Err: UnicodeString): Boolean;
{ the callback that supplies the modules whose names no mock, native module, provider, virtual module or resolver knows,
  nil for none. For a relative specifier in a module that is no file it comes before the resolver }
procedure SetModuleFallback(Fallback: TModuleFallback);
{ the answer for a module that a provider or the fallback said comes later: the imports that wait for it go on when the
  host's work runs next. False when none asked for it since, or it was answered already: the answer is dropped }
function SupplyModule(const Specifier: UnicodeString; const Answer: TModuleProviderAnswer): Boolean;
{ asks again for every module that comes later: each waiting import tries again, in a job of its own }
procedure ResumeImports;
{ a JavaScript or TypeScript module's exports: each named export a global (a globals module), or its default
  export the module map (a module manifest); the module is evaluated in this engine }
function InjectModuleGlobals(const Path: UnicodeString; var Err: UnicodeString): Boolean;
function DefineModuleManifestVirtualModules(const Path: UnicodeString; var Err: UnicodeString): Boolean;
{ a run starts, a script's or its tests': it has its whole budget of virtual timers }
procedure StartRunTimers;
threadvar
  { the script's clocks (Date, performance.now) go on by what its virtual timers wait (ADR 0426) }
  ClocksFollowTimers: Boolean;
{ a nested run ended whose timers waited Ms: the time of this engine's timers went on too }
procedure TimersPassed(Ms: Double);
{ the jobs the script queued, then the timers in due order on the virtual clock, each followed by the jobs it
  queued, until none is left (False: an uncaught exception, in Pending) }
function RunEventLoop: Boolean;
{ RunEventLoop, with Intervals the loop of the test runner's own pass: intervals run while a test waits, and a test
  (or a suite's callback) that waits on what nothing left can settle, or while the timers spend the limit, is told so
  (work.stalled) }
function RunEventLoopIn(Intervals: Boolean): Boolean;
{ whether a unit of a run of the tests waits to be told that nothing can settle what it waits on (work.stalled) }
function UnitWaits: Boolean;
type
  TEmbedderWork = class
  public
    function HasPending: Boolean; virtual; abstract;
    { A zero timeout pumps only ready work. A positive timeout bounds the wait for its next wake. }
    function Pump(TimeoutMs: Cardinal): Boolean; virtual; abstract;
    procedure Discard; virtual; abstract;
    { A test can abandon requests it started without affecting work already pending. }
    function Mark: QWord; virtual; abstract;
    procedure DiscardFrom(AMark: QWord); virtual; abstract;
  end;
procedure SetEmbedderWork(Work: TEmbedderWork);
procedure DiscardEmbedderWork;
type
  { a host's wake-up (TGocciaEngine.WakeHandle): Wake ends the engine's wait for pending work, the one under way or,
    when none is, the next. It may be called from any thread, and after the engine is freed }
  IGocciaWakeHandle = interface
    ['{5F0B6C0E-6E0B-4C0A-9E52-3C1B3B0B7A15}']
    procedure Wake;
  end;
  TWakeSignal = class(TInterfacedObject, IGocciaWakeHandle)
  private
    FEvent: PRTLEvent;
    FRequested: LongInt;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Wake;
    { whether it was asked for since the last Take, on the engine's thread }
    function Take: Boolean;
    property Event: PRTLEvent read FEvent;
  end;
  { the work an engine has left, for a host that runs it in steps (ADR 0359) }
  TPendingWork = record
    { whether something is left that a turn will run once its time or its answer comes }
    Any: Boolean;
    { whether the clock of a deterministic engine's timers waits for some of it, which ends in real time: as in a run, a
      fetch from outside the engine, the embedder's host work or an Atomics.waitAsync wait with a timeout, and a promise
      that the host settles (Goccia.Handles NewPromise), for which a run does not wait. A wait without a timeout may be
      a timer's to notify, and an import's module is the host's to supply }
    HoldsClock: Boolean;
    { the milliseconds until a turn has something to run by the clock: 0 now, -1 when nothing is timed. TimerMs is the
      timers', on their own clock, OutsideMs the rest's }
    TimerMs, OutsideMs: Double;
  end;
{ what is left; False when the look at the timers failed, as an entry that is being stopped does, which counts them as
  due }
function ReadPendingWork(out Work: TPendingWork): Boolean;
{ the timers follow the monotonic clock from here on (a host runs pending work in steps), or wait for a run, which moves
  their clock from one to the next }
function SetTimersPaced(On: Boolean): Boolean;
{ an entry that a limit or a stop request ended may have stopped inside a timer's callback: what that left half done in
  the timers is put right }
procedure RecoverTimers;
{ the promise callbacks that are ready, with the rejection events they bring and what those queue, until none is }
function RunReadyJobs: Boolean;
{ waits until a turn has something to run, Signal is set, TimeoutMs passed (negative: no bound) or the run's abort handle
  asks to stop; it does not wait when nothing is left. The run's time limit stands still meanwhile. ClockStands: the
  timers' clock is not paced (a deterministic engine), so no time passes unless Work.HoldsClock, and the clock moves by
  the wait instead. Signal is taken only by a wait, so a wake that came while there was none ends the next. False with an error pending: a limit, a stop request or the embedder's Pump }
function WaitForPendingWork(TimeoutMs: Int64; Signal: TWakeSignal; ClockStands: Boolean): Boolean;
{ one turn: the finished fetches, async waits, embedder work, promise callbacks, fetch tasks, FinalizationRegistry
  cleanups and timers that are ready when it starts, with the promise callbacks each brings. It waits for nothing, and
  what it starts waits for the next turn. False with an uncaught error pending; the work it had not come to stays }
function RunTurn: Boolean;
{ drops the work a run that failed or aborted left pending, while its limits are still in force: its jobs, the
  rejections it left but those that the host is still to hear of (ForgetRejections), its timers and intervals, fetch completions, the embedder's host work, Atomics.waitAsync waits
  and the FinalizationRegistry cleanup and registrations since WeakMark, so none of it runs in the engine's next run. The module evaluations it
  started after ModuleMark fail first (Goccia.Modules FailModuleEvaluationsSince), with the abort's error, or with
  Thrown, the value the run failed with. An entry point that reports only text (HasThrown False) has them fail with
  the thrown value it kept for the host (TakeHostError), else with an Error of FailText. }
procedure DiscardFailedRunWork(WeakMark, ModuleMark: Int64; Thrown: TValue; const FailText: UnicodeString = '';
  HasThrown: Boolean = True);
{ the test framework API (describe, test, expect, ...) as globals of this thread's realm }
function InstallTestingAPI(var Err: UnicodeString): Boolean;
{ the test file's vi.mock directives (Goccia.Vitest.MockHoist): each mock's module, served at the address its
  specifier resolves to ahead of the file there. Kept for the engine's next run of FileName, which hoists them
  (RunHoistedMocks) once its limits are armed: the hoisting reads the whole file, and the file's --timeout covers it }
procedure HoistTestMocks(const FileName: string; const Source: UnicodeString);
{ the run's side of HoistTestMocks (Goccia.Embed, after the run's limits are armed and before the entry compiles):
  the mocks HoistTestMocks kept for FileName registered, under the run's limits, and nothing when none were kept for
  it. False when the limits stopped the hoisting (Goccia.NativeLimits ECompileStopped), their abort recorded }
function RunHoistedMocks(const FileName: string): Boolean;
{ runs the suites the test file registered (after InstallTestingAPI) and the jobs they queue; Json their result
  (totalTests, passed, failed, skipped, assertions, failedTests), or False and Err the error that stopped
  them; Late the uncaught error the work the tests left ended with after the report (a timer's, a queued callback's,
  a cleanup's or host work's), which ends that work, or a queued callback's no unit took before it; '' for none. Late
  may be set when the report itself failed too (False, Err its error) }
function RunTestSuites(var Json, Err, Late: UnicodeString): Boolean;
{ the snapshots of this thread's test file (GocciaScript's Goccia.Builtins.Testing.Snapshots): its host (the .snap
  file and the inline edits) and update mode, before InstallTestingAPI; nil leaves the matchers without snapshots.
  TestSnapshotsDone frees the file's state (its host is reference counted). }
procedure SetTestSnapshots(const Host: IGocciaSnapshotHost; Mode: TGocciaSnapshotUpdateMode);
procedure TestSnapshotsDone;
threadvar
  { --test-timeout: each test's own deadline in milliseconds (0: none), before InstallTestingAPI }
  TestTimeoutMs: Int64;
  { --describe-timeout: each describe callback's deadline in milliseconds (0: none) }
  DescribeTimeoutMs: Int64;
  { the testing library prints its per-test lines (a failure's, a skipped or todo test's) on stdout, as
    GocciaTestRunner's reporter does outside a JSON run }
  TestReporterOn: Boolean;

type
  { one benchmark's result as prelude/microbench.js measured it (Goccia.Builtins.Benchmark's TBenchmarkResult), or
    the error that stopped it }
  TGocciaBenchEntry = record
    Suite, Name: UnicodeString;
    { a failed benchmark's thrown value as Goccia.Embed describes an uncaught one (TGocciaRunResult's fields): its text, and
      for an error its name, message, where it was made and the host's suggestion }
    Failed, ErrorIsError: Boolean;
    Error, ErrorName, ErrorText, ErrorFile, ErrorSuggestion: UnicodeString;
    ErrorLine, ErrorColumn: Integer;
    SummaryScope, BoxplotScope: Integer;
    Iterations: Int64;
    OpsPerSec, MeanMs, VariancePercentage, SetupMs, TeardownMs, MinOpsPerSec, MaxOpsPerSec: Double;
    SampleCount: Integer;
    MinSampleMs, P25Ms, MedianMs, P75Ms, P99Ms, P999Ms, MaxSampleMs: Double;
  end;
  TGocciaBenchEntries = array of TGocciaBenchEntry;
  { the progress line of the benchmark about to be measured (its 1-based index of the total) }
  TGocciaBenchProgress = procedure(const Suite, Name: UnicodeString; Index, Total: Integer);

{ the benchmark API (bench, group, run, summary, boxplot) as this thread's goccia:microbench module; the measurement
  settings from GOCCIA_BENCH_WARMUP, GOCCIA_BENCH_CALIBRATION_MS, GOCCIA_BENCH_CALIBRATION_BATCH and
  GOCCIA_BENCH_ROUNDS, as GocciaBenchmarkRunner reads them }
function InstallBenchmarkAPI(var Err: UnicodeString): Boolean;
{ measures the benchmarks the file registered (after InstallBenchmarkAPI), once each when Deterministic, and runs
  the jobs they queue: each one's result in Entries, their count and the run's duration, or False and Err the error
  that stopped them. A run the script made itself with run() of the same kind is reused. }
function RunBenchmarkSuites(Deterministic: Boolean; out Entries: TGocciaBenchEntries; out Total: Integer;
  out DurationNanoseconds: Int64; var Err: UnicodeString): Boolean;

threadvar
  { the progress line before each benchmark (nil: none), set before InstallBenchmarkAPI }
  BenchProgress: TGocciaBenchProgress;
  { Goccia.Embed's description of a benchmark's thrown value (set by RunBenchmarks) }
  BenchDescribeThrown: procedure(V: TValue; var E: TGocciaBenchEntry);

{ the engine's module resolver (an import map, aliases, node_modules, provider packages), else the plain one, which
  the host's set-up loads use (Goccia.Modules TLoadRules) }
function CurrentResolver: TModuleResolver;

implementation

uses
  Goccia.FileUtils, Math, Goccia.MemoryDetection, Generics.Collections, Goccia.Artifact, Goccia.LazySetup, Goccia.Builtins, Goccia.ObjModel, Goccia.Instructions, Goccia.VM, Goccia.Thrown, Goccia.Typed, Goccia.Modules, Goccia.Snapshot, Goccia.Atomics, Goccia.Shared, Goccia.Eval, Goccia.Weak, Goccia.HeapSnapshot,
  Goccia.DiagnosticPaths, Goccia.Spec.Data, Goccia.Version, Goccia.Platform, Goccia.URL.Parser, Goccia.SourcePipeline, Goccia.Vitest.MockHoist,
  Goccia.AST.Report, Goccia.FileExtensions, Goccia.TextSemantics, Goccia.StringHash, Goccia.TextEncoding, Goccia.HostSemver, Goccia.DataTree,
  Goccia.YAML, Goccia.TOML, Goccia.URI, Goccia.NativeLimits, Goccia.Modules.Virtual, Goccia.Packages.Address, Goccia.Error.Messages, Goccia.Error.Suggestions,
  Goccia.Fetch, Goccia.Sandbox, Goccia.SandboxVirtualFileSystem, Goccia.TimingUtils, Goccia.ThreadCleanupRegistry, Goccia.ConsoleStreams,
  Goccia.EngineFault, Generated.EncodingData, Goccia.RegExpV, Goccia.BigIntV,
  Goccia.NumberBits, Goccia.ThreadState, Goccia.Compiler, Goccia.Handles;

{ FPC 3.3.1 writes a call of a procedural threadvar as a direct call of the variable in its GNU assembler output
  (`call U_$...`, for the AFL build, -Aas): called through a local copy, it is called through a register }
procedure CallBenchProgress(const Suite, Name: UnicodeString; Index, Total: Integer);
var H: TGocciaBenchProgress;
begin
  H := BenchProgress;
  H(Suite, Name, Index, Total);
end;

procedure CallBenchDescribeThrown(V: TValue; var E: TGocciaBenchEntry);
var H: procedure(V: TValue; var E: TGocciaBenchEntry);
begin
  H := BenchDescribeThrown;
  H(V, E);
end;


{$I Goccia.Testing.inc}
{$I Goccia.Microbench.inc}
{$I Goccia.HostPrelude.inc}
{$I Goccia.VitestPrelude.inc}
{$I Goccia.UrlPrelude.inc}
{$I Goccia.WebPrelude.inc}
{$I Goccia.ModulesPrelude.inc}
{$I Goccia.ConsolePrelude.inc}
{$I Goccia.FetchPrelude.inc}
{$I Goccia.Json5Prelude.inc}
{$I Goccia.DelimitedPrelude.inc}
{$I Goccia.JsonlPrelude.inc}
{$I Goccia.SemverPrelude.inc}
{$I Goccia.AsyncHooksPrelude.inc}
{$I Goccia.EventsPrelude.inc}
{$I Goccia.TimersPrelude.inc}
{$I Goccia.DataTreePrelude.inc}
{$I Goccia.SandboxPrelude.inc}

type
  { Goccia.Modules's resolution as the hoister's resolver: a specifier resolves as it does in an import of the test
    file, by the run's aliases, import map, packages and permissions, from Base, the file's real path (ADR 0199) }
  TMockResolver = class
    Base: UnicodeString;
    function Resolve(const ASpecifier: string; out AAddress, ARealPath: string): Boolean;
  end;

  { a vi.mock module: the address its call names, which its record is kept under, the real path of the file there
    ('' without one) and its source }
  TMockModule = record
    Address, RealPath, Source: UnicodeString;
  end;

threadvar
  { the next resolution is of a mock's own specifier, and takes this: the file it names may be CommonJS, which no
    import would load }
  ResolvingMock: Boolean;

function TMockResolver.Resolve(const ASpecifier: string; out AAddress, ARealPath: string): Boolean;
var Address: UnicodeString;
begin
  ResolvingMock := True;
  try
    Address := ResolveModuleSpecifier(UnicodeString(ASpecifier), Base);
  finally
    ResolvingMock := False;
  end;
  { #0 first: a specifier that does not resolve, or that the run may not import. An import of it fails with that error
    itself, and one the host made (SetResolveError) is not this resolution's to throw }
  Result := (Address <> '') and (Address[1] <> #0);
  if not Result then
  begin
    SetResolveError(VUndefined);
    Exit;
  end;
  AAddress := string(Address);
  ARealPath := string(HostRealFilePath(Address));
end;

threadvar
  { the vi.mock modules by MockKey of their address and of the real path of their file, and by that path as it is
    (FindMock) }
  MockModules, MockFiles: TDictionary<UnicodeString, TMockModule>;
  { the name the test file the mocks were hoisted from was compiled under, which each mock module is compiled under
    too: its factory stands at the line and column it was written at there (Goccia.Vitest.MockHoist) }
  MockSourceName: UnicodeString;
  { the test file's real path, which a factory's import() and import.meta resolve from, as the rest of the file's do }
  MockImportBase: UnicodeString;
  { the test file HoistTestMocks keeps for the next run's RunHoistedMocks, and its source }
  HoistFile: string;
  HoistSource: UnicodeString;
  SharedV, LoadHostModuleV, FindHostModuleV: TValue;
  { the testing prelude's install function, its captures taken when the host's globals were installed (before any
    script ran); InstallTestingAPI calls it }
  TestingInstallV: TValue;

  FireNextV, DiscardTimersV, TimerQueue, TimerOneShots, TimerIntervals, TimerHostTasks, TimerRearmed,
    SettleTimersV: TValue;
  { the events prelude's shared.rejectionTask, which runs one rejection task (Goccia.Promise TakeRejectionTask):
    fires unhandledrejection for a list of promises, or rejectionhandled for one (ADR 0282) }
  RejectionTaskV: TValue;
  EventLoopRootedGen: Integer;
  TestApiV: TValue;
  TestApiRootedGen: Integer;
  { the testing prelude's stall callback (work.stalled), called once when the event loop has nothing left to run
    while a test waits, or when the timers spend the limit while it waits; set for this thread's engine of
    StallRootedGen only }
  StallV: TValue;
  StallRootedGen: Integer;
  ReportJson, ReportErr: UnicodeString;
  ReportDone: Boolean;

function JsonStr(const S: UnicodeString): UnicodeString;
var I: Integer; C: WideChar;
begin
  Result := '"';
  for I := 1 to Length(S) do
  begin
    C := S[I];
    case C of
      '"': Result := Result + '\"';
      '\': Result := Result + '\\';
      #10: Result := Result + '\n';
      #13: Result := Result + '\r';
      #9: Result := Result + '\t';
    else
      if Ord(C) < 32 then Result := Result + '\u' + UnicodeString(IntToHex(Ord(C), 4)) else Result := Result + C;
    end;
  end;
  Result := Result + '"';
end;

function GroupsJson(const Groups: TGocciaFeatureGroups): UnicodeString;
var I, J: Integer;
begin
  Result := '[';
  for I := 0 to High(Groups) do
  begin
    if I > 0 then Result := Result + ',';
    Result := Result + '{"key":' + JsonStr(UnicodeString(Groups[I].Key)) + ',"entries":[';
    for J := 0 to High(Groups[I].Entries) do
    begin
      if J > 0 then Result := Result + ',';
      Result := Result + '{"name":' + JsonStr(Groups[I].Entries[J].Name) + ',"link":' +
        JsonStr(Groups[I].Entries[J].Link) + '}';
    end;
    Result := Result + ']}';
  end;
  Result := Result + ']';
end;

var
  { InfoJson's text for each gcStress value ('' not built yet), for every thread of the process, under InfoJsonLock }
  InfoJsonCache: array[Boolean] of UnicodeString;
  InfoJsonLock: TRTLCriticalSection;

{ the build facts host.js reads: Goccia.version, commit, build, spec and proposal }
function InfoJson: UnicodeString;

  { Goccia.build.gcStress: true while the engine collects at every allocation (--gc-stress) or verifies the heap after
    each collection (--gc-verify, GOCCIA_GC_VERIFY), so a test shrinks what grows with the live heap times the
    number of collections (ADR 0155, ADR 0241). Not BoolToStr(B, True): the RTL fills its shared TrueBoolStrs and
    FalseBoolStrs on first use, unguarded, so engines set up at once on two threads read an empty string or a
    half-grown array there }
  function GCStressText: UnicodeString;
  begin
    if GCStress or GCVerify then Result := 'true' else Result := 'false';
  end;

var Stress: Boolean;
begin
  { the text is the same for every engine of the process but for gcStress: built once for each value (every engine's
    host install reads it, and building it was about a twentieth of an engine's set-up) }
  Stress := GCStress or GCVerify;
  EnterCriticalSection(InfoJsonLock);
  try
    if InfoJsonCache[Stress] <> '' then Exit(InfoJsonCache[Stress]);
  finally
    LeaveCriticalSection(InfoJsonLock);
  end;
  Result := '{"version":' + JsonStr(UnicodeString(GetVersion)) + ',"commit":' + JsonStr(UnicodeString(GetCommit)) +
    ',"date":' + JsonStr(UnicodeString(GetBuildDate)) + ',"os":' + JsonStr(UnicodeString(GetBuildOS)) +
    ',"arch":' + JsonStr(UnicodeString(GetBuildArch)) + ',"gcStress":' + GCStressText +
    ',"spec":' + GroupsJson(SpecFeatureGroups) + ',"proposal":' + GroupsJson(ProposalFeatureGroups) + '}';
  EnterCriticalSection(InfoJsonLock);
  try
    InfoJsonCache[Stress] := Result;
  finally
    LeaveCriticalSection(InfoJsonLock);
  end;
end;

{ Goccia.gc(): a full collection, the nursery first }
function Host_GC(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  CollectMinor;
  CollectMajor;
  Res := VUndefined;
  Result := True;
end;

{ Goccia.gc.bytesAllocated: the old generation and the nursery's used part }
function Host_GCBytes(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(GCOldBytes + (NurseryTop - NurseryStart));
  Result := True;
end;

{ Goccia.gc.suggestedMaxBytes, and the ceiling without --max-memory or goccia.json max-memory: half of the memory
  available to the process (a Linux cgroup's limit, else physical memory; Goccia.MemoryDetection), at most 8 GB (700 MB on a
  32-bit build) (docs/built-ins.md) }
var
  { DefaultHeapCeiling's value once the process has read it (0 not yet): the memory available is read once per process,
    not by every engine's set-up (on Linux that reads /proc/self/mountinfo and the cgroup files, about a twelfth of an
    engine's set-up) }
  DefaultCeilingRead: Int64 = 0;

function DefaultHeapCeiling: Int64;
const Cap = {$IFDEF CPU64}Int64(8) * 1024 * 1024 * 1024{$ELSE}Int64(700) * 1024 * 1024{$ENDIF};
var Published: Int64;
begin
  Result := InterlockedCompareExchange64(DefaultCeilingRead, 0, 0);
  if Result > 0 then Exit;
  Result := GetAvailableMemoryBytes div 2;
  if (Result <= 0) or (Result > Cap) then Result := Cap;
  { the first value published stays, and every caller returns it: a thread that read the memory at the same time as
    another (which can read another value while a cgroup limit changes) takes the published one }
  Published := InterlockedCompareExchange64(DefaultCeilingRead, Result, 0);
  if Published > 0 then Result := Published;
end;

function Host_GCSuggestedMaxBytes(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(DefaultHeapCeiling);
  Result := True;
end;

{ Goccia.gc.maxBytes: the ceiling in force (HeapCeiling) }
function Host_GCMaxBytes(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if HeapCeiling <= 0 then HeapCeiling := DefaultHeapCeiling;
  Res := MkNumber(HeapCeiling);
  Result := True;
end;

{ ---- URL (Goccia.URL.Parser) ---- }

function ArgStr(Args: PValue; Argc, I: Integer): UnicodeString;
begin
  if (I <= Argc) and IsString(Args[I]) then Result := StrToUnicode(StrOf(Args[I])) else Result := '';
end;

function U8(const S: UnicodeString): RawByteString;
begin
  Result := UTF8Encode(S);
end;

{ the array at the temp root Slot, with V pushed (V rooted by the caller or a primitive) }
procedure PushAt(Slot: Integer; V: TValue);
begin
  PushRoot(V);
  ArrayPush(ObjOf(RootAt(Slot)), RootAt(TempTop - 1));
  PopRoots(1);
end;

{ PushAt of a heap string of S, as long as the script made it: reserved first (StrFromUnicodeChecked), False with
  the limit's RangeError when it does not fit }
function PushStrAt(Slot: Integer; const S: UnicodeString): Boolean;
var V: TValue;
begin
  Result := StrFromUnicodeChecked(S, V);
  if Result then PushAt(Slot, V);
end;

const
  { the slots of the URL record array url.js holds (RecordValue pushes them in this order) }
  URL_SLOT_SCHEME = 0;
  URL_SLOT_USERNAME = 1;
  URL_SLOT_PASSWORD = 2;
  URL_SLOT_HOST = 3;
  URL_SLOT_HAS_NULL_HOST = 4;
  URL_SLOT_PORT = 5;
  URL_SLOT_PATH = 6;
  URL_SLOT_HAS_OPAQUE_PATH = 7;
  URL_SLOT_QUERY = 8;
  URL_SLOT_HAS_NULL_QUERY = 9;
  URL_SLOT_FRAGMENT = 10;
  URL_SLOT_HAS_NULL_FRAGMENT = 11;
  URL_RECORD_LENGTH = 12;

{ the URL record as url.js reads it, its fields in URL_SLOT_ order; False with the limit's RangeError when a field,
  as long as the script's input made it, does not fit }
function RecordValue(const R: TGocciaURLRecord; var Res: TValue): Boolean;
var Slot: Integer;
begin
  PushRoot(MkPtr(NewArray(0, URL_RECORD_LENGTH)));
  Slot := TempTop - 1;
  Result := PushStrAt(Slot, R.Scheme) and PushStrAt(Slot, R.Username) and PushStrAt(Slot, R.Password) and
    PushStrAt(Slot, R.Host);
  if Result then
  begin
    PushAt(Slot, MkBool(R.HasNullHost));
    PushAt(Slot, MkInt(R.Port));
    Result := PushStrAt(Slot, SerializePath(R));
  end;
  if Result then
  begin
    PushAt(Slot, MkBool(R.HasOpaquePath));
    Result := PushStrAt(Slot, R.Query);
  end;
  if Result then
  begin
    PushAt(Slot, MkBool(R.HasNullQuery));
    Result := PushStrAt(Slot, R.Fragment);
  end;
  if Result then
  begin
    PushAt(Slot, MkBool(R.HasNullFragment));
    Res := RootAt(Slot);
  end;
  PopRoots(1);
end;

{ urlParse(input[, base]): the record, null when input does not parse, -1 when base does not }
function Host_URLParse(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var R, B: TGocciaURLRecord;
begin
  Result := True;
  { a host's IDNA polls the run's limits (CheckNativeWork); a refusal leaves the engine's error pending }
  try
    if Argc >= 2 then
    begin
      B := ParseURL(ArgStr(Args, Argc, 2));
      if not B.IsValid then begin Res := MkInt(-1); Exit; end;
      R := ParseURLWithBase(ArgStr(Args, Argc, 1), B);
    end
    else R := ParseURL(ArgStr(Args, Argc, 1));
  except
    on ENativeWorkStopped do Exit(False);
  end;
  if R.IsValid then Result := RecordValue(R, Res) else Res := VNull;
end;

{ the URL record url.js holds (RecordValue's array) as a TGocciaURLRecord; its path is the serialized one }
function RecordFromValue(const V: TValue; out R: TGocciaURLRecord): Boolean;
var A: PObj; Path: UnicodeString; I, Start, N: Integer;

  function Field(Index: Integer): TValue;
  begin
    Result := A^.Elements^.Data[Index];
  end;

  function FieldStr(Index: Integer): UnicodeString;
  begin
    if IsString(Field(Index)) then Result := StrToUnicode(StrOf(Field(Index))) else Result := '';
  end;

begin
  R := Default(TGocciaURLRecord);
  Result := IsObject(V) and (ObjOf(V)^.OKind = okArray) and (ArrayLen(ObjOf(V)) = URL_RECORD_LENGTH);
  if not Result then Exit;
  A := ObjOf(V);
  R.Scheme := FieldStr(URL_SLOT_SCHEME);
  R.Username := FieldStr(URL_SLOT_USERNAME);
  R.Password := FieldStr(URL_SLOT_PASSWORD);
  R.Host := FieldStr(URL_SLOT_HOST);
  R.HasNullHost := Field(URL_SLOT_HAS_NULL_HOST) = VTrue;
  R.Port := Round(PrimitiveToNumber(Field(URL_SLOT_PORT)));
  Path := FieldStr(URL_SLOT_PATH);
  R.HasOpaquePath := Field(URL_SLOT_HAS_OPAQUE_PATH) = VTrue;
  if R.HasOpaquePath then
    R.OpaquePath := Path
  else if Path <> '' then
  begin
    { a serialized path is "/" before each segment }
    N := 0;
    Start := 2;
    for I := 2 to Length(Path) + 1 do
      if (I > Length(Path)) or (Path[I] = '/') then
      begin
        SetLength(R.PathSegments, N + 1);
        R.PathSegments[N] := Copy(Path, Start, I - Start);
        Inc(N);
        Start := I + 1;
      end;
  end;
  R.Query := FieldStr(URL_SLOT_QUERY);
  R.HasNullQuery := Field(URL_SLOT_HAS_NULL_QUERY) = VTrue;
  R.Fragment := FieldStr(URL_SLOT_FRAGMENT);
  R.HasNullFragment := Field(URL_SLOT_HAS_NULL_FRAGMENT) = VTrue;
  R.IsValid := True;
end;

{ urlSet(record, kind, value): the record after a URL API setter (URL Standard 6.1) parses value with the record as
  its URL and the state override whose TGocciaURLStateOverride ordinal is kind: 0 protocol, 1 host, 2 hostname, 3 port,
  4 pathname, 5 search, 6 hash, as url.js's SET_ constants name them. Null for a record or kind that is not one. The
  caller has made the setter's own checks and removed a search's leading ? or a hash's leading #. }
function Host_URLSet(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var R: TGocciaURLRecord; Input: UnicodeString; Kind: Integer; StateOverride: TGocciaURLStateOverride;
begin
  Result := True;
  if (Argc < 3) or not RecordFromValue(Args[1], R) then begin Res := VNull; Exit; end;
  Kind := Round(PrimitiveToNumber(Args[2]));
  if (Kind < Ord(Low(TGocciaURLStateOverride))) or (Kind > Ord(High(TGocciaURLStateOverride))) then
  begin
    Res := VNull;
    Exit;
  end;
  StateOverride := TGocciaURLStateOverride(Kind);
  Input := ArgStr(Args, Argc, 3);
  case StateOverride of
    usoSchemeStart: Input := Input + ':';
    usoPathStart: SetLength(R.PathSegments, 0);
    usoQuery:
      begin
        R.Query := '';
        R.HasNullQuery := False;
      end;
    usoFragment:
      begin
        R.Fragment := '';
        R.HasNullFragment := False;
      end;
  end;
  { a host's IDNA polls the run's limits (CheckNativeWork); a refusal leaves the engine's error pending }
  try
    ParseURLWithStateOverride(Input, R, StateOverride);
  except
    on ENativeWorkStopped do Exit(False);
  end;
  Result := RecordValue(R, Res);
end;

{ urlOrigin(scheme, host, hasNullHost, port) }
function Host_URLOrigin(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var R: TGocciaURLRecord;
begin
  R := Default(TGocciaURLRecord);
  R.Scheme := ArgStr(Args, Argc, 1);
  R.Host := ArgStr(Args, Argc, 2);
  R.HasNullHost := (Argc >= 3) and (Args[3] = VTrue);
  if Argc >= 4 then R.Port := Round(PrimitiveToNumber(Args[4])) else R.Port := URL_NULL_PORT;
  Result := StrFromUnicodeChecked(SerializeOrigin(R), Res);
end;

{ urlEncodeUserinfo(input): input percent-encoded with the userinfo percent-encode set, as the username and password
  setters set it }
function Host_URLEncodeUserinfo(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := StrFromUnicodeChecked(PercentEncodeForUserinfo(ArgStr(Args, Argc, 1)), Res);
end;

{ formParse(input): names and values interleaved }
function Host_FormParse(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Names, Values: TArray<string>; I, Slot: Integer;
begin
  ParseFormEncoded(ArgStr(Args, Argc, 1), Names, Values);
  PushRoot(MkPtr(NewArray(0, 2 * Length(Names))));
  Slot := TempTop - 1;
  Result := True;
  for I := 0 to High(Names) do
  begin
    Result := PushStrAt(Slot, Names[I]) and PushStrAt(Slot, Values[I]);
    if not Result then Break;
  end;
  if Result then Res := RootAt(Slot);
  PopRoots(1);
end;

function Host_FormSerialize(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := StrFromUnicodeChecked(SerializeFormEncoded(ArgStr(Args, Argc, 1), ArgStr(Args, Argc, 2)), Res);
end;

{ plainCloneable(v): an ordinary object structuredClone copies property by property (a plain object or an array),
  not an exotic or platform object it cannot serialize. An arguments object is none in either of its kinds: it has
  a [[ParameterMap]] slot whether or not it maps parameters, and after a write has turned it into okArgumentsOrd
  too (ECMA-262 CreateUnmappedArgumentsObject and CreateMappedArgumentsObject). An instance of a prelude's
  class or a native okPlain built-in/host object (ShadowRealm, FFI objects, module sources) is an ordinary object
  here, its internal slots private elements or internal keys marked kfBuiltinSlot: it is told apart by those slots,
  which only the engine or the class's own code can add (HasBuiltinSlot), not by its prototype, which a script can
  change and any ordinary object can share (HTML StructuredSerializeInternal throws for a value with an internal slot
  other than [[Prototype]], [[Extensible]] or [[PrivateElements]], or a platform object, and copies any other
  ordinary object's own properties) }
function Host_PlainCloneable(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool((Argc >= 1) and IsObject(Args[1]) and (ObjOf(Args[1])^.OKind in [okPlain, okArray]) and
    not HasBuiltinSlot(ObjOf(Args[1])));
  Result := True;
end;

{ cloneRefusalTag(v): what structuredClone calls an object plainCloneable refused, found without running script
  (HTML StructuredSerializeInternal throws for such an object before it reads a property of it, so no getter and no
  Proxy trap may run for the message): the string data property @@toStringTag the object has or inherits, and where
  an accessor, a Proxy or a module namespace ends that walk, "Arguments" for an arguments object, "Proxy" for a
  Proxy and "Object" for any other. Of the kinds Object.prototype.toString has a tag of its own for, only an
  arguments object reaches the refusal: structuredClone copies or refuses every other before it }
function Host_CloneRefusalTag(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Tag: UnicodeString;
begin
  if (Argc < 1) or not StringDataProperty(Args[1], SymKey(SymToStringTagW), Tag) then
  begin
    Tag := 'Object';
    if (Argc >= 1) and IsObject(Args[1]) then
      case ObjOf(Args[1])^.OKind of
        okArguments, okArgumentsOrd: Tag := 'Arguments';
        okProxy: Tag := 'Proxy';
      end;
  end;
  { a tag the script set (Symbol.toStringTag) is as long as it made it: reserved }
  Result := StrFromUnicodeChecked(Tag, Res);
end;

{ viewInfo(view): [length-tracking, out of bounds] of a typed array or a DataView (25.3.1.3 IsViewOutOfBounds:
  the DataView getters answer +0 for one out of bounds, so its clone asks here) }
function Host_ViewInfo(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O, B: PObj; Tracking, OOB: Boolean; BL: Int64;
begin
  Tracking := False; OOB := False;
  if (Argc >= 1) and IsObject(Args[1]) then
  begin
    O := ObjOf(Args[1]);
    if O^.OKind = okTypedArray then
    begin
      Tracking := O^.Aux2 = MkInt(-1);
      OOB := TAOutOfBounds(O);
    end
    else if O^.OKind = okDataView then
    begin
      Tracking := O^.Aux2 = MkInt(-1);
      B := ObjOf(O^.Aux1);
      if BufferDetached(B) then OOB := True
      else
      begin
        BL := BufferLen(B);
        if Tracking then OOB := O^.Pad > BL else OOB := O^.Pad + IntOf(O^.Aux2) > BL;
      end;
    end;
  end;
  PushRoot(MkPtr(NewArray(0, 2)));
  PushAt(TempTop - 1, MkBool(Tracking));
  PushAt(TempTop - 1, MkBool(OOB));
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

const
  { the code units UTF-8 encoding reads between two looks at the run's deadline/abort limits }
  UTF8_ENCODE_CHUNK = 262144;

{ utf8Length(s): s's bytes in UTF-8 }
function Host_Utf8Length(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PStr; P: PWideChar; N, Pos, Chunk: Integer; Total: Int64;
begin
  if (Argc < 1) or not IsString(Args[1]) then Exit(ThrowTypeError('utf8Length: the argument is not a string'));
  S := StrOf(Args[1]);
  N := S^.Len;
  if N <= UTF8_ENCODE_CHUNK then
  begin
    Res := MkNumber(UTF8CharsLength(StrChars(S), N));
    Exit(True);
  end;
  P := StrChars(S);
  Pos := 0;
  Total := 0;
  while Pos < N do
  begin
    Chunk := N - Pos;
    if Chunk > UTF8_ENCODE_CHUNK then
    begin
      Chunk := UTF8_ENCODE_CHUNK;
      { do not split a surrogate pair across a chunk boundary }
      if (Ord(P[Pos + Chunk - 1]) >= $D800) and (Ord(P[Pos + Chunk - 1]) <= $DBFF) then Dec(Chunk);
    end;
    Inc(Total, UTF8CharsLength(P + Pos, Chunk));
    Inc(Pos, Chunk);
    if (Pos < N) and not PollDeadlineLimits then Exit(False);
  end;
  Res := MkNumber(Total);
  Result := True;
end;

{ a byte array argument: a Uint8Array (or another view of one-byte elements) }
function IsByteArray(const V: TValue): Boolean; inline;
begin
  Result := IsObject(V) and (ObjOf(V)^.OKind = okTypedArray) and (TAElemSize[TAKind(ObjOf(V))] = 1);
end;

{ utf8Write(s, bytes, at): s in UTF-8 into the Uint8Array bytes from index at, whole characters while they fit
  (WHATWG Encoding's encodeInto); [the code units read, the bytes written] }
function Host_Utf8Write(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PStr; O: PObj; P: PWideChar; Dest: PByte; I, W, Room, At: Int64;
  N, Pos, Chunk: Integer; Read, WChunk: SizeInt;
begin
  if (Argc < 3) or not IsString(Args[1]) or not IsByteArray(Args[2]) or not IsNumber(Args[3]) then
    Exit(ThrowTypeError('utf8Write: the arguments are not a string, a byte array and an index'));
  S := StrOf(Args[1]);
  O := ObjOf(Args[2]);
  { Web IDL's Uint8Array conversion refuses a view of an immutable ArrayBuffer }
  if ViewImmutable(O) then Exit(ThrowTypeError('Cannot write to a view of an immutable ArrayBuffer'));
  At := Trunc(NumOf(Args[3]));
  if TAOutOfBounds(O) or (At < 0) or (At > TALength(O)) then Room := 0 else Room := TALength(O) - At;
  I := 0;
  W := 0;
  N := S^.Len;
  if (Room > 0) and (N > 0) then
  begin
    P := StrChars(S);
    Dest := TAData(O) + At;
    if N <= UTF8_ENCODE_CHUNK then
    begin
      W := WriteUTF8Chars(P, N, Dest, SizeInt(Room), Read);
      I := Read;
    end
    else
    begin
      Pos := 0;
      while (Pos < N) and (W < Room) do
      begin
        Chunk := N - Pos;
        if Chunk > UTF8_ENCODE_CHUNK then
        begin
          Chunk := UTF8_ENCODE_CHUNK;
          { do not split a surrogate pair across a chunk boundary }
          if (Ord(P[Pos + Chunk - 1]) >= $D800) and (Ord(P[Pos + Chunk - 1]) <= $DBFF) then Dec(Chunk);
        end;
        WChunk := WriteUTF8Chars(P + Pos, Chunk, Dest + W, SizeInt(Room - W), Read);
        Inc(W, WChunk);
        Inc(Pos, Integer(Read));
        if Integer(Read) < Chunk then Break;
        if (Pos < N) and (W < Room) and not PollDeadlineLimits then Exit(False);
      end;
      I := Pos;
    end;
  end;
  PushRoot(MkPtr(NewArray(0, 2)));
  PushAt(TempTop - 1, MkNumber(I));
  PushAt(TempTop - 1, MkNumber(W));
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

const
  { the bytes a decode pass reads between two polls of the run's limits }
  UTF8_DECODE_CHUNK = 4096;

{ the K-th byte of the PL bytes at Prefix followed by those at Data. This helper and DecodePut take what they read as
  arguments instead of being nested in the decoder: FPC 3.3.1 on aarch64 inlines a nested routine with the parent's
  sp as its frame, while the parent's parameters past the eighth argument slot sit above its frame pointer, so an
  inlined nested Put read Dest, DestCap and Units from other slots (an access violation on every decode) }
function DecodeByteAt(Prefix: PByte; PL: Integer; Data: PByte; K: SizeInt): Byte; inline;
begin
  if K < PL then Result := Prefix[K] else Result := Data[K - PL];
end;

{ the code unit W written at Dest[Units] while Units is under DestCap (with Dest nil it is only counted) }
procedure DecodePut(Dest: PWideChar; DestCap: SizeInt; var Units: SizeInt; W: Cardinal); inline;
begin
  if (Dest <> nil) and (Units < DestCap) then Dest[Units] := WideChar(W);
  Inc(Units);
end;

{ WHATWG Encoding's UTF-8 decoder over the PL bytes at Prefix (those a streaming decode kept) followed by the N bytes
  at Data, each maximal subpart of an ill-formed sequence one U+FFFD. With Dest nil it only counts the code units;
  with Dest it writes no more than DestCap of them. A stream leaves an incomplete sequence at the end undecoded:
  Consumed is where that sequence starts (PL + N when there is none). Bad: an ill-formed sequence was replaced; a
  Fatal pass stops at the first. Every UTF8_DECODE_CHUNK bytes it polls the run's limits, and when it ends it polls
  once more: with Charge (the counting pass) the bytes it read are charged to an instruction limit, one unit each
  through the furthest one read, otherwise the polls only check the limits. False when a limit refused, with its
  abort pending. }
function Utf8DecodeInto(Prefix: PByte; PL: Integer; Data: PByte; N: SizeInt; Stream, Fatal, Charge: Boolean;
  Dest: PWideChar; DestCap: SizeInt; out Units, Consumed: SizeInt; out Bad: Boolean): Boolean;
var I, Total, NextPoll, Charged, Far: SizeInt; B, C, Lower, Upper: Byte; Need, J: Integer; CP: Cardinal;
begin
  Result := True;
  Units := 0;
  Bad := False;
  Total := PL + N;
  I := 0;
  NextPoll := UTF8_DECODE_CHUNK;
  Charged := 0;
  Far := 0;
  while I < Total do
  begin
    if I >= NextPoll then
    begin
      if Charge then Result := PollInstructionUnits(QWord(I - Charged)) else Result := PollInstructionUnits(0);
      if not Result then Exit;
      Charged := I;
      Inc(NextPoll, UTF8_DECODE_CHUNK);
    end;
    B := DecodeByteAt(Prefix, PL, Data, I);
    if B < $80 then
    begin
      DecodePut(Dest, DestCap, Units, B);
      Inc(I);
      Continue;
    end;
    Lower := $80;
    Upper := $BF;
    if (B >= $C2) and (B <= $DF) then
    begin
      Need := 1;
      CP := B and $1F;
    end
    else if (B >= $E0) and (B <= $EF) then
    begin
      Need := 2;
      CP := B and $F;
      if B = $E0 then Lower := $A0;
      if B = $ED then Upper := $9F;
    end
    else if (B >= $F0) and (B <= $F4) then
    begin
      Need := 3;
      CP := B and 7;
      if B = $F0 then Lower := $90;
      if B = $F4 then Upper := $8F;
    end
    else
    begin
      DecodePut(Dest, DestCap, Units, $FFFD);
      Bad := True;
      Inc(I);
      if Fatal then Break;
      Continue;
    end;
    J := 1;
    while J <= Need do
    begin
      if I + J >= Total then Break;
      C := DecodeByteAt(Prefix, PL, Data, I + J);
      { a byte read past the sequence's end is charged too: a kept suffix's, or the one that ended it }
      if I + J >= Far then Far := I + J + 1;
      if (C < Lower) or (C > Upper) then Break;
      Lower := $80;
      Upper := $BF;
      CP := (CP shl 6) or (C and $3F);
      Inc(J);
    end;
    if J > Need then
    begin
      if CP >= $10000 then
      begin
        DecodePut(Dest, DestCap, Units, $D800 + ((CP - $10000) shr 10));
        DecodePut(Dest, DestCap, Units, $DC00 + ((CP - $10000) and $3FF));
      end
      else DecodePut(Dest, DestCap, Units, CP);
      Inc(I, Need + 1);
    end
    else if (I + J >= Total) and Stream then Break
    else
    begin
      DecodePut(Dest, DestCap, Units, $FFFD);
      Bad := True;
      Inc(I, J);
      if Fatal then Break;
    end;
  end;
  Consumed := I;
  { the bytes read since the last poll, through the furthest one read (a decode shorter than a chunk is charged too) }
  if Far < I then Far := I;
  if Charge then Result := PollInstructionUnits(QWord(Far - Charged)) else Result := PollInstructionUnits(0);
end;

{ WHATWG Encoding's shared UTF-16 decoder (UTF-16BE when BigEndian, else UTF-16LE) over the PL bytes at Prefix
  (those a streaming decode kept) followed by the N bytes at Data, as Utf8DecodeInto decodes UTF-8: with Dest nil it
  only counts the code units, with Dest it writes no more than DestCap of them. A lead surrogate followed by a trail
  surrogate is a pair; one followed by any other code unit is an error, and that code unit is decoded again; a lone
  trail surrogate is an error; each error is one U+FFFD. A stream leaves undecoded a lead surrogate at its end, with
  the byte after it if there is one, or a last odd byte: Consumed is where they start (PL + N when there are none).
  Without Stream, such an end is one error. Bad: an error was replaced; a Fatal pass stops at the first. It polls and
  charges as Utf8DecodeInto does. False when a limit refused, with its abort pending. }
function Utf16DecodeInto(Prefix: PByte; PL: Integer; Data: PByte; N: SizeInt; Stream, Fatal, Charge,
  BigEndian: Boolean; Dest: PWideChar; DestCap: SizeInt; out Units, Consumed: SizeInt; out Bad: Boolean): Boolean;
var I, Total, NextPoll, Charged, Far: SizeInt; U, V: Cardinal;

  function UnitAt(K: SizeInt): Cardinal;
  var B0, B1: Byte;
  begin
    B0 := DecodeByteAt(Prefix, PL, Data, K);
    B1 := DecodeByteAt(Prefix, PL, Data, K + 1);
    if K + 2 > Far then Far := K + 2;
    if BigEndian then Result := (Cardinal(B0) shl 8) or B1 else Result := B0 or (Cardinal(B1) shl 8);
  end;

begin
  Result := True;
  Units := 0;
  Bad := False;
  Total := PL + N;
  I := 0;
  NextPoll := UTF8_DECODE_CHUNK;
  Charged := 0;
  Far := 0;
  while Total - I >= 2 do
  begin
    if I >= NextPoll then
    begin
      if Charge then Result := PollInstructionUnits(QWord(I - Charged)) else Result := PollInstructionUnits(0);
      if not Result then Exit;
      Charged := I;
      Inc(NextPoll, UTF8_DECODE_CHUNK);
    end;
    U := UnitAt(I);
    if (U >= $D800) and (U <= $DBFF) then
    begin
      if Total - I >= 4 then
      begin
        V := UnitAt(I + 2);
        if (V >= $DC00) and (V <= $DFFF) then
        begin
          DecodePut(Dest, DestCap, Units, U);
          DecodePut(Dest, DestCap, Units, V);
          Inc(I, 4);
          Continue;
        end;
        { the code unit after the lead surrogate is decoded again }
        DecodePut(Dest, DestCap, Units, $FFFD);
        Bad := True;
        Inc(I, 2);
        if Fatal then Break;
        Continue;
      end;
      { the input ends in a lead surrogate, perhaps with one byte after it }
      if Stream then Break;
      DecodePut(Dest, DestCap, Units, $FFFD);
      Bad := True;
      I := Total;
      Break;
    end;
    if (U >= $DC00) and (U <= $DFFF) then
    begin
      DecodePut(Dest, DestCap, Units, $FFFD);
      Bad := True;
      Inc(I, 2);
      if Fatal then Break;
      Continue;
    end;
    DecodePut(Dest, DestCap, Units, U);
    Inc(I, 2);
  end;
  { the input ends in one byte of a code unit }
  if (I = Total - 1) and not Stream and not (Bad and Fatal) then
  begin
    DecodePut(Dest, DestCap, Units, $FFFD);
    Bad := True;
    I := Total;
  end;
  Consumed := I;
  if Far < I then Far := I;
  { a stream's undecoded bytes are kept, so they are read too }
  if Stream and not (Bad and Fatal) then Far := Total;
  if Far > Total then Far := Total;
  if Charge then Result := PollInstructionUnits(QWord(Far - Charged)) else Result := PollInstructionUnits(0);
end;

{ the N bytes at Data copied to Snap UTF8_DECODE_CHUNK at a time, each chunk charged to an instruction limit (one
  unit a byte) before it is copied; the view in Args[2] is read again for each, since a poll can collect. False when
  a limit refused, with its abort pending }
function SnapshotSharedBytes(Args: PValue; Snap: PByte; N: SizeInt): Boolean;
var Done, Len: SizeInt;
begin
  Done := 0;
  while Done < N do
  begin
    Len := N - Done;
    if Len > UTF8_DECODE_CHUNK then Len := UTF8_DECODE_CHUNK;
    if not PollInstructionUnits(QWord(Len)) then Exit(False);
    Move((TAData(ObjOf(Args[2])) + Done)^, (Snap + Done)^, Len);
    Inc(Done, Len);
  end;
  Result := True;
end;

{ utf8Decode(kept, bytes, stream, fatal), and utf16Decode(kept, bytes, stream, fatal, bigEndian) for UTF-16BE or
  UTF-16LE: the byte arrays kept (the at most three bytes of the incomplete sequence a streaming decode left) and bytes,
  one after the other, decoded as TextDecoder decodes UTF-8 or UTF-16;
  [the text, the bytes of an incomplete sequence a stream ends in, as an array of numbers], or null when fatal and a
  sequence is ill-formed. Counted first, then written into a string of that length: one allocation, charged before it
  is made. Another thread can write a SharedArrayBuffer's bytes meanwhile, so those are decoded from a copy taken
  here, charged and polled as it is made and checked against the memory limit first; the writing pass also writes
  no more than the counting pass made room for. }
function DecodeKeptAndBytes(Args: PValue; var Res: TValue; Utf16, BigEndian: Boolean): Boolean;
var O: PObj; Kept, Rest: array[0..2] of Byte; PL, I, At, RestLen: Integer; N, Units, Written, Consumed: SizeInt;
  Bad, Stream, Fatal, Shared: Boolean; S: PStr; Snap, Data: PByte; SnapCharge: THeapExternalCharge;

  { frees the copy, with its charge }
  procedure FreeSnap;
  begin
    if Snap <> nil then FreeMem(Snap);
    Snap := nil;
    SnapCharge.Clear;
  end;

  function Fail: Boolean;
  begin
    FreeSnap;
    Result := False;
  end;

  { a counting pass (Charge, no Dest) or a writing pass of the encoding's decoder }
  function DecodeInto(AFatal, ACharge: Boolean; Dest: PWideChar; DestCap: SizeInt; out Count: SizeInt): Boolean;
  begin
    if Utf16 then
      Result := Utf16DecodeInto(@Kept[0], PL, Data, N, Stream, AFatal, ACharge, BigEndian, Dest, DestCap, Count,
        Consumed, Bad)
    else
      Result := Utf8DecodeInto(@Kept[0], PL, Data, N, Stream, AFatal, ACharge, Dest, DestCap, Count, Consumed, Bad);
  end;

begin
  O := ObjOf(Args[1]);
  if TAOutOfBounds(O) then PL := 0 else PL := TALength(O);
  if PL > Length(Kept) then Exit(ThrowTypeError('the decoder kept more than three bytes'));
  for I := 0 to PL - 1 do Kept[I] := TAData(O)[I];
  Stream := Args[3] = VTrue;
  Fatal := Args[4] = VTrue;
  O := ObjOf(Args[2]);
  if TAOutOfBounds(O) then N := 0 else N := TALength(O);
  Shared := (N > 0) and IsSharedBuffer(O^.Aux1);
  Snap := nil;
  SnapCharge := Default(THeapExternalCharge);
  if Shared then
  begin
    { the copy stays charged until it is freed, so the text's reservation counts it }
    if not SnapCharge.TryGrow(N) then Exit(ThrowMemoryLimit);
    Snap := GetMem(N);
    if not SnapshotSharedBytes(Args, Snap, N) then Exit(Fail);
    Data := Snap;
  end
  else Data := TAData(ObjOf(Args[2]));
  if not DecodeInto(Fatal, True, nil, 0, Units) then Exit(Fail);
  if Bad and Fatal then
  begin
    Fail;
    Res := VNull;
    Exit(True);
  end;
  if Units > MAX_STRING_LENGTH then
  begin
    Fail;
    Exit(ThrowError('RangeError', 'Invalid string length'));
  end;
  if not ReserveHeap(StringBytes(Units)) then Exit(Fail);
  S := NewString(Units);
  PushRoot(MkPtr(S));
  { the allocation may have moved the view's cell: its bytes are found again (a copy stays where it is) }
  if not Shared then Data := TAData(ObjOf(Args[2]));
  if (Units > 0) and not DecodeInto(False, False, StrChars(S), Units, Written) then
  begin
    PopRoots(1);
    Exit(Fail);
  end;
  { the incomplete sequence's bytes, read before the result's allocations can move the view }
  RestLen := PL + N - Consumed;
  for I := 0 to RestLen - 1 do Rest[I] := DecodeByteAt(@Kept[0], PL, Data, Consumed + I);
  FreeSnap;
  PushRoot(MkPtr(NewArray(0, 2)));
  PushRoot(MkPtr(NewArray(0, RestLen)));
  { TempTop read once: each threadvar read in a statement of its own }
  At := TempTop - 1;
  for I := 0 to RestLen - 1 do PushAt(At, MkNumber(Rest[I]));
  PushAt(At - 1, RootAt(At - 2));
  PushAt(At - 1, RootAt(At));
  Res := RootAt(At - 1);
  PopRoots(3);
  Result := True;
end;

function Host_Utf8Decode(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if (Argc < 4) or not IsByteArray(Args[1]) or not IsByteArray(Args[2]) then
    Exit(ThrowTypeError('utf8Decode: the arguments are not two byte arrays and two flags'));
  Result := DecodeKeptAndBytes(Args, Res, False, False);
end;

function Host_Utf16Decode(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if (Argc < 5) or not IsByteArray(Args[1]) or not IsByteArray(Args[2]) then
    Exit(ThrowTypeError('utf16Decode: the arguments are not two byte arrays and three flags'));
  Result := DecodeKeptAndBytes(Args, Res, True, Args[5] = VTrue);
end;

{ encodingFor(label): the encoding a TextDecoder label names (WHATWG Encoding's "get an encoding": the label without
  ASCII whitespace at its ends, ASCII lowercased, looked up among the labels of Generated.EncodingData's encodings),
  as its index there, or -1. Every label is printable ASCII, so a label with any other code unit inside names none;
  lowercasing only ASCII keeps, say, the Kelvin sign from matching a "k" as a full lowercasing would. }
function Host_EncodingFor(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PStr; P: PWideChar; A, B, I, Lo, Hi, Mid, C: Integer; W: Word; Key: string;

  function IsASCIIWhitespace(U: Word): Boolean; inline;
  begin
    Result := (U = 9) or (U = 10) or (U = 12) or (U = 13) or (U = 32);
  end;

begin
  if (Argc < 1) or not IsString(Args[1]) then Exit(ThrowTypeError('encodingFor: the argument is not a string'));
  Res := MkNumber(-1);
  Result := True;
  S := StrOf(Args[1]);
  P := StrChars(S);
  A := 0;
  B := S^.Len;
  while (A < B) and IsASCIIWhitespace(Word(P[A])) do Inc(A);
  while (B > A) and IsASCIIWhitespace(Word(P[B - 1])) do Dec(B);
  if (B = A) or (B - A > ENCODING_LONGEST_LABEL) then Exit;
  SetLength(Key, B - A);
  for I := A to B - 1 do
  begin
    W := Word(P[I]);
    if (W < $21) or (W > $7E) then Exit;
    if (W >= Ord('A')) and (W <= Ord('Z')) then Inc(W, 32);
    Key[I - A + 1] := Chr(W);
  end;
  Lo := 0;
  Hi := ENCODING_LABEL_COUNT - 1;
  while Lo <= Hi do
  begin
    Mid := (Lo + Hi) div 2;
    C := CompareStr(ENCODING_LABELS[Mid], Key);
    if C = 0 then
    begin
      Res := MkNumber(ENCODING_LABEL_TARGETS[Mid]);
      Exit;
    end;
    if C < 0 then Lo := Mid + 1 else Hi := Mid - 1;
  end;
end;

{ an encoding encodingFor answered, from a call's argument: False when V is not one from First to Last }
function EncodingArg(V: TValue; First, Last: Integer; out Enc: Integer): Boolean;
var E: Double;
begin
  Result := False;
  if not IsNumber(V) then Exit;
  E := NumOf(V);
  if (E < First) or (E > Last) or not IsWhole(E) then Exit;
  Enc := Trunc(E);
  Result := True;
end;

{ encodingName(encoding): the name, ASCII lowercased, of an encoding encodingFor answered }
function Host_EncodingName(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Enc: Integer;
begin
  if (Argc < 1) or not EncodingArg(Args[1], ENCODING_UTF8, ENCODING_COUNT - 1, Enc) then
    Exit(ThrowTypeError('encodingName: the argument is not an encoding'));
  Res := StrFromUnicode(UnicodeString(ENCODING_NAMES[Enc]));
  Result := True;
end;

{ singleByteDecode(encoding, bytes, fatal): bytes decoded with a single-byte encoding encodingFor answered (WHATWG
  Encoding's single-byte decoder: a byte below $80 is itself, any other the code point its encoding's index gives, or
  U+FFFD where the index has none); null when fatal and a byte has none. A first pass charges the bytes to an
  instruction limit, one unit each, a chunk at a time before it reads them, and a fatal decode looks there for a byte
  with no code point, so nothing is allocated for a decode that fails. The text is one code unit a byte: one
  allocation at the input's length, charged before it is made, written by a second pass that only checks the limits.
  A SharedArrayBuffer's bytes are decoded from a copy, as utf8Decode decodes them. The view and the string are found
  again after each poll. }
function Host_SingleByteDecode(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; Enc: Integer; N, I, Done, Len: SizeInt; Fatal, Shared: Boolean; S: PStr; Snap, Data: PByte;
  D: PWideChar; B: Byte; CP: Word; SnapCharge: THeapExternalCharge;

  { frees the copy, with its charge }
  procedure FreeSnap;
  begin
    if Snap <> nil then FreeMem(Snap);
    Snap := nil;
    SnapCharge.Clear;
  end;

  function Fail: Boolean;
  begin
    FreeSnap;
    Result := False;
  end;

begin
  if (Argc < 3) or not EncodingArg(Args[1], ENCODING_UTF8 + 1, ENCODING_SINGLE_BYTE_LAST, Enc) or not IsByteArray(Args[2]) then
    Exit(ThrowTypeError('singleByteDecode: the arguments are not a single-byte encoding, a byte array and a flag'));
  Fatal := Args[3] = VTrue;
  O := ObjOf(Args[2]);
  if TAOutOfBounds(O) then N := 0 else N := TALength(O);
  if N > MAX_STRING_LENGTH then Exit(ThrowError('RangeError', 'Invalid string length'));
  Shared := (N > 0) and IsSharedBuffer(O^.Aux1);
  Snap := nil;
  SnapCharge := Default(THeapExternalCharge);
  if Shared then
  begin
    { the copy charges its bytes to an instruction limit as it is made, which is this decode's charge, and stays
      charged against the memory limit until it is freed, so the text's reservation counts it }
    if not SnapCharge.TryGrow(N) then Exit(ThrowMemoryLimit);
    Snap := GetMem(N);
    if not SnapshotSharedBytes(Args, Snap, N) then Exit(Fail);
  end;
  Done := 0;
  while Done < N do
  begin
    Len := N - Done;
    if Len > UTF8_DECODE_CHUNK then Len := UTF8_DECODE_CHUNK;
    { a copy was charged as it was made, so its scan only checks the limits }
    if Shared then
    begin
      if not PollInstructionUnits(0) then Exit(Fail);
    end
    else if not PollInstructionUnits(QWord(Len)) then Exit(Fail);
    if Fatal then
    begin
      if Shared then Data := Snap else Data := TAData(ObjOf(Args[2]));
      for I := Done to Done + Len - 1 do
        if (Data[I] >= $80) and (SINGLE_BYTE_INDEXES[Enc, Data[I] - $80] = 0) then
        begin
          Fail;
          Res := VNull;
          Exit(True);
        end;
    end;
    Inc(Done, Len);
  end;
  if not ReserveHeap(StringBytes(N)) then Exit(Fail);
  S := NewString(N);
  PushRoot(MkPtr(S));
  Done := 0;
  while Done < N do
  begin
    Len := N - Done;
    if Len > UTF8_DECODE_CHUNK then Len := UTF8_DECODE_CHUNK;
    if (Done > 0) and not PollInstructionUnits(0) then
    begin
      PopRoots(1);
      Exit(Fail);
    end;
    { the allocation, or a poll, may have moved the view's cell or the string: both are found again (a copy stays
      where it is) }
    if Shared then Data := Snap else Data := TAData(ObjOf(Args[2]));
    D := StrChars(StrOf(RootAt(TempTop - 1)));
    for I := Done to Done + Len - 1 do
    begin
      B := Data[I];
      if B < $80 then CP := B
      else
      begin
        CP := SINGLE_BYTE_INDEXES[Enc, B - $80];
        if CP = 0 then CP := $FFFD;
      end;
      D[I] := WideChar(CP);
    end;
    Inc(Done, Len);
  end;
  FreeSnap;
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ The legacy multi-byte encodings' decoders (WHATWG Encoding §10 to §13): GBK and gb18030 share gb18030's decoder;
  Big5, EUC-JP, ISO-2022-JP, Shift_JIS and EUC-KR each have their own. A decoder's state is the standard's: First,
  Second and Third are gb18030's first, second and third bytes, and every other decoder's leading byte is First;
  Flag is EUC-JP's jis0212 and ISO-2022-JP's output; IsoState and IsoOutput are ISO-2022-JP's decoder state and
  decoder output state. A streaming decode keeps it between calls, packed into one number (MultiByteStatePack). }
const
  ISO2022JP_ASCII = 0;
  ISO2022JP_ROMAN = 1;
  ISO2022JP_KATAKANA = 2;
  ISO2022JP_LEADING_BYTE = 3;
  ISO2022JP_TRAILING_BYTE = 4;
  ISO2022JP_ESCAPE_START = 5;
  ISO2022JP_ESCAPE = 6;

type
  TMultiByteState = record
    First, Second, Third: Byte;
    Flag: Boolean;
    IsoState, IsoOutput: Byte;
  end;

  { what a decoder's handler returns: continue, a code point (or Big5's two), an error or finished }
  TMultiByteResult = (mbContinue, mbCodePoint, mbError, mbFinished);

  { the bytes a handler restores to the I/O queue, read again before the input's next byte: a stack, the next one
    on top. A handler restores at most three, the byte it was given and those its state held, so with the bytes a
    handler can still have to read there are never more than four }
  TMultiByteRestored = record
    Bytes: array[0..3] of Byte;
    Count: Integer;
  end;

{ the state packed into a number below 2^31: First, Second and Third a byte each from the lowest, then IsoState
  (three bits), IsoOutput (three bits) and Flag }
function MultiByteStatePack(const S: TMultiByteState): Cardinal;
begin
  Result := Cardinal(S.First) or (Cardinal(S.Second) shl 8) or (Cardinal(S.Third) shl 16) or
    (Cardinal(S.IsoState) shl 24) or (Cardinal(S.IsoOutput) shl 27) or (Cardinal(Ord(S.Flag)) shl 30);
end;

{ a packed state back into its fields: False when V is not one MultiByteStatePack can have made }
function MultiByteStateUnpack(V: TValue; out S: TMultiByteState): Boolean;
var D: Double; P: Cardinal;
begin
  Result := False;
  if not IsNumber(V) then Exit;
  D := NumOf(V);
  if (D < 0) or (D > 2147483647) or not IsWhole(D) then Exit;
  P := Cardinal(Trunc(D));
  S.First := P and $FF;
  S.Second := (P shr 8) and $FF;
  S.Third := (P shr 16) and $FF;
  S.IsoState := (P shr 24) and 7;
  S.IsoOutput := (P shr 27) and 7;
  S.Flag := (P shr 30) and 1 = 1;
  Result := (S.IsoState <= ISO2022JP_ESCAPE) and (S.IsoOutput <= ISO2022JP_LEADING_BYTE);
end;

{ "restore" one byte to the I/O queue: it is read before those restored earlier that are still unread }
procedure MultiByteRestore(var R: TMultiByteRestored; B: Byte); inline;
begin
  R.Bytes[R.Count] := B;
  Inc(R.Count);
end;

{ the code point an index gives a pointer (the "index code point"), 0 for none: Index holds the code points of the
  pointers from IndexLow on, as Generated.EncodingData's trimmed indexes do }
function IndexCodePoint(const Index: array of Word; IndexLow, Ptr: Integer): Cardinal; inline;
begin
  if (Ptr < IndexLow) or (Ptr - IndexLow > High(Index)) then Result := 0
  else Result := Index[Ptr - IndexLow];
end;

{ the "index gb18030 ranges code point" for Ptr, 0 for null }
function Gb18030RangesCodePoint(Ptr: Cardinal): Cardinal;
var Lo, Hi, Mid: Integer;
begin
  if ((Ptr > 39419) and (Ptr < 189000)) or (Ptr > 1237575) then Exit(0);
  if Ptr = 7457 then Exit($E7C7);
  { the last range whose first pointer is Ptr or below: the first range's is 0 }
  Lo := 0;
  Hi := High(INDEX_GB18030_RANGE_POINTERS);
  while Lo < Hi do
  begin
    Mid := (Lo + Hi + 1) div 2;
    if INDEX_GB18030_RANGE_POINTERS[Mid] <= Ptr then Lo := Mid else Hi := Mid - 1;
  end;
  Result := INDEX_GB18030_RANGE_CODE_POINTS[Lo] + Ptr - INDEX_GB18030_RANGE_POINTERS[Lo];
end;

{ index Big5's code point for Ptr, 0 for none }
function Big5CodePoint(Ptr: Integer): Cardinal;
var K: Integer;
begin
  Result := IndexCodePoint(INDEX_BIG5, Low(INDEX_BIG5), Ptr);
  if Result = 0 then Exit;
  K := Ptr - Low(INDEX_BIG5);
  if (INDEX_BIG5_PLANE_2[K shr 3] shr (K and 7)) and 1 = 1 then Inc(Result, $20000);
end;

{ gb18030's decoder's handler (GBK's decoder too), given B, or the end of the queue when EOQ }
function Gb18030DecodeByte(var S: TMultiByteState; B: Byte; EOQ: Boolean; var R: TMultiByteRestored;
  out CP: Cardinal): TMultiByteResult;
var Leading: Byte; Offset: Integer;
begin
  CP := 0;
  if EOQ then
  begin
    if (S.First = 0) and (S.Second = 0) and (S.Third = 0) then Exit(mbFinished);
    S.First := 0;
    S.Second := 0;
    S.Third := 0;
    Exit(mbError);
  end;
  if S.Third <> 0 then
  begin
    if (B < $30) or (B > $39) then
    begin
      MultiByteRestore(R, B);
      MultiByteRestore(R, S.Third);
      MultiByteRestore(R, S.Second);
      S.First := 0;
      S.Second := 0;
      S.Third := 0;
      Exit(mbError);
    end;
    CP := Gb18030RangesCodePoint(Cardinal(S.First - $81) * (10 * 126 * 10) + Cardinal(S.Second - $30) * (10 * 126) +
      Cardinal(S.Third - $81) * 10 + Cardinal(B - $30));
    S.First := 0;
    S.Second := 0;
    S.Third := 0;
    if CP = 0 then Exit(mbError);
    Exit(mbCodePoint);
  end;
  if S.Second <> 0 then
  begin
    if (B >= $81) and (B <= $FE) then
    begin
      S.Third := B;
      Exit(mbContinue);
    end;
    MultiByteRestore(R, B);
    MultiByteRestore(R, S.Second);
    S.First := 0;
    S.Second := 0;
    Exit(mbError);
  end;
  if S.First <> 0 then
  begin
    if (B >= $30) and (B <= $39) then
    begin
      S.Second := B;
      Exit(mbContinue);
    end;
    Leading := S.First;
    S.First := 0;
    if B < $7F then Offset := $40 else Offset := $41;
    if ((B >= $40) and (B <= $7E)) or ((B >= $80) and (B <= $FE)) then
      CP := IndexCodePoint(INDEX_GB18030, Low(INDEX_GB18030), (Leading - $81) * 190 + (B - Offset));
    if CP <> 0 then Exit(mbCodePoint);
    if B < $80 then MultiByteRestore(R, B);
    Exit(mbError);
  end;
  if B < $80 then
  begin
    CP := B;
    Exit(mbCodePoint);
  end;
  if B = $80 then
  begin
    CP := $20AC;
    Exit(mbCodePoint);
  end;
  if B <= $FE then
  begin
    S.First := B;
    Exit(mbContinue);
  end;
  Result := mbError;
end;

{ Big5's decoder's handler; CP2 is the second code point of the four pointers that decode to two }
function Big5DecodeByte(var S: TMultiByteState; B: Byte; EOQ: Boolean; var R: TMultiByteRestored;
  out CP, CP2: Cardinal): TMultiByteResult;
var Leading: Byte; Offset, Ptr: Integer;
begin
  CP := 0;
  CP2 := 0;
  if EOQ then
  begin
    if S.First = 0 then Exit(mbFinished);
    S.First := 0;
    Exit(mbError);
  end;
  if S.First <> 0 then
  begin
    Leading := S.First;
    S.First := 0;
    Ptr := -1;
    if B < $7F then Offset := $40 else Offset := $62;
    if ((B >= $40) and (B <= $7E)) or ((B >= $A1) and (B <= $FE)) then Ptr := (Leading - $81) * 157 + (B - Offset);
    case Ptr of
      1133: begin CP := $CA; CP2 := $304; end;
      1135: begin CP := $CA; CP2 := $30C; end;
      1164: begin CP := $EA; CP2 := $304; end;
      1166: begin CP := $EA; CP2 := $30C; end;
    else
      CP := Big5CodePoint(Ptr);
    end;
    if CP <> 0 then Exit(mbCodePoint);
    if B < $80 then MultiByteRestore(R, B);
    Exit(mbError);
  end;
  if B < $80 then
  begin
    CP := B;
    Exit(mbCodePoint);
  end;
  if (B >= $81) and (B <= $FE) then
  begin
    S.First := B;
    Exit(mbContinue);
  end;
  Result := mbError;
end;

{ EUC-JP's decoder's handler }
function EucJpDecodeByte(var S: TMultiByteState; B: Byte; EOQ: Boolean; var R: TMultiByteRestored;
  out CP: Cardinal): TMultiByteResult;
var Leading: Byte; Ptr: Integer;
begin
  CP := 0;
  if EOQ then
  begin
    if S.First = 0 then Exit(mbFinished);
    S.First := 0;
    Exit(mbError);
  end;
  if (S.First = $8E) and (B >= $A1) and (B <= $DF) then
  begin
    S.First := 0;
    CP := $FF61 - $A1 + B;
    Exit(mbCodePoint);
  end;
  if (S.First = $8F) and (B >= $A1) and (B <= $FE) then
  begin
    S.Flag := True;
    S.First := B;
    Exit(mbContinue);
  end;
  if S.First <> 0 then
  begin
    Leading := S.First;
    S.First := 0;
    if (Leading >= $A1) and (Leading <= $FE) and (B >= $A1) and (B <= $FE) then
    begin
      Ptr := (Leading - $A1) * 94 + B - $A1;
      if S.Flag then CP := IndexCodePoint(INDEX_JIS0212, Low(INDEX_JIS0212), Ptr)
      else CP := IndexCodePoint(INDEX_JIS0208, Low(INDEX_JIS0208), Ptr);
    end;
    S.Flag := False;
    if CP <> 0 then Exit(mbCodePoint);
    if B < $80 then MultiByteRestore(R, B);
    Exit(mbError);
  end;
  if B < $80 then
  begin
    CP := B;
    Exit(mbCodePoint);
  end;
  if (B = $8E) or (B = $8F) or ((B >= $A1) and (B <= $FE)) then
  begin
    S.First := B;
    Exit(mbContinue);
  end;
  Result := mbError;
end;

{ ISO-2022-JP's decoder's handler }
function Iso2022JpDecodeByte(var S: TMultiByteState; B: Byte; EOQ: Boolean; var R: TMultiByteRestored;
  out CP: Cardinal): TMultiByteResult;
var Leading: Byte; NewState: Integer; WasOutput, Ok: Boolean;
begin
  CP := 0;
  case S.IsoState of
    ISO2022JP_ASCII, ISO2022JP_ROMAN, ISO2022JP_KATAKANA, ISO2022JP_LEADING_BYTE:
      begin
        if EOQ then Exit(mbFinished);
        if B = $1B then
        begin
          S.IsoState := ISO2022JP_ESCAPE_START;
          Exit(mbContinue);
        end;
        S.Flag := False;
        Ok := False;
        case S.IsoState of
          ISO2022JP_ASCII:
            Ok := (B <= $7F) and (B <> $0E) and (B <> $0F);
          ISO2022JP_ROMAN:
            begin
              Ok := (B <= $7F) and (B <> $0E) and (B <> $0F);
              if B = $5C then CP := $A5
              else if B = $7E then CP := $203E;
            end;
          ISO2022JP_KATAKANA:
            if (B >= $21) and (B <= $5F) then
            begin
              Ok := True;
              CP := $FF61 - $21 + B;
            end;
        else
          if (B >= $21) and (B <= $7E) then
          begin
            S.First := B;
            S.IsoState := ISO2022JP_TRAILING_BYTE;
            Exit(mbContinue);
          end;
        end;
        if not Ok then Exit(mbError);
        { ASCII's and Roman's other bytes decode to themselves (byte 0 to U+0000) }
        if CP = 0 then CP := B;
        Exit(mbCodePoint);
      end;
    ISO2022JP_TRAILING_BYTE:
      begin
        if not EOQ and (B = $1B) then
        begin
          S.IsoState := ISO2022JP_ESCAPE_START;
          Exit(mbError);
        end;
        S.IsoState := ISO2022JP_LEADING_BYTE;
        if EOQ or (B < $21) or (B > $7E) then Exit(mbError);
        CP := IndexCodePoint(INDEX_JIS0208, Low(INDEX_JIS0208), (S.First - $21) * 94 + B - $21);
        if CP = 0 then Exit(mbError);
        Exit(mbCodePoint);
      end;
    ISO2022JP_ESCAPE_START:
      begin
        if not EOQ and ((B = $24) or (B = $28)) then
        begin
          S.First := B;
          S.IsoState := ISO2022JP_ESCAPE;
          Exit(mbContinue);
        end;
        if not EOQ then MultiByteRestore(R, B);
        S.Flag := False;
        S.IsoState := S.IsoOutput;
        Exit(mbError);
      end;
  else
    { ISO2022JP_ESCAPE }
    Leading := S.First;
    S.First := 0;
    NewState := -1;
    if not EOQ then
      if (Leading = $28) and (B = $42) then NewState := ISO2022JP_ASCII
      else if (Leading = $28) and (B = $4A) then NewState := ISO2022JP_ROMAN
      else if (Leading = $28) and (B = $49) then NewState := ISO2022JP_KATAKANA
      else if (Leading = $24) and ((B = $40) or (B = $42)) then NewState := ISO2022JP_LEADING_BYTE;
    if NewState >= 0 then
    begin
      S.IsoState := NewState;
      S.IsoOutput := NewState;
      WasOutput := S.Flag;
      S.Flag := True;
      if WasOutput then Exit(mbError);
      Exit(mbContinue);
    end;
    if not EOQ then MultiByteRestore(R, B);
    MultiByteRestore(R, Leading);
    S.Flag := False;
    S.IsoState := S.IsoOutput;
    Result := mbError;
  end;
end;

{ Shift_JIS's decoder's handler }
function ShiftJisDecodeByte(var S: TMultiByteState; B: Byte; EOQ: Boolean; var R: TMultiByteRestored;
  out CP: Cardinal): TMultiByteResult;
var Leading: Byte; Offset, LeadingOffset, Ptr: Integer;
begin
  CP := 0;
  if EOQ then
  begin
    if S.First = 0 then Exit(mbFinished);
    S.First := 0;
    Exit(mbError);
  end;
  if S.First <> 0 then
  begin
    Leading := S.First;
    S.First := 0;
    if B < $7F then Offset := $40 else Offset := $41;
    if Leading < $A0 then LeadingOffset := $81 else LeadingOffset := $C1;
    if ((B >= $40) and (B <= $7E)) or ((B >= $80) and (B <= $FC)) then
    begin
      Ptr := (Leading - LeadingOffset) * 188 + B - Offset;
      { the EUDC range: Windows decodes it to the Private Use Area }
      if (Ptr >= 8836) and (Ptr <= 10715) then
      begin
        CP := $E000 - 8836 + Ptr;
        Exit(mbCodePoint);
      end;
      CP := IndexCodePoint(INDEX_JIS0208, Low(INDEX_JIS0208), Ptr);
    end;
    if CP <> 0 then Exit(mbCodePoint);
    if B < $80 then MultiByteRestore(R, B);
    Exit(mbError);
  end;
  if B <= $80 then
  begin
    CP := B;
    Exit(mbCodePoint);
  end;
  if (B >= $A1) and (B <= $DF) then
  begin
    CP := $FF61 - $A1 + B;
    Exit(mbCodePoint);
  end;
  if ((B >= $81) and (B <= $9F)) or ((B >= $E0) and (B <= $FC)) then
  begin
    S.First := B;
    Exit(mbContinue);
  end;
  Result := mbError;
end;

{ EUC-KR's decoder's handler }
function EucKrDecodeByte(var S: TMultiByteState; B: Byte; EOQ: Boolean; var R: TMultiByteRestored;
  out CP: Cardinal): TMultiByteResult;
var Leading: Byte;
begin
  CP := 0;
  if EOQ then
  begin
    if S.First = 0 then Exit(mbFinished);
    S.First := 0;
    Exit(mbError);
  end;
  if S.First <> 0 then
  begin
    Leading := S.First;
    S.First := 0;
    if (B >= $41) and (B <= $FE) then
      CP := IndexCodePoint(INDEX_EUC_KR, Low(INDEX_EUC_KR), (Leading - $81) * 190 + (B - $41));
    if CP <> 0 then Exit(mbCodePoint);
    if B < $80 then MultiByteRestore(R, B);
    Exit(mbError);
  end;
  if B < $80 then
  begin
    CP := B;
    Exit(mbCodePoint);
  end;
  if (B >= $81) and (B <= $FE) then
  begin
    S.First := B;
    Exit(mbContinue);
  end;
  Result := mbError;
end;

{ the multi-byte decoder of encoding Enc over the N bytes at Data, from state S, which it leaves as the decoder's
  state after them: a stream stops at the input's end, otherwise the decoder also handles the end of the queue.
  With Dest nil it only counts the code units; with Dest it writes no more than DestCap of them. Each error is one
  U+FFFD; Bad: there was one, and a Fatal pass stops at the first. It polls and charges as Utf8DecodeInto does, each
  input byte once (a restored byte is read again for nothing). False when a limit refused, with its abort pending. }
function MultiByteDecodeInto(Enc: Integer; var S: TMultiByteState; Data: PByte; N: SizeInt;
  Stream, Fatal, Charge: Boolean; Dest: PWideChar; DestCap: SizeInt; out Units: SizeInt; out Bad: Boolean): Boolean;
var I, NextPoll, Charged: SizeInt; R: TMultiByteRestored; B: Byte; EOQ: Boolean; CP, CP2: Cardinal;
  Outcome: TMultiByteResult;

  procedure PutCodePoint(C: Cardinal);
  begin
    if C >= $10000 then
    begin
      DecodePut(Dest, DestCap, Units, $D800 + ((C - $10000) shr 10));
      DecodePut(Dest, DestCap, Units, $DC00 + ((C - $10000) and $3FF));
    end
    else DecodePut(Dest, DestCap, Units, C);
  end;

begin
  Result := True;
  Units := 0;
  Bad := False;
  R.Count := 0;
  I := 0;
  NextPoll := UTF8_DECODE_CHUNK;
  Charged := 0;
  while True do
  begin
    B := 0;
    EOQ := False;
    if R.Count > 0 then
    begin
      Dec(R.Count);
      B := R.Bytes[R.Count];
    end
    else if I < N then
    begin
      if I >= NextPoll then
      begin
        if Charge then Result := PollInstructionUnits(QWord(I - Charged)) else Result := PollInstructionUnits(0);
        if not Result then Exit;
        Charged := I;
        Inc(NextPoll, UTF8_DECODE_CHUNK);
      end;
      B := Data[I];
      Inc(I);
    end
    else if Stream then Break
    else EOQ := True;
    CP2 := 0;
    case Enc of
      ENCODING_GBK, ENCODING_GB18030: Outcome := Gb18030DecodeByte(S, B, EOQ, R, CP);
      ENCODING_BIG5: Outcome := Big5DecodeByte(S, B, EOQ, R, CP, CP2);
      ENCODING_EUC_JP: Outcome := EucJpDecodeByte(S, B, EOQ, R, CP);
      ENCODING_ISO_2022_JP: Outcome := Iso2022JpDecodeByte(S, B, EOQ, R, CP);
      ENCODING_SHIFT_JIS: Outcome := ShiftJisDecodeByte(S, B, EOQ, R, CP);
    else
      Outcome := EucKrDecodeByte(S, B, EOQ, R, CP);
    end;
    case Outcome of
      mbCodePoint:
        begin
          PutCodePoint(CP);
          if CP2 <> 0 then PutCodePoint(CP2);
        end;
      mbError:
        begin
          DecodePut(Dest, DestCap, Units, $FFFD);
          Bad := True;
          if Fatal then Break;
        end;
      mbContinue: ;
      mbFinished: Break;
    end;
  end;
  if Charge then Result := PollInstructionUnits(QWord(I - Charged)) else Result := PollInstructionUnits(0);
end;

{ multiByteDecode(encoding, bytes, state, stream, fatal): bytes decoded with a legacy multi-byte encoding encodingFor
  answered, from the decoder state a streaming decode left (0 for a new decoder); [the text, the decoder's state after
  them], or null when fatal and there is an error. Counted first, then written into a string of that length: one
  allocation, charged before it is made. A SharedArrayBuffer's bytes are decoded from a copy, as utf8Decode decodes
  them. }
function Host_MultiByteDecode(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; Enc, At: Integer; N, Units, Written: SizeInt; Bad, Stream, Fatal, Shared: Boolean; S: PStr;
  Snap, Data: PByte; SnapCharge: THeapExternalCharge; Start, Counted, Rewritten: TMultiByteState;

  { frees the copy, with its charge }
  procedure FreeSnap;
  begin
    if Snap <> nil then FreeMem(Snap);
    Snap := nil;
    SnapCharge.Clear;
  end;

  function Fail: Boolean;
  begin
    FreeSnap;
    Result := False;
  end;

begin
  if (Argc < 5) or not EncodingArg(Args[1], ENCODING_MULTI_BYTE_FIRST, ENCODING_MULTI_BYTE_LAST, Enc) or
    not IsByteArray(Args[2]) or not MultiByteStateUnpack(Args[3], Start) then
    Exit(ThrowTypeError('multiByteDecode: the arguments are not a multi-byte encoding, a byte array, a decoder ' +
      'state and two flags'));
  Stream := Args[4] = VTrue;
  Fatal := Args[5] = VTrue;
  O := ObjOf(Args[2]);
  if TAOutOfBounds(O) then N := 0 else N := TALength(O);
  Shared := (N > 0) and IsSharedBuffer(O^.Aux1);
  Snap := nil;
  SnapCharge := Default(THeapExternalCharge);
  if Shared then
  begin
    { the copy stays charged until it is freed, so the text's reservation counts it }
    if not SnapCharge.TryGrow(N) then Exit(ThrowMemoryLimit);
    Snap := GetMem(N);
    if not SnapshotSharedBytes(Args, Snap, N) then Exit(Fail);
    Data := Snap;
  end
  else Data := TAData(ObjOf(Args[2]));
  Counted := Start;
  if not MultiByteDecodeInto(Enc, Counted, Data, N, Stream, Fatal, True, nil, 0, Units, Bad) then Exit(Fail);
  if Bad and Fatal then
  begin
    Fail;
    Res := VNull;
    Exit(True);
  end;
  if Units > MAX_STRING_LENGTH then
  begin
    Fail;
    Exit(ThrowError('RangeError', 'Invalid string length'));
  end;
  if not ReserveHeap(StringBytes(Units)) then Exit(Fail);
  S := NewString(Units);
  PushRoot(MkPtr(S));
  { the allocation may have moved the view's cell: its bytes are found again (a copy stays where it is) }
  if not Shared then Data := TAData(ObjOf(Args[2]));
  Rewritten := Start;
  if (Units > 0) and not MultiByteDecodeInto(Enc, Rewritten, Data, N, Stream, False, False, StrChars(S), Units,
    Written, Bad) then
  begin
    PopRoots(1);
    Exit(Fail);
  end;
  FreeSnap;
  PushRoot(MkPtr(NewArray(0, 2)));
  { TempTop read once: each threadvar read in a statement of its own }
  At := TempTop - 1;
  PushAt(At, RootAt(At - 1));
  PushAt(At, MkNumber(MultiByteStatePack(Counted)));
  Res := RootAt(At);
  PopRoots(2);
  Result := True;
end;

{ writeLine(text, method): text and a line break on the method's stream (Goccia.ConsoleStreams), or to the host's sink }
threadvar
  ConsoleSink: TConsoleSink;

procedure SetConsoleSink(Sink: TConsoleSink);
begin
  ConsoleSink := Sink;
end;

threadvar
  RejectionSink: TRejectionSink;
  RejectionHolds: THostHolds;

procedure SetRejectionSink(Sink: TRejectionSink; AHolds: THostHolds);
begin
  RejectionSink := Sink;
  RejectionHolds := AHolds;
end;

{ writeLine(line, method) }
function Host_WriteLine(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Sink: TConsoleSink;
begin
  Sink := ConsoleSink;
  if Assigned(Sink) then
    try
      { as a host's function (Goccia.Handles CallFunction) }
      try
        Sink(ArgStr(Args, Argc, 2), ArgStr(Args, Argc, 1));
      except
        on E: EGocciaValueError do
          if E.Status < gvsThrown then raise else Exit(ThrowValueError(E));
        { the host has no room to keep the line (TGocciaEngine.ChargeHostMemory) }
        on E: EHeapExternalMemoryLimit do Exit(ThrowHostRefusal(E));
      end;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        CarryHostException;
        Exit(False);
      end;
    end
  else   { the output's encoder writes an unpaired surrogate as U+FFFD }
    WriteConsoleLine(ConsoleMethodWritesToStderr(string(ArgStr(Args, Argc, 2))), ArgStr(Args, Argc, 1));
  Res := VUndefined;
  Result := True;
end;

{ performanceNow(): what performance.now() answers (an event's timeStamp, console.time) }
function Host_PerformanceNow(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Ms: Double;
begin
  Result := PerformanceNowMs(Ms);
  if Result then Res := MkDouble(Ms);
end;

{ monotonicNow(): the same clock with its fractions, which paced timers follow (prelude/timers.js) }
function Host_MonotonicNow(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(GetNanoseconds / 1000000);
  Result := True;
end;

{ hrNow(): the system's monotonic time in milliseconds, whatever the script's clocks read: the deadlines of real I/O }
function Host_HrNow(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(GetTickMilliseconds);
  Result := True;
end;

type
  TNativeModuleFactories = TDictionary<UnicodeString, TNativeModuleFactory>;
  TModuleProviders = TDictionary<UnicodeString, TModuleProvider>;

  { a module a waiting import asked for: the host owes it, is to be asked for it again (ResumeImports), or gave its Answer,
    which is kept until every import that waits has tried again (lmServed) }
  TLateModuleState = (lmAsked, lmAskAgain, lmArrived, lmServed);
  TLateModule = record
    State: TLateModuleState;
    Answer: TModuleProviderAnswer;
  end;

  { a name that is the fallback's to supply }
  TFallbackName = record
    { the last module that asked for it }
    Importer: UnicodeString;
    { a module came for it, so it is that module's key from then on }
    Supplied: Boolean;
    { what it counts as in the engine's memory }
    Charged: Int64;
  end;

const
  { TFallbackName and its entries in FallbackNames and ImportSpecifiers, without the text }
  FALLBACK_NAME_BYTES = 192;

threadvar
  NativeModuleFactories: TNativeModuleFactories;
  { the modules embedders supply on first import (DefineModuleProvider): only the callback until then }
  ModuleProviders: TModuleProviders;
  ModuleFallback: TModuleFallback;
  { the names that are the fallback's to supply }
  FallbackNames: TDictionary<UnicodeString, TFallbackName>;
  { one of them that got no module, dropped when the next name is taken: its load's error still shows it }
  IdleFallbackName: UnicodeString;
  { the modules that come later, while an import waits: each is asked for once }
  LateModules: TDictionary<UnicodeString, TLateModule>;
  { one of them arrived and the waiting imports have not tried again; one was served }
  LateArrived, LateServed: Boolean;
  { each module key the resolver answered, and the first specifier that resolved to it. Looked up once for each
    resolution, so by hash (#3016). Keys are compared exactly, as Goccia.Modules' records are: two keys that differ in
    case are two modules }
  ImportSpecifiers: TDictionary<UnicodeString, UnicodeString>;
  { realm and key of each native factory still running: a load that reaches the same module again before the
    factory returned is refused, because its record is published only after the factory succeeds }
  ActiveNativeFactories: TList<UnicodeString>;

function IsFallbackName(const Key: UnicodeString): Boolean;
var Names: TDictionary<UnicodeString, TFallbackName>;
begin
  Names := FallbackNames;
  Result := (Names <> nil) and Names.ContainsKey(Key);
end;

{ the goccia: namespace is the runtime's, including modules a test or bench host installs later }
function IsRuntimeName(const Name: UnicodeString): Boolean;
begin
  Result := LowerCase(Copy(Name, 1, 7)) = 'goccia:';
end;

{ whether a name that nothing else knows is the fallback's to supply: never a file's path or URL, nor a name of the
  runtime's goccia: namespace, and not for a load that sets the engine up. A name the fallback supplied stays that
  module's once there is no fallback any more }
function FallbackMaySupply(const Name: UnicodeString): Boolean;
var Fallback: TModuleFallback;
begin
  Fallback := ModuleFallback;
  Result := (Assigned(Fallback) or IsFallbackName(Name)) and ReachesHostSettings(CurrentLoadRules) and (Name <> '') and
    not CharInSet(Name[1], ['/', '\', '<']) and not ((Length(Name) > 1) and (Name[2] = ':')) and
    (Name <> '.') and (Name <> '..') and not IsRelativeSpecifier(Name) and not IsFileURL(Name) and
    not IsRuntimeName(Name) and IsWellFormedUTF16(Name);
end;

{ Name is forgotten, unless the fallback supplied its module }
procedure DropFallbackName(const Name: UnicodeString);
var Entry: TFallbackName;
begin
  if (FallbackNames = nil) or not FallbackNames.TryGetValue(Name, Entry) or Entry.Supplied then Exit;
  FallbackNames.Remove(Name);
  if ImportSpecifiers <> nil then ImportSpecifiers.Remove(Name);
  HeapNativeCharge(-Entry.Charged, False);
end;

{ Name, imported as Spec, is the key of a module of the fallback's. A script can make up any number of names, so one
  that gets no module is dropped again (IdleFallbackName), and what is kept counts as the engine's memory }
procedure TakeFallbackName(const Name, Spec, Importer: UnicodeString);
var Entry: TFallbackName; Charged: Int64;
begin
  if FallbackNames = nil then
    FallbackNames := TDictionary<UnicodeString, TFallbackName>.Create(TSeededUnicodeStringComparer.Create);
  if IdleFallbackName <> Name then DropFallbackName(IdleFallbackName);
  IdleFallbackName := '';
  if not FallbackNames.TryGetValue(Name, Entry) then Entry := Default(TFallbackName);
  { code without a file has a name in angle brackets }
  if (Importer <> '') and (Importer[1] = '<') then Entry.Importer := '' else Entry.Importer := Importer;
  Charged := FALLBACK_NAME_BYTES + Int64(Length(Name) + Length(Spec) + Length(Entry.Importer)) * SizeOf(WideChar);
  HeapNativeCharge(Charged - Entry.Charged, False);
  Entry.Charged := Charged;
  FallbackNames.AddOrSetValue(Name, Entry);
end;

{ a load of the fallback's module Name ended without one }
procedure ReleaseFallbackName(const Name: UnicodeString);
var Late: TLateModule;
begin
  if not IsFallbackName(Name) or FallbackNames[Name].Supplied then Exit;
  { other imports wait for it }
  if (LateModules <> nil) and LateModules.TryGetValue(Name, Late) and (Late.State <> lmServed) then Exit;
  if IdleFallbackName <> Name then DropFallbackName(IdleFallbackName);
  IdleFallbackName := Name;
end;

function SupplyModule(const Specifier: UnicodeString; const Answer: TModuleProviderAnswer): Boolean;
var Late: TLateModule;
begin
  if (LateModules = nil) or not LateModules.TryGetValue(Specifier, Late) or (Late.State >= lmArrived) then Exit(False);
  if Answer.Kind <> mpaLater then
  begin
    Late.State := lmArrived;
    Late.Answer := Answer;
    { the caller's array stays the caller's }
    Late.Answer.Bytecode := Copy(Answer.Bytecode);
    LateModules.AddOrSetValue(Specifier, Late);
    LateArrived := True;
  end;
  Result := True;
end;

{ the waiting imports try again, with the answers that came }
procedure ServeLateModules(AskAgain: Boolean);
var Pair: TPair<UnicodeString, TLateModule>; Late: TLateModule;
begin
  if LateModules <> nil then
    for Pair in LateModules.ToArray do
    begin
      Late := Pair.Value;
      case Late.State of
        lmAsked: if AskAgain then Late.State := lmAskAgain;
        lmArrived: Late.State := lmServed;
      end;
      LateModules.AddOrSetValue(Pair.Key, Late);
    end;
  LateArrived := False;
  LateServed := True;
  ResumeWaitingImports;
end;

{ an attempt of the waiting imports was undone: the next turn makes it, with the answers it had }
procedure ServeLateModulesAgain;
var Pair: TPair<UnicodeString, TLateModule>; Late: TLateModule;
begin
  if (LateModules = nil) or not ImportsWaiting then Exit;
  for Pair in LateModules.ToArray do
  begin
    if Pair.Value.State in [lmServed, lmAskAgain] then LateArrived := True;
    if Pair.Value.State <> lmServed then Continue;
    Late := Pair.Value;
    Late.State := lmArrived;
    LateModules.AddOrSetValue(Pair.Key, Late);
  end;
end;

procedure ResumeImports;
begin
  ServeLateModules(True);
end;

{ the waiting imports try again when a module arrived: True when they do. Without one that waits the answers are for
  the attempts that ResumeImports has queued }
function ServeArrivedModules: Boolean;
begin
  Result := LateArrived and ImportsWaiting;
  if LateArrived then ServeLateModules(False);
end;

{ no import waits for Name any more, and what the host answered is forgotten }
procedure ForgetLateModule(const Name: UnicodeString);
begin
  LateModules.Remove(Name);
  DropFallbackName(Name);
end;

{ once no job is left, the answers the waiting imports have had, and all when none waits: a later import asks again }
procedure ForgetServedModules;
var Pair: TPair<UnicodeString, TLateModule>; Waits: Boolean;
begin
  if (LateModules = nil) or (LateModules.Count = 0) or (PendingJobCount > 0) then Exit;
  Waits := ImportsWaiting;
  if Waits and not LateServed then Exit;
  for Pair in LateModules.ToArray do
    if not Waits or (Pair.Value.State = lmServed) then ForgetLateModule(Pair.Key);
  if not Waits then LateArrived := False;
  LateServed := False;
end;

{ the imports that wait dropped, and what the host still owes them }
procedure DropWaitingImports;
var Name: UnicodeString;
begin
  if LateModules <> nil then
    for Name in LateModules.Keys.ToArray do ForgetLateModule(Name);
  LateArrived := False;
  LateServed := False;
  DiscardWaitingImports;
end;

{ a native factory's or a module provider's key: a host module with no source phase (a provider's answer is not
  asked for a source or typed lookup) }
function NativeModuleRegistered(const Key: UnicodeString): Boolean;
var Factories: TNativeModuleFactories; Providers: TModuleProviders;
begin
  Factories := NativeModuleFactories;
  Providers := ModuleProviders;
  Result := ((Factories <> nil) and Factories.ContainsKey(Key)) or ((Providers <> nil) and Providers.ContainsKey(Key));
end;

{ an address as MockModules keys it: its whole text, U+0001 included, with ASCII letters in either case alike, so a
  consumer that spells a file in another case gets its mock, where FindMock finds both names to be one file, and two
  names that differ in any other code unit stay apart }
function MockKey(const Address: UnicodeString): UnicodeString;
begin
  Result := LowerCase(Address);
end;

{ the vi.mock module of the file at Key, however Key names it: through a symbolic link or a Windows short name too
  (docs/testing-api.md). Two files whose names differ only in case stay apart, as Goccia.Modules's FindModule keeps
  their records }
function FindMock(const Key: UnicodeString; out Mock: TMockModule): Boolean;
var RealPath: UnicodeString;

  function Named(const Name: UnicodeString): Boolean;
  begin
    Result := MockModules.TryGetValue(MockKey(Name), Mock) and ((RealPath = '') or (Mock.RealPath = '') or
      SameHostFileIdentity(string(RealPath), string(Mock.RealPath)));
  end;

begin
  if MockModules = nil then Exit(False);
  RealPath := HostRealFilePath(Key);
  Result := ((RealPath <> '') and MockFiles.TryGetValue(RealPath, Mock)) or Named(Key) or
    ((RealPath <> '') and Named(RealPath));
end;

{ TModuleResolver.ReplacementTest for an import: a mock takes the place of the file at Path }
function MockReplaces(const Path: string): Boolean;
var Mock: TMockModule;
begin
  Result := FindMock(UnicodeString(Path), Mock);
end;

{ and for a mock's own specifier: the mock is about to take the place of whatever file it names }
function MockWillReplace(const Path: string): Boolean;
begin
  Result := True;
end;

{ Resolver's answer, with a CommonJS file that a mock replaces, or that Spec is a mock's own specifier for, resolved
  instead of refused. Resolver may be the host's, or resolving another import whose callback asks for this one, so its
  test is put back }
function ResolveBesideMocks(Resolver: TModuleResolver; const Spec, Importer: string; ForMock: Boolean): string;
var Saved: TModuleResolverReplacementTest;
begin
  Saved := Resolver.ReplacementTest;
  if ForMock then Resolver.ReplacementTest := @MockWillReplace else Resolver.ReplacementTest := @MockReplaces;
  try
    Result := Resolver.Resolve(Spec, Importer);
  finally
    Resolver.ReplacementTest := Saved;
  end;
end;

{ the module Key as its Provider, or without one the fallback, answers for it }
function AnsweredModule(const Key: UnicodeString; const Provider: TModuleProvider; var Exp: TValue): Integer;
var Marker: UnicodeString; I: Integer; Fallback: TModuleFallback; Answer: TModuleProviderAnswer;
  Bytes: RawByteString; Late: TLateModule; Name: TFallbackName; Owed, Ok: Boolean;
begin
  Exp := VUndefined;
  { a load that reaches the same module in the same realm while its provider runs is refused, as a native factory's
    is: the record is published only after the answer }
  Marker := IntToStr(CurRealm) + #0 + Key;
  if ActiveNativeFactories = nil then ActiveNativeFactories := TList<UnicodeString>.Create;
  if ActiveNativeFactories.IndexOf(Marker) >= 0 then
  begin
    ThrowTypeError('The provided module ' + Key + ' is still being supplied');
    Exit(-1);
  end;
  if LateModules = nil then
    LateModules := TDictionary<UnicodeString, TLateModule>.Create(TSeededUnicodeStringComparer.Create);
  Late := Default(TLateModule);
  { another import waits for the answer that the host owes }
  Owed := LateModules.TryGetValue(Key, Late) and (Late.State = lmAsked);
  if Late.State >= lmArrived then Answer := Late.Answer
  else if Owed and LoadMayWait then Exit(HOST_MODULE_LATER)
  else
  begin
    { asked for before the callback runs, which may have the module supplied before it answers that it comes later }
    Late.State := lmAsked;
    LateModules.AddOrSetValue(Key, Late);
    Ok := False;
    Answer := Default(TModuleProviderAnswer);
    ActiveNativeFactories.Add(Marker);
    try
      if Assigned(Provider) then Ok := Provider(Key, Answer)
      else
      begin
        Fallback := ModuleFallback;
        if not FallbackNames.TryGetValue(Key, Name) then Name := Default(TFallbackName);
        if Assigned(Fallback) then Ok := Fallback(Key, Name.Importer, Answer)
        else
        begin
          Ok := True;
          Answer.Kind := mpaUnknown;
        end;
      end;
    finally
      I := ActiveNativeFactories.IndexOf(Marker);
      if I >= 0 then ActiveNativeFactories.Delete(I);
      { what the callback did may have dropped every wait }
      Late := Default(TLateModule);
      LateModules.TryGetValue(Key, Late);
      if not Owed and not (Ok and (Answer.Kind = mpaLater) and LoadMayWait) then LateModules.Remove(Key);
    end;
    if not Ok then
    begin
      if Pending = VUndefined then
        ThrowTypeError('The module provider for ' + Key + ' failed without an error');
      Exit(-1);
    end;
    if Answer.Kind = mpaLater then
      if Late.State >= lmArrived then Answer := Late.Answer
      else
      begin
        if LoadMayWait then LateModules.AddOrSetValue(Key, Late);
        Exit(HOST_MODULE_LATER);
      end
    { this load could not wait and has the module: so do the imports that wait for it }
    else if Owed and (Answer.Kind in [mpaSource, mpaBytecode]) then SupplyModule(Key, Answer);
  end;
  case Answer.Kind of
    mpaFailed:
      begin
        if Answer.ErrorMessage = '' then Answer.ErrorMessage := 'The module ' + Key + ' could not be loaded';
        ThrowError(Answer.ErrorName, Answer.ErrorMessage);
        Exit(-1);
      end;
    mpaUnknown: Exit(0);
    mpaBytecode:
      begin
        { the verifier's bound, before the bytes are copied for it }
        if Length(Answer.Bytecode) > GOCCIA_GBC_MAX_FILE_BYTES then
          SetHostModuleArtifactRefusal(UnicodeString(Format('bytecode file exceeds the %d byte limit',
            [GOCCIA_GBC_MAX_FILE_BYTES])))
        else
        begin
          SetLength(Bytes, Length(Answer.Bytecode));
          if Length(Bytes) > 0 then Move(Answer.Bytecode[0], Bytes[1], Length(Bytes));
          Answer.Bytecode := nil;
          SetHostModuleArtifact(Bytes);
        end;
        Exit(HOST_MODULE_BYTECODE);
      end;
  end;
  Exp := StrFromUnicode(Answer.Source);
  Result := 2;
end;

{ AnsweredModule for a module of the fallback's, whose name is kept only with a module }
function FallbackModule(const Key: UnicodeString; var Exp: TValue): Integer;
var Name: TFallbackName;
begin
  Result := AnsweredModule(Key, nil, Exp);
  case Result of
    2, HOST_MODULE_BYTECODE:
      if FallbackNames.TryGetValue(Key, Name) then
      begin
        Name.Supplied := True;
        FallbackNames.AddOrSetValue(Key, Name);
      end;
    else ReleaseFallbackName(Key);
  end;
end;

{ Goccia.Modules's host hook: native factories and shared.loadHostModule(Key, FilePath) }
function HostModule(const Key, FilePath: UnicodeString; SourceOnly: Boolean; var Exp: TValue): Integer;
var A: array[0..1] of TValue; I: Integer; Factory: TNativeModuleFactory; Factories: TNativeModuleFactories;
  Marker: UnicodeString; Mock: TMockModule; Provider: TModuleProvider; Providers: TModuleProviders;
begin
  if (FilePath = '') and FindMock(Key, Mock) then
  begin
    Exp := StrFromUnicode(Mock.Source);
    HostSourceDiagPath := MockSourceName;
    HostSourceImportBase := MockImportBase;
    Exit(2);
  end;
  Factories := NativeModuleFactories;
  if (FilePath = '') and (Factories <> nil) and Factories.TryGetValue(Key, Factory) then
  begin
    if SourceOnly then Exit(0);
    Marker := IntToStr(CurRealm) + #0 + Key;
    if ActiveNativeFactories = nil then ActiveNativeFactories := TList<UnicodeString>.Create;
    if ActiveNativeFactories.IndexOf(Marker) >= 0 then
    begin
      ThrowTypeError('The native module ' + Key + ' is still being created');
      Exit(-1);
    end;
    ActiveNativeFactories.Add(Marker);
    try
      Exp := VUndefined;
      if Factory(Exp) then Result := 1
      else
      begin
        if Pending = VUndefined then
          ThrowTypeError('The native module factory for ' + Key + ' failed without an error');
        Result := -1;
      end;
    finally
      I := ActiveNativeFactories.IndexOf(Marker);
      if I >= 0 then ActiveNativeFactories.Delete(I);
    end;
    Exit;
  end;
  Providers := ModuleProviders;
  if (FilePath = '') and (Providers <> nil) and Providers.TryGetValue(Key, Provider) then
  begin
    { a typed or source lookup does not ask the provider (NativeModuleWithoutSource) }
    if SourceOnly then Exit(0);
    Exit(AnsweredModule(Key, Provider, Exp));
  end;
  Exp := VUndefined;
  if IsObject(LoadHostModuleV) then
  begin
    PushRoot(StrFromUnicode(Key));
    A[1] := StrFromUnicode(FilePath);
    A[0] := RootAt(TempTop - 1);
    PopRoots(1);
    if not CallValue(LoadHostModuleV, SharedV, @A[0], 2, Exp) then Exit(-1);
  end;
  if IsString(Exp) then Result := 2
  else if Exp <> VUndefined then Result := 1
  else if (FilePath = '') and IsFallbackName(Key) and not SourceOnly then Result := FallbackModule(Key, Exp)
  else
  begin
    Result := 0;
    ReleaseFallbackName(Key);
  end;
end;

{ Goccia.Modules's resolution hook: the host's own modules by their keys, a mock by its address, anything else by the
  CLIs' resolver (Goccia.ModuleResolver); each engine thread's own }
threadvar
  HostResolver: TModuleResolver;
  { a host's resolver, in place of HostResolver }
  ProvidedResolver: TModuleResolver;
  ResolveCandidate: UnicodeString;

procedure SetHostResolver(R: TModuleResolver);
begin
  ProvidedResolver := R;
end;

threadvar
  { the virtual modules whose shadowing of a file was warned about }
  ShadowWarned: TStringList;

threadvar
  EmbedderWork: TEmbedderWork;

function EmbedderWorkPending: Boolean;
var Work: TEmbedderWork;
begin
  Work := EmbedderWork;
  Result := (Work <> nil) and Work.HasPending;
end;

procedure DiscardEmbedderWork;
var Work: TEmbedderWork;
begin
  Work := EmbedderWork;
  if (Work <> nil) and Work.HasPending then Work.Discard;
end;

procedure SetEmbedderWork(Work: TEmbedderWork);
begin
  if EmbedderWork = Work then Exit;
  DiscardEmbedderWork;
  EmbedderWork := Work;
end;

procedure FreeHostModules;
begin
  RealmHostInit := nil;
  FreeAndNil(NativeModuleFactories);
  FreeAndNil(ModuleProviders);
  ModuleFallback := nil;
  FreeAndNil(FallbackNames);
  IdleFallbackName := '';
  FreeAndNil(LateModules);
  LateArrived := False;
  LateServed := False;
  FreeAndNil(ActiveNativeFactories);
  FreeAndNil(ShadowWarned);
  FreeAndNil(HostResolver);
  FreeAndNil(ImportSpecifiers);
  ProvidedResolver := nil;
  ResolveCandidate := '';
end;

procedure HostModulesDone;
begin
  { the embedder's HasPending and Discard may raise }
  try
    DiscardEmbedderWork;
  finally
    EmbedderWork := nil;
    FreeHostModules;
  end;
end;

function TakeResolveCandidate: UnicodeString;
begin
  Result := ResolveCandidate;
  ResolveCandidate := '';
end;

{ the pending exception's message (an error's message property, else its string form), taken }
threadvar
  HostErrorV: TValue;
  HostErrorRootedGen: Integer;
  { HostErrorV holds a thrown value (which may be undefined) }
  HostErrorHeld: Boolean;

function TakeHostError: TValue;
begin
  HostErrorHeld := False;
  if not SameEngine(HostErrorRootedGen) then Exit(VUndefined);
  Result := HostErrorV;
  HostErrorV := VUndefined;
end;

{ the pending exception's string form (Error: message), taken; the error itself stays for the host, as
  TakePendingText's does }
function TakePendingString: UnicodeString;
var S: TValue;
begin
  if FirstInEngine(HostErrorRootedGen) then AddRoot(@HostErrorV);
  HostErrorV := Pending;
  HostErrorHeld := True;
  Pending := VUndefined;
  if ToStringV(HostErrorV, S) and IsString(S) then Result := StrToUnicode(StrOf(S))
  else Result := 'uncaught exception';
  Pending := VUndefined;
end;

function TakePendingText: UnicodeString;
var S: TValue;
begin
  { the error itself stays for the host to describe (TakeHostError) }
  if FirstInEngine(HostErrorRootedGen) then AddRoot(@HostErrorV);
  HostErrorV := Pending;
  HostErrorHeld := True;
  PushRoot(Pending);
  Pending := VUndefined;
  if IsObject(RootAt(TempTop - 1)) and GetV(RootAt(TempTop - 1), AtomMessage, S) and IsString(S) then
    Result := StrToUnicode(StrOf(S))
  else if ToStringV(RootAt(TempTop - 1), S) and IsString(S) then Result := StrToUnicode(StrOf(S))
  else Result := 'uncaught exception';
  Pending := VUndefined;
  PopRoots(1);
end;

{ the parse function of a data format other than JSON: the parse of goccia:json5, goccia:toml or goccia:yaml }
function DataParser(const Ext: UnicodeString; var F: TValue): Boolean;
var Key: UnicodeString; Mods, Factory, M: TValue;
begin
  Result := False;
  Key := LowerCase(Ext);
  if (Key = '.json5') or (Key = '.jsonc') then Key := 'goccia:json5'
  else if Key = '.toml' then Key := 'goccia:toml'
  else if (Key = '.yaml') or (Key = '.yml') then Key := 'goccia:yaml'
  else Exit;
  if not IsObject(SharedV) or not GetV(SharedV, AtomOf('hostModules'), Mods) or not IsObject(Mods) or
     not GetV(Mods, AtomOf(Key), Factory) or not IsCallable(Factory) then Exit;
  if not CallValue(Factory, VUndefined, nil, 0, M) or not IsObject(M) then Exit;
  Result := GetV(M, AtomOf('parse'), F) and IsCallable(F);
end;

threadvar
  { a data parse failed while the memory limit refused it (TakeDataRefused) }
  DataRefused: Boolean;

function TakeDataRefused: Boolean;
begin
  Result := DataRefused;
  DataRefused := False;
end;

{ Text parsed as a data file with extension Ext. JSON is parsed by the realm's own JSON.parse (Goccia.JSON, as a JSON
  module is), never by what the global object's JSON holds now: a script of an earlier run may have replaced JSON or
  its parse, or made either an accessor, and the host's data is still the text it passed (ADRs 0343 and 0352) }
function DataValue(const Text, Ext: UnicodeString; var V: TValue): Boolean;
var F, A: TValue; Refusals: Int64;
begin
  Refusals := MemoryRefusalCount;
  if LowerCase(Ext) = '.json' then Result := JSONTextHook(Text, V)
  else if not DataParser(Ext, F) then
  begin
    Pending := VUndefined;
    Exit(ThrowTypeError('Cannot read globals from a ' + Ext + ' file'));
  end
  else
  begin
    PushRoot(F);
    A := StrFromUnicode(Text);
    Result := CallValue(RootAt(TempTop - 1), VUndefined, @A, 1, V);
    PopRoots(1);
  end;
  if not Result and (MemoryRefusalCount <> Refusals) then DataRefused := True;
end;

{ Spec (or a host file's path) as an error's message shows it: an absolute path (the host's own loads, or one the source wrote) as diagnostics
  show it (--hide-paths, Goccia.DiagnosticPaths); a relative specifier as written }
function ShownSpecifier(const Spec: UnicodeString): UnicodeString;
begin
  if IsAbsoluteFilePath(Spec) then Result := StackSourceForDisplay(Spec) else Result := Spec;
end;

function InjectDataGlobals(const Text, Ext, Path: UnicodeString; var Err: UnicodeString): Boolean;
var Obj, Keys, V: TValue; I, N: Integer; Name: UnicodeString;
begin
  Result := False;
  if not DataValue(Text, Ext, Obj) then
  begin
    DataParseFailed('the globals file "' + ShownSpecifier(Path) + '"');
    Err := TakePendingText;
    Exit;
  end;
  if not IsObject(Obj) or (ObjOf(Obj)^.OKind = okArray) then
  begin
    Err := 'Globals file ' + ShownSpecifier(Path) + ' must contain an object';
    Exit;
  end;
  PushRoot(Obj);
  try
    if not OwnKeys(ObjOf(RootAt(TempTop - 1)), True, Keys) then
    begin
      Err := TakePendingText;
      Exit;
    end;
    PushRoot(Keys);
    try
      N := ArrayLen(ObjOf(Keys));
      for I := 0 to N - 1 do
      begin
        { each name is charged to the step's limits as an instruction, which also looks at its deadline }
        if not PollInterrupt then
        begin
          Err := TakePendingText;
          Exit;
        end;
        Name := StrToUnicode(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]));
        if not GetV(RootAt(TempTop - 2), AtomOf(Name), V) or not InjectGlobalBinding(Name, V) then
        begin
          Err := TakePendingText;
          Exit;
        end;
      end;
      Result := True;
    finally
      PopRoots(1);
    end;
  finally
    PopRoots(1);
  end;
end;

{ a file's bytes as text: UTF-8, without a leading byte order mark }
function DecodeFileUnicode(const Bytes: RawByteString): UnicodeString;
var B: RawByteString;
begin
  B := Bytes;
  SetCodePage(B, CP_UTF8, False);
  Result := UTF8DecodeKeepingNoncharacters(B);
  if (Result <> '') and (Result[1] = #$FEFF) then Delete(Result, 1, 1);
end;

function ReadFileUnicode(const Path: UnicodeString; var Text: UnicodeString): Boolean;
var B: RawByteString;
begin
  Result := ReadFileBytes(Path, B);
  if not Result then Exit;
  Text := DecodeFileUnicode(B);
end;

{ shared.defineVirtualModules(map, base) }
function DefineVirtualModuleMap(Map: TValue; const Base: UnicodeString; var Err: UnicodeString): Boolean;
var F, R: TValue; A: array[0..1] of TValue; Directory: UnicodeString;
begin
  Result := False;
  PushRoot(Map);
  try
    if not IsObject(SharedV) or not GetV(SharedV, AtomOf('defineVirtualModules'), F) or not IsCallable(F) then
    begin
      Err := 'virtual modules are not available';
      Exit;
    end;
    PushRoot(F);
    Directory := Base;
    { Resolve the declaring directory before folding '..' in a relative address. }
    if not SandboxActive and IsAbsoluteFilePath(Base) then
    begin
      Directory := CanonicalCapabilityPath(Base);
      { an address base, not a grant: a directory whose real path is unknown keeps its spelling }
      if Directory = '' then Directory := Base;
    end;
    A[1] := StrFromUnicode(Directory);
    A[0] := RootAt(TempTop - 2);
    Result := CallValue(RootAt(TempTop - 1), VUndefined, @A[0], 2, R);
    PopRoots(1);
    if not Result then Err := TakePendingText;
  finally
    PopRoots(1);
  end;
end;

function DefineManifestVirtualModules(const ManifestPath: UnicodeString; var Err: UnicodeString): Boolean;
var Text, Path: UnicodeString; V: TValue;
begin
  Result := False;
  Path := UnicodeString(ExpandHostFileName(ManifestPath));
  if not ReadFileUnicode(ManifestPath, Text) then
  begin
    Err := 'Cannot read the module manifest ' + ShownSpecifier(Path);
    Exit;
  end;
  if not DataValue(Text, UnicodeString(ExtractFileExt(ManifestPath)), V) then
  begin
    DataParseFailed('the module manifest "' + ShownSpecifier(Path) + '"');
    Err := TakePendingText;
    Exit;
  end;
  Result := DefineVirtualModuleMap(V, UnicodeString(ExtractFileDir(Path)), Err);
end;

function DefineInlineVirtualModule(const Definition, Base: UnicodeString; var Err: UnicodeString): Boolean;
var Sep: Integer; Address, Content: UnicodeString; Map, D, Parsed: TValue;
begin
  Result := False;
  Sep := Pos('=', Definition);
  if Sep <= 1 then
  begin
    Err := 'Invalid --module value "' + Definition + '"; expected name=source or name={descriptor}.';
    Exit;
  end;
  Address := Copy(Definition, 1, Sep - 1);
  Content := Copy(Definition, Sep + 1, MaxInt);
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 1)));
  try
    if (Content <> '') and (Content[1] = '{') then
    begin
      if not DataValue(Content, '.json', Parsed) then begin Err := TakePendingText; Exit; end;
      D := Parsed;
    end
    else
    begin
      PushRoot(MkPtr(NewPlainObject(ObjectProto, 1)));
      PushRoot(StrFromUnicode(Content));
      DefineOwn(RootAt(TempTop - 2), AtomOf('content'), RootAt(TempTop - 1), pfDefault);
      PopRoots(1);
      D := RootAt(TempTop - 1);
      PopRoots(1);
    end;
    Map := RootAt(TempTop - 1);
    DefineOwn(Map, AtomOf(Address), D, pfDefault);
    Result := DefineVirtualModuleMap(RootAt(TempTop - 1), Base, Err);
  finally
    PopRoots(1);
  end;
end;

threadvar
  GuestLoadsOn: Boolean;   { (GuestLoads, which is declared further down) }
  { the realm the host's globals are in (InstallHostGlobals) }
  HostRealm: Integer;
  { the host keeps escape and unescape, and ShadowRealm (InstallHostGlobals) }
  HostAnnexB, HostShadowRealm: Boolean;
  { it has given its realm all its web globals (not a Bare one) }
  HostIsWhole: Boolean;
  { the room a further realm needs, by the last one that did not fit (CreateHostRealm), 0 before one was refused }
  HostRealmBytes: Int64;

{ a module the host evaluates for itself, or for a config (GuestLoadsOn) in a realm of its own: what it leaves on its
  global object does not reach the script's }
function EvaluateHostModule(const Path: UnicodeString; var NS: TValue): Boolean;
var R, Caller: Integer;
begin
  if not GuestLoadsOn then Exit(EvaluateModuleNamespace(Path, NS));
  if not CreateRealmOrForget(R) then Exit(False);
  Caller := CurRealm;
  SwitchRealm(R);
  try
    Result := EvaluateModuleNamespace(Path, NS);
  finally
    SwitchRealm(Caller);
  end;
end;

{ '' when V is data (what JSON carries as it is, at any depth), else what it is; At names where it sits }
function NotData(V: TValue; const At: UnicodeString; var Where: UnicodeString; SeenBase: Integer): UnicodeString;
var T: UnicodeString; O: PObj; P: TValue; Keys, E: TValue; I, N, Self_: Integer; D: Double;
begin
  Result := '';
  Where := At;
  T := TypeOfStr(V);
  if T = 'undefined' then Exit('undefined');
  if T = 'function' then Exit('a function');
  if T = 'bigint' then Exit('a BigInt');
  if T = 'symbol' then Exit('a symbol');
  if T = 'number' then
  begin
    D := NumOf(V);
    if IsNaN(D) or IsInfinite(D) then Exit('a number JSON cannot hold');
    Exit;
  end;
  if not IsObject(V) then Exit;
  for I := SeenBase to TempTop - 1 do
    if RootAt(I) = V then Exit('a circular reference');
  O := ObjOf(V);
  if O^.OKind = okArray then
  begin
    PushRoot(V);
    Self_ := TempTop - 1;
    try
      N := ArrayLen(ObjOf(RootAt(Self_)));
      for I := 0 to N - 1 do
      begin
        if not GetElemV(RootAt(Self_), MkInt(I), E) then begin Pending := VUndefined; Exit('a value that cannot be read'); end;
        Result := NotData(E, At + '[' + UnicodeString(IntToStr(I)) + ']', Where, SeenBase);
        if Result <> '' then Exit;
      end;
    finally
      PopRoots(TempTop - Self_);
    end;
    Exit;
  end;
  P := ProtoOf(O);
  if (O^.OKind <> okPlain) or (IsObject(P) and IsObject(ProtoOf(ObjOf(P)))) then
    Exit('an object that is not a plain object or array');
  PushRoot(V);
  Self_ := TempTop - 1;
  try
    if not OwnKeys(ObjOf(RootAt(Self_)), False, Keys) then begin Pending := VUndefined; Exit('a value that cannot be read'); end;
    PushRoot(Keys);
    N := ArrayLen(ObjOf(Keys));
    for I := 0 to N - 1 do
    begin
      E := ObjOf(RootAt(Self_ + 1))^.Elements^.Data[I];
      if not IsString(E) then Continue;
      T := StrToUnicode(StrOf(E));
      if not GetV(RootAt(Self_), AtomOf(T), E) then begin Pending := VUndefined; Exit('a value that cannot be read'); end;
      Result := NotData(E, At + '.' + T, Where, SeenBase);
      if Result <> '' then Exit;
    end;
  finally
    PopRoots(TempTop - Self_);
  end;
end;

function InjectModuleGlobals(const Path: UnicodeString; var Err: UnicodeString): Boolean;
var NS, Keys, V: TValue; I, N: Integer; Name, What, Where: UnicodeString;
begin
  Result := False;
  if not EvaluateHostModule(UnicodeString(ExpandHostFileName(Path)), NS) then
  begin
    Err := TakePendingText;
    Exit;
  end;
  PushRoot(NS);
  try
    if not OwnKeys(ObjOf(RootAt(TempTop - 1)), True, Keys) then
    begin
      Err := TakePendingText;
      Exit;
    end;
    PushRoot(Keys);
    try
      N := ArrayLen(ObjOf(Keys));
      for I := 0 to N - 1 do
      begin
        { each export is charged to the step's limits as an instruction, which also looks at its deadline }
        if not PollInterrupt then
        begin
          Err := TakePendingText;
          Exit;
        end;
        Name := StrToUnicode(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]));
        if Name = 'default' then Continue;
        { code does not cross from a config's globals module: it exports data only }
        if GuestLoadsOn then
        begin
          if not GetV(RootAt(TempTop - 2), AtomOf(Name), V) then begin Err := TakePendingText; Exit; end;
          What := NotData(V, Name, Where, TempTop);
          if What <> '' then
          begin
            HostErrorV := VUndefined;
            HostErrorHeld := False;
            Err := 'export "' + Where + '" is ' + What + '; a config''s globals module may export data only';
            Exit;
          end;
        end;
        if not GetV(RootAt(TempTop - 2), AtomOf(Name), V) or not InjectGlobalBinding(Name, V) then
        begin
          Err := TakePendingText;
          Exit;
        end;
      end;
      Result := True;
    finally
      PopRoots(1);
    end;
  finally
    PopRoots(1);
  end;
end;

function DefineModuleManifestVirtualModules(const Path: UnicodeString; var Err: UnicodeString): Boolean;
var NS, Map: TValue; Abs: UnicodeString;
begin
  Result := False;
  Abs := UnicodeString(ExpandHostFileName(Path));
  if not EvaluateHostModule(Abs, NS) or not GetV(NS, AtomOf('default'), Map) then
  begin
    Err := TakePendingText;
    Exit;
  end;
  Result := DefineVirtualModuleMap(Map, UnicodeString(ExtractFileDir(Abs)), Err);
end;

{ a config's manifest: a JavaScript or TypeScript module's default export, or a data file's map }
threadvar
  { a config's manifest as the config wrote it, and the path it names: a refusal names it as written }
  ManifestWritten, ManifestPath: UnicodeString;
  { the manifest or extended config a spent limit stopped (TakeAbortedSetUpFile) }
  AbortedManifestPath: UnicodeString;
  { the directory of the config whose loads are being judged: what it names inside its own tree needs no grant }
  GuestScopeDir: string;

function TakeAbortedSetUpFile: UnicodeString;
begin
  Result := AbortedManifestPath;
  AbortedManifestPath := '';
end;

procedure SetGuestScope(const Dir: string);
begin
  if Dir = '' then GuestScopeDir := '' else GuestScopeDir := CanonicalCapabilityPath(Dir);
end;

function DefineManifestPath(const P, Written: UnicodeString; var Err: UnicodeString): Boolean;
var Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(P));
  { spelled as the loader is asked for it (DefineModuleManifestVirtualModules expands it): a config joins a relative
    manifest with '/', which Windows spells '\' once expanded }
  ManifestPath := UnicodeString(ExpandHostFileName(P));
  ManifestWritten := Written;
  try
    if (Ext = '.js') or (Ext = '.mjs') or (Ext = '.ts') or (Ext = '.mts') or (Ext = '.jsx') or (Ext = '.tsx') then
      Result := DefineModuleManifestVirtualModules(P, Err)
    else if not GuestReadAllowed(P, Err) then
    begin
      Err := 'PermissionDenied: read: ' + ShownSpecifier(Written);
      Result := False;
    end
    else Result := DefineManifestVirtualModules(P, Err);
  finally
    { the manifest a spent limit stopped, or whose parse the memory limit refused (the step ends then as the spent
      limit does), is the file a report names }
    if ((LimitAbortKind <> 0) or DataRefused) and (AbortedManifestPath = '') then AbortedManifestPath := ManifestPath;
    ManifestPath := '';
    ManifestWritten := '';
  end;
end;

type
  { a config's two keys that define virtual modules }
  TConfigModuleKey = (cmkModules, cmkModule);
  TConfigModuleKeys = set of TConfigModuleKey;

{ Cleared: the keys that a config extending this one clears, neither read nor judged here }
function DefineConfigVirtualModulesAt(const ConfigPath: UnicodeString; Depth: Integer; Cleared: TConfigModuleKeys;
  var Err: UnicodeString; Held: Boolean = False; const HeldBytes: RawByteString = ''): Boolean; forward;

{ the own data property Name of an object a data file held (a config), undefined when it has none: never a value an
  object the file did not hold gives it, such as one a script of an earlier run put on Object.prototype (ADR 0352) }
function OwnDataValue(O: TValue; const Name: UnicodeString; var V: TValue): Boolean;
var D: TPropDesc; Found: Boolean;
begin
  V := VUndefined;
  Found := False;
  D := Default(TPropDesc);
  Result := GetOwnPropertyV(O, AtomOf(Name), D, Found);
  if Result and Found and D.HasValue then V := D.Value;
end;

{ whether a config's own value of the key Name is an empty array, which clears what the configs it extends define
  with that key }
function ClearsConfigKey(Cfg: TValue; const Name: UnicodeString): Boolean;
var V: TValue;
begin
  if not OwnDataValue(Cfg, Name, V) then begin Pending := VUndefined; Exit(False); end;
  Result := IsObject(V) and (ObjOf(V)^.OKind = okArray) and (ArrayLen(ObjOf(V)) = 0);
end;

{ the configs a config extends ("extends": a path or an array of paths, against its directory), first }
function DefineExtendedConfigs(Cfg: TValue; const Dir: UnicodeString; Depth: Integer; Cleared: TConfigModuleKeys;
  var Err: UnicodeString): Boolean;
var X, E: TValue; I, N: Integer; P: UnicodeString;
begin
  Result := True;
  if not OwnDataValue(Cfg, 'extends', X) then begin Pending := VUndefined; Exit; end;
  if IsString(X) then
  begin
    P := StrToUnicode(StrOf(X));
    if (P <> '') and not IsAbsoluteFilePath(P) then P := Dir + '/' + P;
    Exit(DefineConfigVirtualModulesAt(UnicodeString(ExpandHostFileName(P)), Depth + 1, Cleared, Err));
  end;
  if not IsObject(X) or (ObjOf(X)^.OKind <> okArray) then Exit;
  PushRoot(X);
  try
    N := ArrayLen(ObjOf(X));
    for I := 0 to N - 1 do
    begin
      E := ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I];
      if not IsString(E) then Continue;
      P := StrToUnicode(StrOf(E));
      if (P <> '') and not IsAbsoluteFilePath(P) then P := Dir + '/' + P;
      if not DefineConfigVirtualModulesAt(UnicodeString(ExpandHostFileName(P)), Depth + 1, Cleared, Err) then Exit(False);
    end;
  finally
    PopRoots(1);
  end;
end;

function DefineConfigVirtualModules(const ConfigPath: UnicodeString; var Err: UnicodeString): Boolean;
begin
  Result := DefineConfigVirtualModulesAt(ConfigPath, 0, [], Err);
end;

function DefineConfigVirtualModulesFromBytes(const ConfigPath: UnicodeString; const Bytes: RawByteString;
  var Err: UnicodeString): Boolean;
begin
  Result := DefineConfigVirtualModulesAt(ConfigPath, 0, [], Err, True, Bytes);
end;

function DefineConfigVirtualModulesAt(const ConfigPath: UnicodeString; Depth: Integer; Cleared: TConfigModuleKeys;
  var Err: UnicodeString; Held: Boolean; const HeldBytes: RawByteString): Boolean;
var Text, Dir, P, W: UnicodeString; Cfg, M, E, S: TValue; I, N: Integer; SavedScope: string;
  ClearedBelow: TConfigModuleKeys;
begin
  Result := False;
  if Depth > 32 then begin Err := 'Circular or too-deeply-nested extends in virtual module config: ' +
    ShownSpecifier(ConfigPath); Exit; end;
  if Held then
    Text := DecodeFileUnicode(HeldBytes)
  else if not ReadFileUnicode(ConfigPath, Text) then begin Err := 'Cannot read ' + ShownSpecifier(ConfigPath); Exit; end;
  if not DataValue(Text, UnicodeString(ExtractFileExt(ConfigPath)), Cfg) then
  begin
    Err := TakePendingText;
    { a config this one extends, whose parse a limit stopped, is the file a report names, as a manifest is }
    if ((LimitAbortKind <> 0) or DataRefused) and (AbortedManifestPath = '') then
      AbortedManifestPath := UnicodeString(ExpandHostFileName(ConfigPath));
    Exit;
  end;
  if not IsObject(Cfg) then Exit(True);
  Dir := UnicodeString(ExtractFileDir(ExpandHostFileName(ConfigPath)));
  PushRoot(Cfg);
  SavedScope := GuestScopeDir;
  try
    { what it extends first: its own definitions override them, and an empty array of its own clears them }
    ClearedBelow := Cleared;
    if ClearsConfigKey(RootAt(TempTop - 1), 'modules') then Include(ClearedBelow, cmkModules);
    if ClearsConfigKey(RootAt(TempTop - 1), 'module') then Include(ClearedBelow, cmkModule);
    if not DefineExtendedConfigs(RootAt(TempTop - 1), Dir, Depth, ClearedBelow, Err) then Exit;
    { judged against the config that names them }
    GuestScopeDir := CanonicalCapabilityPath(Dir);
    { "modules": a module map, a manifest path, or an array of manifest paths; each key read as the config's own }
    if not (cmkModules in Cleared) and OwnDataValue(RootAt(TempTop - 1), 'modules', M) and (M <> VUndefined) then
    begin
      if IsString(M) then
      begin
        P := StrToUnicode(StrOf(M));
        W := P;
        if (P <> '') and not IsAbsoluteFilePath(P) then P := Dir + '/' + P;
        if not DefineManifestPath(P, W, Err) then Exit;
      end
      else if IsObject(M) and (ObjOf(M)^.OKind = okArray) then
      begin
        PushRoot(M);
        N := ArrayLen(ObjOf(M));
        for I := 0 to N - 1 do
        begin
          E := ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I];
          if not IsString(E) then begin Err := 'Config module manifests must be paths.'; PopRoots(1); Exit; end;
          P := StrToUnicode(StrOf(E));
          W := P;
          if (P <> '') and not IsAbsoluteFilePath(P) then P := Dir + '/' + P;
          if not DefineManifestPath(P, W, Err) then begin PopRoots(1); Exit; end;
        end;
        PopRoots(1);
      end
      else if not DefineVirtualModuleMap(M, Dir, Err) then Exit;
    end
    else Pending := VUndefined;
    { "module": one definition string, or an array of them }
    if not (cmkModule in Cleared) and OwnDataValue(RootAt(TempTop - 1), 'module', M) and (M <> VUndefined) then
    begin
      if IsString(M) then
      begin
        if not DefineInlineVirtualModule(StrToUnicode(StrOf(M)), Dir, Err) then Exit;
      end
      else if IsObject(M) and (ObjOf(M)^.OKind = okArray) then
      begin
        PushRoot(M);
        N := ArrayLen(ObjOf(M));
        for I := 0 to N - 1 do
        begin
          S := ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I];
          if not IsString(S) then begin Err := 'Config module definitions must be strings.'; PopRoots(1); Exit; end;
          if not DefineInlineVirtualModule(StrToUnicode(StrOf(S)), Dir, Err) then begin PopRoots(1); Exit; end;
        end;
        PopRoots(1);
      end
      else
      begin
        Err := 'Config module must be a definition string or string array.';
        Exit;
      end;
    end
    else Pending := VUndefined;
    Result := True;
  finally
    GuestScopeDir := SavedScope;
    PopRoots(1);
  end;
end;

function InjectInlineGlobal(const Name, ValueText: UnicodeString; var Err: UnicodeString): Boolean;
var V: TValue;
begin
  if not DataValue(ValueText, '.json', V) then
  begin
    { a value the memory limit refused to parse is not text: the call fails with the refusal, wherever it is made }
    if DataRefused then
    begin
      Err := TakePendingText;
      Exit(False);
    end;
    Pending := VUndefined;
    V := StrFromUnicode(ValueText);
  end;
  Result := InjectGlobalBinding(Name, V);
  if not Result then Err := TakePendingText;
end;

{ the registered key of a host module (shared.findHostModule): 1 with Registered, 0 for none, -1 when the lookup
  threw, its error pending (a memory refusal is one: it is not an answer that the key is unregistered) }
function LookupHostModuleKey(const Key: UnicodeString; out Registered: UnicodeString;
  IncludeBareRegistry: Boolean = False): Integer;
var A: array[0..0] of TValue; R, Lookup: TValue; Mock: TMockModule;
begin
  if FindMock(Key, Mock) then
  begin
    Registered := Mock.Address;
    Exit(1);
  end;
  if NativeModuleRegistered(Key) then
  begin
    Registered := Key;
    Exit(1);
  end;
  Result := 0;
  Lookup := FindHostModuleV;
  if IncludeBareRegistry and not IsObject(Lookup) then
    if not GetV(SharedV, AtomOf('findHostModule'), Lookup) then Exit;
  if not IsObject(Lookup) then Exit;
  PushRoot(Lookup);
  try
    { the specifier is the script's, as long as it made it: reserved first, so that the copy the lookup takes does
      not pass the limit beside the string the script holds }
    if not StrFromUnicodeChecked(Key, A[0]) then Exit(-1);
    if not CallValue(RootAt(TempTop - 1), SharedV, @A[0], 1, R) then Result := -1
    else if IsString(R) then
    begin
      Registered := StrToUnicode(StrOf(R));
      Result := 1;
    end;
  finally
    PopRoots(1);
  end;
end;

{ LookupHostModuleKey as a yes or no, for a caller that cannot report an error: one the lookup threw is dropped }
function FindHostModuleKey(const Key: UnicodeString; out Registered: UnicodeString;
  IncludeBareRegistry: Boolean = False): Boolean;
var Found: Integer;
begin
  Found := LookupHostModuleKey(Key, Registered, IncludeBareRegistry);
  if Found < 0 then Pending := VUndefined;
  Result := Found > 0;
end;

function IsHostModuleKey(const Key: UnicodeString): Boolean;
var Registered: UnicodeString;
begin
  Result := IsFallbackName(Key) or FindHostModuleKey(Key, Registered);
end;

{ a module of the host's with no source phase: a native or provided one, and the fallback's unless its name is a virtual
  module's by now }
function NativeModuleWithoutSource(const Key: UnicodeString): Boolean;
var Registered: UnicodeString; Mock: TMockModule;
begin
  Result := not FindMock(Key, Mock) and
    (NativeModuleRegistered(Key) or (IsFallbackName(Key) and not FindHostModuleKey(Key, Registered)));
  if Result then ReleaseFallbackName(Key);
end;

{ a mock's exports are the module whatever type an import of it has: its source is the factory's code, not the JSON, text
  or bytes the type names }
function IsMockKey(const Key: UnicodeString): Boolean;
var Mock: TMockModule;
begin
  Result := FindMock(Key, Mock);
end;

{ this thread's host modules are asked for their keys and their code }
procedure InstallHostModuleHook;
begin
  SetHostModuleHook(@HostModule, @IsHostModuleKey, @NativeModuleWithoutSource, IsObject(LoadHostModuleV),
    @IsMockKey);
end;

{ whether an embedder may register Specifier (a native module or a provided one, What in the messages): a virtual
  address outside the runtime's goccia: namespace that no module uses yet }
function CanRegisterHostModule(const Specifier, What: UnicodeString; var Err: UnicodeString): Boolean;
var Registered: UnicodeString;
begin
  Result := False;
  if IsAbsoluteFilePath(Specifier) or not IsVirtualModuleURI(Specifier) or (Pos(#0, Specifier) > 0) then
  begin
    Err := What + ' specifier must be a virtual address';
    Exit;
  end;
  if IsRuntimeName(Specifier) then
  begin
    Err := What + ' specifier must not use the runtime''s goccia: namespace';
    Exit;
  end;
  if FindHostModuleKey(Specifier, Registered, True) then
  begin
    Err := 'Module is already registered: ' + Registered;
    Exit;
  end;
  { one the fallback supplied: the imports of this realm would go on getting it }
  if ModuleRecordExists(Specifier) then
  begin
    Err := 'Module is already loaded: ' + Specifier;
    Exit;
  end;
  Result := True;
end;

function DefineNativeModule(const Specifier: UnicodeString; Factory: TNativeModuleFactory;
  var Err: UnicodeString): Boolean;
begin
  Result := False;
  if not Assigned(Factory) then
  begin
    Err := 'Native module factory is required';
    Exit;
  end;
  if not CanRegisterHostModule(Specifier, 'Native module', Err) then Exit;
  if NativeModuleFactories = nil then NativeModuleFactories := TNativeModuleFactories.Create;
  NativeModuleFactories.Add(Specifier, Factory);
  InstallHostModuleHook;
  Err := '';
  Result := True;
end;

function DefineModuleProvider(const Specifier: UnicodeString; Provider: TModuleProvider;
  var Err: UnicodeString): Boolean;
begin
  Result := False;
  if not Assigned(Provider) then
  begin
    Err := 'Module provider is required';
    Exit;
  end;
  if not CanRegisterHostModule(Specifier, 'Provided module', Err) then Exit;
  if ModuleProviders = nil then ModuleProviders := TModuleProviders.Create;
  ModuleProviders.Add(Specifier, Provider);
  InstallHostModuleHook;
  Err := '';
  Result := True;
end;

procedure SetModuleFallback(Fallback: TModuleFallback);
begin
  ModuleFallback := Fallback;
  if Assigned(Fallback) then InstallHostModuleHook;
end;

function ResolverUnder(Rules: TLoadRules): TModuleResolver;
begin
  if ReachesHostSettings(Rules) then Result := ProvidedResolver else Result := nil;
  if Result = nil then
  begin
    if HostResolver = nil then
    begin
      HostResolver := TModuleResolver.Create;
      HostResolver.SetExtensions(ModuleImportExtensions);
    end;
    Result := HostResolver;
  end;
end;

function CurrentResolver: TModuleResolver;
begin
  Result := ResolverUnder(CurrentLoadRules);
end;

{ a module's key that is a virtual module's address (a URI such as host:pkg/main or https://..., or a registered name),
  not a path. A name in angle brackets is that of code without a file, such as <eval>, for the whole engine (XImport), and
  no address. 1 for yes, 0 for no, -1 when the lookup threw (LookupHostModuleKey), its error pending }
function LookupVirtualKey(const Key: UnicodeString): Integer;
var Registered: UnicodeString;
begin
  if IsVirtualModuleURI(Key) then Exit(1);
  if (Key = '') or IsAbsoluteFilePath(Key) or (Key[1] = '<') then Exit(0);
  if IsFallbackName(Key) then Exit(1);
  Result := LookupHostModuleKey(Key, Registered);
end;

{ LookupVirtualKey as a yes or no: an error the lookup threw is dropped }
function IsVirtualKey(const Key: UnicodeString): Boolean;
var Found: Integer;
begin
  Found := LookupVirtualKey(Key);
  if Found < 0 then Pending := VUndefined;
  Result := Found > 0;
end;

{ ---- the read policy ---- }

type
  { rdNoProject: a literal import, and the host named no project (ProjectRoot) it could be inside; rdUnresolved: the
    path's real path is unknown (CanonicalCapabilityPath gave ''), which no grant covers }
  TReadDenial = (rdDenied, rdNoProject, rdOutsideProject, rdComputedImport, rdUnresolved);

  { a host candidate the policy refused while the resolver probed it }
  EReadRefused = class(Exception)
  public
    Canonical: string;
    Denial: TReadDenial;
  end;

  TReadPolicy = class
  public
    Caps: TGocciaCapabilities;
    { the project's canonical path ('' without a project, or when its real path is unknown) }
    Root: string;
    ProjectNamed: Boolean;
    Audit: TGocciaReadAudit;
    { the request being resolved, the rules its module's imports follow, and the package that is part of the graph for it:
      the one a literal specifier is resolved in, or the importing file's own (its canonical root, '' for none) }
    Spec: string;
    Literal: Boolean;
    Rules: TLoadRules;
    PackageDir: string;
    { the importing file and the resolver of the request (the provider package check's) }
    Importer: string;
    Resolver: TModuleResolver;
    { the canonical roots of the packages outside the project whose files this engine's literal imports loaded (nil for
      none): as long as the engine, whose loaded modules can import more of their package at any time }
    Packages: TStringList;
    destructor Destroy; override;
    { a new request: ASpec, which AImporter imports ('' for none), its specifier written in the source or computed }
    procedure BeginRequest(const ASpec, AImporter: string; ALiteral: Boolean; ARules: TLoadRules;
      AResolver: TModuleResolver);
    { the node_modules package Dir ('' for none), where a literal bare specifier finds FileName through the import
      capability, is part of the graph. A provider package is not: ProviderGraph alone answers for its files (ADR 0348) }
    procedure EnterPackage(const Dir, FileName: string);
    { the request loads a file: its package, when it has one outside the project, is remembered in Packages }
    procedure KeepPackage;
    { the nearest directory of Packages above Canonical, '' for none }
    function PackageOf(const Canonical: string): string;
    function IsPackageGraph(const Canonical: string): Boolean;
    function IsProjectGraph(const Canonical: string): Boolean;
    { Guest: a config's own load asks, which may read the config's tree (SetGuestScope) }
    function Verdict(const Canonical: string; Literal_, Guest: Boolean; out Denial: TReadDenial): Boolean;
    procedure Probe(const ACandidatePath: string);
  end;

threadvar
  ReadPolicy: TReadPolicy;
  GuestLoads: Boolean;
  ProviderGraph: TProviderGraphCheck;

{ the host's check of a provider package's file, which its set-up loads do not reach; called through a local copy, as
  the other procedural threadvars (see CallBenchProgress) }
function InProviderPackage(const Path, ImportingFile, PackageRoot: string; Rules: TLoadRules): Boolean;
var H: TProviderGraphCheck;
begin
  H := ProviderGraph;
  Result := Assigned(H) and ReachesHostSettings(Rules) and H(Path, ImportingFile, PackageRoot);
end;

{ whether a load by Rules is one a config names (SetGuestLoads), not one of a script whose job runs meanwhile }
function IsConfigLoad(Rules: TLoadRules): Boolean;
begin
  Result := GuestLoads and (Rules <> lrEngine);
end;

{ whether the read policy judges a load by Rules: a script's, whenever it runs (a function a host module left behind
  imports as the guest it runs for), and a config's. The host's own loads are not judged, and neither is a sandbox's,
  whose files are its own }
function LoadIsJudged(Rules: TLoadRules): Boolean;
begin
  Result := (ReadPolicy <> nil) and not SandboxActive and ((Rules = lrEngine) or IsConfigLoad(Rules));
end;

procedure SetProviderGraphCheck(Check: TProviderGraphCheck);
begin
  ProviderGraph := Check;
end;

procedure SetGuestLoads(On: Boolean);
begin
  GuestLoads := On;
  GuestLoadsOn := On;
end;

const
  READ_DENIAL_REASONS: array[TReadDenial] of string = ('read is denied for this path',
    'the host named no project directory and no read grant covers the path',
    'the path is outside the project and no read grant covers it', 'a computed import() or an importValue() needs a read grant',
    'the path''s real path ' + HOST_REAL_PATH_UNKNOWN_CLAUSE + ', so no read scope can judge it');

{ what a read event names: the canonical path, or, when that is unknown, the path as requested made absolute (its
  links not followed), which the event's reason says is unknown }
function ReadSubject(const Canonical, Requested: string): string;
begin
  if Canonical <> '' then Result := Canonical else Result := ExpandHostFileName(Requested);
end;

function GuestReadAllowed(const Path: UnicodeString; var Err: UnicodeString): Boolean;
var Canonical: string; Denial: TReadDenial;
begin
  Result := True;
  if not GuestLoads or (ReadPolicy = nil) or SandboxActive then Exit;
  Canonical := CanonicalCapabilityPath(Path);
  ReadPolicy.PackageDir := '';
  if ReadPolicy.Verdict(Canonical, True, True, Denial) then Exit;
  if Assigned(ReadPolicy.Audit) then
    ReadPolicy.Audit(False, ReadSubject(Canonical, Path), READ_DENIAL_REASONS[Denial]);
  Pending := VUndefined;
  Err := 'PermissionDenied: read: ' + ShownSpecifier(Path);
  Result := False;
end;

procedure SetReadPolicy(On: Boolean; const Caps: TGocciaCapabilities; const ProjectRoot: string;
  Audit: TGocciaReadAudit);
begin
  if not On then
  begin
    FreeAndNil(ReadPolicy);
    Exit;
  end;
  { changed in place: a host can set it from a callback of a resolution that the policy is judging }
  if ReadPolicy = nil then ReadPolicy := TReadPolicy.Create;
  ReadPolicy.Caps := Caps;
  { spelled as the paths it is compared with are (CanonicalCapabilityPath): a root from the working directory can be
    a Windows short name (C:\Users\RUNNER~1\...) that the canonical path of a file inside it spells out in full }
  if ProjectRoot <> '' then ReadPolicy.Root := CanonicalCapabilityPath(ProjectRoot) else ReadPolicy.Root := '';
  ReadPolicy.ProjectNamed := ProjectRoot <> '';
  ReadPolicy.Audit := Audit;
end;

destructor TReadPolicy.Destroy;
begin
  Packages.Free;
  inherited;
end;

procedure TReadPolicy.BeginRequest(const ASpec, AImporter: string; ALiteral: Boolean; ARules: TLoadRules;
  AResolver: TModuleResolver);
var Canonical: string;
begin
  Spec := ASpec;
  Importer := AImporter;
  Literal := ALiteral;
  Rules := ARules;
  Resolver := AResolver;
  PackageDir := '';
  if not Literal or (Importer = '') or (Packages = nil) then Exit;
  { a literal import made by a file of a granted package may name the package's other files. A project file may not,
    even when the project lies in such a package (a workspace that links its root) }
  Canonical := CanonicalCapabilityPath(Importer);
  if not IsProjectGraph(Canonical) then PackageDir := PackageOf(Canonical);
end;

procedure TReadPolicy.EnterPackage(const Dir, FileName: string);
begin
  if not Literal or (Dir = '') or Resolver.IsProviderPackagePath(FileName) then Exit;
  PackageDir := CanonicalCapabilityPath(Dir);
  { a link in node_modules does not open the project's .goccia cache either }
  if (Root <> '') and IsPathWithinScope(PackageDir, Root) and not IsProjectGraph(PackageDir) then PackageDir := '';
end;

procedure TReadPolicy.KeepPackage;
begin
  if (PackageDir = '') or IsProjectGraph(PackageDir) then Exit;
  if Packages = nil then
  begin
    Packages := TStringList.Create;
    Packages.CaseSensitive := True;
    Packages.UseLocale := False;
    Packages.Sorted := True;
    Packages.Duplicates := dupIgnore;
  end;
  Packages.Add(PackageDir);
end;

function TReadPolicy.PackageOf(const Canonical: string): string;
var Parent: string; I: Integer;
begin
  Result := Canonical;
  repeat
    Parent := ExtractFileDir(Result);
    if (Parent = '') or (Parent = Result) then Exit('');
    Result := Parent;
  until Packages.Find(Result, I);
end;

{ inside Dir ('' for no directory) and outside every .goccia directory in it, whose files are provider packages }
function InTree(const Canonical, Dir: string): Boolean;
var Rel: string; I, Start: Integer;
begin
  if (Dir = '') or not IsPathWithinScope(Canonical, Dir) then Exit(False);
  Rel := Copy(Canonical, Length(Dir) + 1, MaxInt);
  Start := 1;
  for I := 1 to Length(Rel) + 1 do
    if (I > Length(Rel)) or (Rel[I] = PathDelim) then
    begin
      if SameText(Copy(Rel, Start, I - Start), PACKAGE_CACHE_DIRECTORY_NAME) then Exit(False);
      Start := I + 1;
    end;
  Result := True;
end;

{ inside the request's package }
function TReadPolicy.IsPackageGraph(const Canonical: string): Boolean;
begin
  Result := InTree(Canonical, PackageDir);
end;

{ inside the project }
function TReadPolicy.IsProjectGraph(const Canonical: string): Boolean;
begin
  Result := InTree(Canonical, Root);
end;

function TReadPolicy.Verdict(const Canonical: string; Literal_, Guest: Boolean; out Denial: TReadDenial): Boolean;
begin
  { no scope, project or package can be compared with a path whose real path is unknown }
  Denial := rdUnresolved;
  if Canonical = '' then Exit(False);
  Denial := rdDenied;
  if Caps.DeniesCanonicalPath(gcRead, Canonical) then Exit(False);
  if Literal_ and IsProjectGraph(Canonical) then Exit(True);
  if Literal_ and Guest and (GuestScopeDir <> '') and IsPathWithinScope(Canonical, GuestScopeDir) then Exit(True);
  if Literal_ and IsPackageGraph(Canonical) then Exit(True);
  if Caps.AllowsCanonicalPath(gcRead, Canonical) then Exit(True);
  if not Literal_ then Denial := rdComputedImport
  else if not ProjectNamed then Denial := rdNoProject
  else Denial := rdOutsideProject;
  Result := False;
end;

{ each candidate the resolver looks at, before it asks the host whether it exists: a refused one stops the
  resolution, so neither the outcome nor which later candidate loads can depend on files the script may not read }
procedure TReadPolicy.Probe(const ACandidatePath: string);
var Canonical: string; Denial: TReadDenial; E: EReadRefused;
begin
  Canonical := CanonicalCapabilityPath(ACandidatePath);
  { a provider package's own file: confined and verified, the import grant covers it }
  if InProviderPackage(ACandidatePath, Importer, Resolver.ProbePackageDirectory, Rules) and
     not Caps.DeniesCanonicalPath(gcRead, Canonical) then Exit;
  EnterPackage(Resolver.ProbePackageDirectory, ACandidatePath);
  if Verdict(Canonical, Literal, IsConfigLoad(Rules), Denial) then Exit;
  E := EReadRefused.Create(Spec);
  E.Canonical := ReadSubject(Canonical, ACandidatePath);
  E.Denial := Denial;
  raise E;
end;

{ the refusal: audited, and a PermissionDenied naming the specifier the script wrote; the host path and the grant
  that would allow it travel only in the host's suggestion (ADR 0108) }
constructor EGocciaPermissionDenied.CreateDenied(const ACapability, AScope, ASuggestion: string);
begin
  inherited Create(ACapability + ': ' + AScope);
  Capability := ACapability;
  Scope := AScope;
  Suggestion := ASuggestion;
end;

{ the resolution's PermissionDenied, made in the host's realm, whose PermissionDenied the CLI installed (a config's
  module runs in a realm of its own) }
function DenyResolution(const Capability, Scope, Suggestion: string): Integer;
var E: TValue; Saved: Integer;
begin
  E := VUndefined;
  Saved := CurRealm;
  if Saved <> HostRealm then SwitchRealm(HostRealm);
  try
    { a refusal of its construction (the memory limit's RangeError) is the rejection instead }
    if not NewPermissionDenied(UnicodeString(Capability), UnicodeString(Scope), UnicodeString(Suggestion), E) then
    begin
      E := Pending;
      Pending := VUndefined;
    end;
  finally
    if Saved <> HostRealm then SwitchRealm(Saved);
  end;
  SetResolveError(E);
  Result := -2;
end;

{ Canonical is the event's subject (ReadSubject) }
function DenyRead(const Spec, Canonical: string; Denial: TReadDenial): Integer;
var Suggestion: string;
begin
  if Assigned(ReadPolicy.Audit) and not ReadPolicy.Audit(False, Canonical, READ_DENIAL_REASONS[Denial]) then
  begin
    SetResolveError(Pending);
    Pending := VUndefined;
    Exit(-2);
  end;
  { the paths as diagnostics show them (--hide-paths, Goccia.DiagnosticPaths). An engine without a project is a Pascal
    host's: every command-line program names one }
  case Denial of
    rdDenied: Suggestion := Format(SSuggestReadDenied, [ShownHostPath(Canonical)]);
    rdNoProject: Suggestion := Format(SSuggestReadNoProject, [ShownHostPath(Canonical),
      ShownHostPath(ExtractFileDir(Canonical))]);
    rdOutsideProject: Suggestion := Format(SSuggestReadNotGranted, [ShownHostPath(Canonical),
      ShownHostPath(ExtractFileDir(Canonical))]);
    rdUnresolved: Suggestion := Format(SSuggestReadUnresolved, [ShownHostPath(Canonical)]);
  else
    if ReadPolicy.ProjectNamed then Suggestion := SSuggestReadComputed else Suggestion := SSuggestReadComputedNoProject;
    Suggestion := Format(Suggestion, [ShownHostPath(Canonical), ShownHostPath(ExtractFileDir(Canonical))]);
  end;
  Result := DenyResolution('read', ShownSpecifier(Spec), Suggestion);
end;

{ a virtual module at the address of a file that exists, which its configuration may not have meant; a vi.mock is there
  to replace the file }
procedure WarnVirtualShadow(const Key, Path: UnicodeString);
var Mock: TMockModule;
begin
  if not IsAbsoluteFilePath(Path) or not HostFileExists(Path) or FindMock(Key, Mock) then Exit;
  if ShadowWarned = nil then ShadowWarned := TStringList.Create;
  if ShadowWarned.IndexOf(Key) >= 0 then Exit;
  ShadowWarned.Add(Key);
  { never an error of the engine's: in the library, standard error is the host program's }
  WriteConsoleLine(True, 'Warning: virtual module "' + Key + '" shadows module "' + StackSourceForDisplay(Path) + '".');
end;

const
  { how long past the run's deadline a provider download's socket may wait: the run's deadline has passed by the
    time it gives up, though the socket's clock and the limit timer's need not agree to the tick }
  PROVIDER_DEADLINE_SLACK_MS = 100;

{ the tick a resolution's provider downloads may not wait past (TModuleResolver.RunDeadline), 0 for none. A download
  runs on a worker this thread waits for, and this thread stops waiting at that tick, whatever the download is
  waiting on, and starts none after it }
function ProviderRunDeadline: QWord;
begin
  Result := LimitDeadline;
  if Result <> 0 then Result := Result + PROVIDER_DEADLINE_SLACK_MS;
end;

{ the run's deadline passed or its host aborted it while it resolved (a provider download it ended) }
function ResolveCutShort: Boolean;
begin
  Result := LimitDeadlinePassed or RunAbortRequested;
end;

{ a host-module lookup that threw (LookupHostModuleKey): the import throws its error }
function ResolveLookupFailed: Integer;
begin
  SetResolveError(Pending);
  Pending := VUndefined;
  Result := -2;
end;

{ a resolution that outlived the run's deadline or its abort (a provider download either ended): the run ends as its
  timeout or the abort ends it, past every handler, instead of with the resolution's own error }
function ResolveTimedOut: Integer;
begin
  AbortInterrupted;
  SetResolveError(Pending);
  Pending := VUndefined;
  Result := -2;
end;

{ the first specifier a module is imported by names it in its load errors (specifierOf) }
procedure NoteImportSpecifier(const Resolved, Spec: UnicodeString);
begin
  if ImportSpecifiers = nil then
    ImportSpecifiers := TDictionary<UnicodeString, UnicodeString>.Create(TSeededUnicodeStringComparer.Create);
  CountModuleRecordLookup(1);
  ImportSpecifiers.TryAdd(Resolved, Spec);
end;

{ Name, which Importer imports as Spec, is a module of the fallback's: HostResolveSpec's result with a virtual key }
function ResolvedByFallback(const Name, Spec, Importer: UnicodeString; out Resolved: UnicodeString): Integer;
begin
  TakeFallbackName(Name, Spec, Importer);
  Resolved := Name;
  NoteImportSpecifier(Name, Spec);
  Result := 1;
end;

{ the file Spec, which Importer imports, resolves to. A judged request (LoadIsJudged) asks the read policy, whose request
  it is until the next one, about each candidate before the host is asked whether it exists. ForMock as
  ResolveBesideMocks has it }
function ResolveUnderPolicy(Resolver: TModuleResolver; const Spec, Importer: string; Judged, Literal: Boolean;
  Rules: TLoadRules; ForMock: Boolean = False): string;
var SavedGuard: TModuleResolverProbeGuard;
begin
  if not Judged then Exit(ResolveBesideMocks(Resolver, Spec, Importer, ForMock));
  ReadPolicy.BeginRequest(Spec, Importer, Literal, Rules, Resolver);
  SavedGuard := Resolver.ProbeGuard;
  Resolver.ProbeGuard := ReadPolicy.Probe;
  try
    Result := ResolveBesideMocks(Resolver, Spec, Importer, ForMock);
  finally
    Resolver.ProbeGuard := SavedGuard;
  end;
end;

function HostResolveSpec(const Spec, Referrer: UnicodeString; out Resolved, RealPath: UnicodeString;
  out VirtualKey: Boolean): Integer;
var Ref: string; Resolver: TModuleResolver; Candidate: UnicodeString; Guard: Boolean; Policy: TReadPolicy;
  Canonical: string; Denial: TReadDenial;
  Literal, ForMock, ProviderAllowed: Boolean;
  SavedPrefer: Boolean;
  SavedDeadline: QWord;
begin
  RealPath := '';
  VirtualKey := True;
  { the import() being resolved: its specifier computed or not (the first resolution takes it) }
  Literal := not ImportComputed;
  ImportComputed := False;
  ForMock := ResolvingMock;
  ResolvingMock := False;
  { a specifier with an embedded NUL names no module, a registered one included: the registry's key for a path judges
    its directories by the text before the NUL, so it would match another module's (ADR 0296) }
  if Pos(#0, Spec) > 0 then
  begin
    { the message in UTF-16, so the specifier is named with every code unit it has, an unpaired surrogate included }
    Resolved := 'Module not found: "' + ShownSpecifier(Spec) + '"';
    Exit(-1);
  end;
  { the import throws what the registry lookup threw, a memory refusal among them, rather than reading as no
    module of that name }
  case LookupHostModuleKey(Spec, Resolved) of
    1:
    begin
      WarnVirtualShadow(Resolved, Spec);
      Exit(1);
    end;
    -1: Exit(ResolveLookupFailed);
  end;
  { a relative specifier in a virtual module resolves against its address, hierarchically }
  if IsRelativeSpecifier(Spec) and (Referrer <> '') and IsVirtualKey(Referrer) then
  begin
    Candidate := ResolveRelativeVirtualAddress(Spec, Referrer);
    case LookupHostModuleKey(Candidate, Resolved) of
      1:
      begin
        NoteImportSpecifier(Resolved, Spec);
        Exit(1);
      end;
      -1: Exit(ResolveLookupFailed);
    end;
    { the module beside one the host supplied is the host's as well, never a file of the working directory }
    if FallbackMaySupply(Candidate) then Exit(ResolvedByFallback(Candidate, Spec, Referrer, Resolved));
    { no module has the address, and an address is in no directory: the specifier names no file (ADR 0094), nor an alias
      or import map's entry for one, whose key is a path. The report shows the address that was looked for }
    ResolveCandidate := Candidate;
    Resolved := 'Module not found: "' + ShownSpecifier(Spec) + '"';
    Exit(-1);
  end;
  { a specifier with an unpaired surrogate names no host file: a missing module, named as written (ADR 0360). Only a
    registered key with the same code units, looked up above, names a module }
  if not IsWellFormedUTF16(Spec) then
  begin
    Resolved := 'Module not found: "' + ShownSpecifier(Spec) + '"';
    Exit(-1);
  end;
  { a registered relative address can name a module even when no file is there }
  if IsRelativeSpecifier(Spec) and (Referrer <> '') and (Referrer[1] <> '<') and not SandboxActive then
  begin
    Candidate := UnicodeString(ExpandHostFileName(IncludeTrailingPathDelimiter(ExtractFileDir(
      ExpandHostFileName(Referrer))) + Spec));
    case LookupHostModuleKey(Candidate, Resolved) of
      1:
      begin
        WarnVirtualShadow(Resolved, Candidate);
        NoteImportSpecifier(Resolved, Spec);
        Exit(1);
      end;
      -1: Exit(ResolveLookupFailed);
    end;
  end;
  Resolver := CurrentResolver;
  if (Referrer = '') or (Referrer[1] = '<') or IsVirtualKey(Referrer) then Ref := ''
  { a sandbox's paths are its own, rooted at / (ExpandFileName would put a Windows drive in front) }
  else if SandboxActive then Ref := Referrer
  else Ref := ExpandHostFileName(Referrer);
  Policy := ReadPolicy;
  { a virtual module's imports are judged too: a config's or a --module definition runs under the script's
    capability set (docs/virtual-modules.md), so it reaches no host file the script could not }
  Guard := LoadIsJudged(CurrentLoadRules);
  try
    SavedPrefer := Resolver.PreferBytecodeCompanions;
    if ResolvingSourcePhase then Resolver.PreferBytecodeCompanions := False;
    SavedDeadline := Resolver.RunDeadline;
    Resolver.RunDeadline := ProviderRunDeadline;
    try
      Resolved := ResolveUnderPolicy(Resolver, Spec, Ref, Guard, Literal, CurrentLoadRules, ForMock);
    finally
      Resolver.RunDeadline := SavedDeadline;
      Resolver.PreferBytecodeCompanions := SavedPrefer;
    end;
    { checked before the result is used: a download can finish after the deadline that the timer has already fired,
      or after the run's abort }
    if ResolveCutShort then Exit(ResolveTimedOut);
    { a .gbc companion (--prefer-bytecode) is held to its source's package policy: a CommonJS file's companion is
      refused as the file would be, unless a mock replaces it }
    if SameText(ExtractFileExt(Resolved), '.gbc') and (Resolver.LastCompanionSourcePath <> '') and
       not (ForMock or MockReplaces(Resolved)) then
      Resolver.ValidateCompanionSourcePath(Resolver.LastCompanionSourcePath);
    if FindHostModuleKey(Resolved, Candidate) then
    begin
      WarnVirtualShadow(Candidate, Resolved);
      Resolved := Candidate;
      VirtualKey := True;
    end
    else
    begin
      VirtualKey := IsVirtualModuleURI(Resolved);
      if VirtualKey and FallbackMaySupply(Resolved) then TakeFallbackName(Resolved, Spec, Referrer);
    end;
    { Pass the path judged by the final read check through to the loader, including on cache hits. }
    if not VirtualKey then RealPath := HostRealFilePath(Resolved);
    if Guard and not VirtualKey then
    begin
      Canonical := RealPath;
      if Canonical = '' then Canonical := CanonicalCapabilityPath(Resolved);
      Policy.EnterPackage(Resolver.LastPackageDirectory, Resolved);
      ProviderAllowed := InProviderPackage(Resolved, Ref, Resolver.LastPackageDirectory, CurrentLoadRules) and
        not Policy.Caps.DeniesCanonicalPath(gcRead, Canonical);
      if not ProviderAllowed and not Policy.Verdict(Canonical, Literal, IsConfigLoad(CurrentLoadRules), Denial) then
      begin
        if (ManifestPath <> '') and (Spec = ManifestPath) then
          Exit(DenyRead(ManifestWritten, ReadSubject(Canonical, Resolved), Denial));
        Exit(DenyRead(Spec, ReadSubject(Canonical, Resolved), Denial));
      end;
      Policy.KeepPackage;
      if Assigned(Policy.Audit) and not ProviderAllowed and
         not (Literal and (Policy.IsProjectGraph(Canonical) or Policy.IsPackageGraph(Canonical))) and
         not Policy.Audit(True, Canonical, 'a read grant covers the path') then
      begin
        SetResolveError(Pending);
        Pending := VUndefined;
        Exit(-2);
      end;
    end;
    { a .cjs file is CommonJS, which no import loads as module code, wherever it resolved from (ADR 0223): judged by
      the file it is, through a symlink too. A typed import (bytes, text, data) runs nothing; an entry, which has no
      referrer, is a Script (ADR 0212); a mock is resolved to replace the file (one in place has a virtual key) }
    if not VirtualKey and (Referrer <> '') and not ResolvingTypedImport and not ForMock then
    begin
      if RealPath <> '' then Canonical := RealPath else Canonical := Resolved;
      if IsCommonJSFileName(Canonical) then
        raise EModuleIsCommonJS.CreateCommonJSFile(Spec, Resolved);
    end;
    NoteImportSpecifier(Resolved, Spec);
    Result := 1;
  except
    on E: EReadRefused do
      if (ManifestPath <> '') and (Spec = ManifestPath) then
        Result := DenyRead(ManifestWritten, E.Canonical, E.Denial)
      else Result := DenyRead(E.Message, E.Canonical, E.Denial);
    on E: EGocciaPermissionDenied do
      Result := DenyResolution(E.Capability, E.Scope, E.Suggestion);
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      { a provider download the run's deadline or its abort cut short fails as the timeout or the abort, not as an
        error import() can catch }
      if ResolveCutShort then Exit(ResolveTimedOut);
      if (E is EModuleNameUnknown) and FallbackMaySupply(Spec) then
        Exit(ResolvedByFallback(Spec, Spec, Referrer, Resolved));
      Resolved := UTF8DecodeKeepingNoncharacters(E.Message);
      if IsAbsoluteFilePath(Spec) then
        Resolved := StringReplace(Resolved, Spec, ShownSpecifier(Spec), [rfReplaceAll]);
      if E is EModuleNotFound then ResolveCandidate := EModuleNotFound(E).ResolvedCandidatePath;
      Result := -1;
    end;
  end;
end;

{ protoFrom(newTarget, default): 10.1.14 GetPrototypeFromConstructor for a host prelude's interface object (DOMException,
  Blob, File): newTarget's prototype property when it is an object, else default. GetFunctionRealm(newTarget) runs as
  it does for a built-in, so a revoked proxy, also behind a bound function, is a TypeError }
function Host_ProtoFrom(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if Argc < 2 then Exit(ThrowTypeError('protoFrom needs a constructor and a default prototype'));
  Result := GetPrototypeFromConstructor(Args[1], Args[2], Res);
end;

{ newError(proto, name, message): allocates an okError object with [[Prototype]] = proto and attaches a stack whose
  first line comes directly from name and message (no prototype lookup, no text parsing), so a script's prototype
  mutations cannot alter the header or inject frames, and records name and message for the host's report of it
  (SetErrorHeader), as a DOMException has no own name or message. InlineCap 6 holds stack, the two header slots and
  the private fields DOMException stamps on it without an overflow array. }
function Host_NewError(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; Nm, Msg: UnicodeString;
begin
  if (Argc < 3) or not IsObject(Args[1]) or not IsString(Args[2]) or not IsString(Args[3]) then
    Exit(ThrowTypeError('newError needs a prototype object and string name and message'));
  Nm := StrToUnicode(StrOf(Args[2]));
  Msg := StrToUnicode(StrOf(Args[3]));
  O := NewObject(RootShapeFor(Args[1]), 6, okError);
  Res := MkPtr(O);
  PushRoot(Res);
  { the stack, as long as the message: reserved }
  if not AttachStackWithHeader(Res, Nm, Msg, True) then begin PopRoots(1); Exit(False); end;
  if not SetErrorHeader(RootAt(TempTop - 1), Nm, Msg) then begin PopRoots(1); Exit(False); end;
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ errorHeader(e): [name, message], the ones an error made by newError was made with, or undefined for any other value;
  the prelude's report of an uncaught error falls back to it where name and message are not string data properties,
  as the host's own printers do (Goccia.Thrown ThrownText), and no getter or trap runs }
function Host_ErrorHeader(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Nm, Msg: UnicodeString;
begin
  Res := VUndefined;
  Result := True;
  if (Argc < 1) or not ErrorHeader(Args[1], Nm, Msg) then Exit;
  PushRoot(MkPtr(NewArray(0, 2)));
  { the message, as long as the script's: reserved }
  Result := PushStrAt(TempTop - 1, Nm) and PushStrAt(TempTop - 1, Msg);
  if Result then Res := RootAt(TempTop - 1);
  PopRoots(1);
end;

// nameProxy(proxy, name): records the built-in function name of a prelude interface-object Proxy (DOMException, Blob,
// File) so Function.prototype.toString prints "function <name>() { [native code] }" without running traps or getters
// and without changing script-created Proxies. The atom lives outside the collected heap. A Proxy that is not
// callable has no such text to print, so it is refused like any other wrong argument.
function Host_NameProxy(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj;
begin
  if (Argc < 2) or not IsObject(Args[1]) or (ObjOf(Args[1])^.OKind <> okProxy) or
     ((ObjOf(Args[1])^.OFlags and 16) = 0) or not IsString(Args[2]) then
    Exit(ThrowTypeError('nameProxy needs a callable Proxy and a string name'));
  O := ObjOf(Args[1]);
  O^.Native := Pointer(AtomOf(StrToUnicode(StrOf(Args[2]))));
  Res := Args[1];
  Result := True;
end;

{ promiseState(p): [0 pending | 1 fulfilled | 2 rejected, the value or reason], or undefined for anything else }
function Host_PromiseState(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Status: Integer; V: TValue;
begin
  Res := VUndefined;
  Result := True;
  if (Argc < 1) or not IsPromiseValue(Args[1]) then Exit;
  V := VUndefined;
  Status := PromiseStatus(Args[1], V);
  PushRoot(V);
  PushRoot(MkPtr(NewArray(0, 2)));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), MkNumber(Status));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), RootAt(TempTop - 2));
  Res := RootAt(TempTop - 1);
  PopRoots(2);
end;

{ promiseHandled(p): p.[[PromiseIsHandled]], for the events prelude's notification (HTML 8.1.4.7) }
function Host_PromiseHandled(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool((Argc >= 1) and PromiseIsHandled(Args[1]));
  Result := True;
end;

{ nextRejected(list): the next promise of the list a rejection task notifies about, which no longer keeps it, or
  undefined }
function Host_NextRejected(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := VUndefined;
  if Argc >= 1 then NextRejected(Args[1], Res);
  Result := True;
end;

{ rejectionNotified(p, canceled): the notification fired unhandledrejection for p (canceled when a listener canceled
  it); p, if it still has no handler, joins the outstanding rejected promises (Goccia.Promise MarkRejectionNotified) }
function Host_RejectionNotified(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if Argc >= 1 then MarkRejectionNotified(Args[1], (Argc >= 2) and (Args[2] = VTrue));
  Res := VUndefined;
  Result := True;
end;

function ReplFormat(V: TValue; Color: Boolean; var Text: UnicodeString): Boolean;
var F, R: TValue; A: array[0..1] of TValue;
begin
  Text := '';
  if not IsObject(SharedV) or not GetV(SharedV, AtomOf('replFormat'), F) or not IsCallable(F) then
  begin
    Result := ToStringV(V, R) and IsString(R);
    if Result then Text := StrToUnicode(StrOf(R));
    Exit;
  end;
  A[0] := V;
  A[1] := MkBool(Color);
  Result := CallValue(F, VUndefined, @A[0], 2, R);
  if Result and IsString(R) then Text := StrToUnicode(StrOf(R));
end;

{ moduleLoaded(key): whether a module record is keyed key (a virtual module may not replace it) }
function Host_ModuleLoaded(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(ModuleRecordExists(ArgStr(Args, Argc, 1)));
  Result := True;
end;

function Host_NativeModuleRegistered(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(NativeModuleRegistered(ArgStr(Args, Argc, 1)));
  Result := True;
end;

{ readText(path): a file's text, decoded as UTF-8 without a BOM; undefined when it cannot be read }
function Host_ReadText(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var B: RawByteString; Path, FilePath: UnicodeString;
begin
  Res := VUndefined;
  Result := True;
  Path := ArgStr(Args, Argc, 1);
  FilePath := ArgStr(Args, Argc, 2);
  if Path = '' then Exit;
  if not ReadModuleBytes(Path, FilePath, B) then Exit(Pending = VUndefined);
  if (Length(B) >= 3) and (B[1] = #$EF) and (B[2] = #$BB) and (B[3] = #$BF) then Delete(B, 1, 3);
  SetCodePage(B, CP_UTF8, False);
  Result := StrFromUnicodeChecked(UTF8DecodeKeepingNoncharacters(B), Res);
end;

{ fileSize(path): a file's size in bytes, -1 when it cannot be read }
{ isAbsolutePath(path): whether path names a file from the root (IsAbsoluteFilePath: a drive on Windows) }
function Host_IsAbsolutePath(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if IsAbsoluteFilePath(ArgStr(Args, Argc, 1)) then Res := VTrue else Res := VFalse;
  Result := True;
end;

{ expandPath(dir, rel): on Windows, rel under the directory dir expanded as GocciaScript's resolver spells the paths
  it resolves (ExpandFileName: '\' separators, '.' and '..' folded); '' elsewhere, and for a rel with an unpaired
  surrogate, which UTF-8 would drop (ADR 0360), where the prelude joins with '/' }
function Host_ExpandPath(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := StrFromUnicode('');
{$IFDEF MSWINDOWS}
  if IsWellFormedUTF16(ArgStr(Args, Argc, 2)) then
    Res := StrFromUnicode(UnicodeString(ExpandHostFileName(IncludeTrailingPathDelimiter(
      ArgStr(Args, Argc, 1)) + ArgStr(Args, Argc, 2))));
{$ENDIF}
  Result := True;
end;

{ A virtual file can have no disk counterpart. Resolve its parent directory and keep its configured name. An address
  with an unpaired surrogate is its own key: UTF-8 would drop the surrogate, and the key would be another file's
  (ADR 0360). }
function Host_VirtualFileKey(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Key: UnicodeString; Directory, Path: string;
begin
  Key := ArgStr(Args, Argc, 1);
  if not SandboxActive and IsAbsoluteFilePath(Key) and IsWellFormedUTF16(Key) then
  begin
    Path := ExpandHostFileName(Key);
    Directory := CanonicalCapabilityPath(ExtractFileDir(Path));
    { a key, not a grant: a directory whose real path is unknown keeps its spelling }
    if Directory = '' then Directory := ExtractFileDir(Path);
    Key := IncludeTrailingPathDelimiter(Directory) + ExtractFileName(Path);
  end;
  Result := StrFromUnicodeChecked(Key, Res);
end;

function Host_FileSize(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var SR: TSearchRec; Path: string; B: RawByteString;
begin
  Res := MkInt(-1);
  Result := True;
  { a sandbox's file: through the thread's file reader }
  if SandboxActive then
  begin
    if ReadFileBytes(ArgStr(Args, Argc, 1), B) then Res := MkNumber(Length(B));
    Exit;
  end;
  Path := ArgStr(Args, Argc, 1);
  if HostPathIsMalformed(Path) then Exit;
  if FindFirst(Path, faAnyFile, SR) = 0 then
  begin
    Res := MkNumber(SR.Size);
    FindClose(SR);
  end;
end;

{ setClock(epochMs, monoMs): the mocked clocks (NaN: the engine's own, the host's or else the system's) }
function Host_SetClock(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var E, M: Double;
begin
  if Argc >= 1 then E := PrimitiveToNumber(Args[1]) else E := NaN;
  if Argc >= 2 then M := PrimitiveToNumber(Args[2]) else M := NaN;
  SetClockOverride(E, M);
  Res := VUndefined;
  Result := True;
end;

{ passTime(ms): the virtual timers' clock goes on by ms without real time passing, and the script's clocks with it when
  they follow the timers }
function Host_PassTime(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if ClocksFollowTimers and (Argc >= 1) then PassScriptTime(PrimitiveToNumber(Args[1]));
  Res := VUndefined;
  Result := True;
end;

{ clocksFollowTimers(): whether they do }
function Host_ClocksFollowTimers(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(ClocksFollowTimers);
  Result := True;
end;

{ timeOrigin(): performance.timeOrigin (Goccia.Core TimeOriginInit) }
function Host_TimeOrigin(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Ms: Double;
begin
  Ms := TimeOriginMs;
  Res := MkNumber(Ms);
  Result := True;
end;

{ realNow(): the engine's own epoch time in milliseconds, whatever is mocked }
function Host_RealNow(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Ms: Double;
begin
  Result := HostEpochMs(Ms);
  if Result then Res := MkNumber(Ms);
end;

{ asyncGet() and asyncSet(v): the async context (Goccia.Promise) }
function Host_AsyncGet(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := GetAsyncContext;
  Result := True;
end;

function Host_AsyncSet(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if Argc >= 1 then SetAsyncContext(Args[1]) else SetAsyncContext(VUndefined);
  Res := VUndefined;
  Result := True;
end;

{ astParse(source, jsx, module, tokens, expressions, fileName[, compat]): goccia:ast's parse as JSON text
  (Goccia.AST.Report). When compat is omitted or undefined, the host's language modes apply; when an array of mode
  names is passed, it sets the exact compatibility modes for that parse alone. A source that does not parse throws its
  SyntaxError; an unknown mode name throws RangeError. }
function Host_ASTParse(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Json: string; Opts: TGocciaSourcePipelineOptions; CompatArr: PObj; Elem: TValue; Mode: UnicodeString;
  CompatFlag: TGocciaCompatibility; I, Count: Integer;
  function Flag(I: Integer): Boolean;
  begin
    Result := (Argc >= I) and (Args[I] = VTrue);
  end;
begin
  if (Argc >= 7) and (Args[7] <> VUndefined) then
  begin
    { defensive guard: host.js validates compat and copies it into a dense array of strings }
    if not IsObject(Args[7]) or (ObjOf(Args[7])^.OKind <> okArray) then
      Exit(ThrowTypeError('parse compat option must be an array of mode names'));
    Opts := TGocciaSourcePipeline.DefaultOptions;
    CompatArr := ObjOf(Args[7]);
    Count := ArrayLen(CompatArr);
    for I := 0 to Count - 1 do
    begin
      Elem := CompatArr^.Elements^.Data[I];
      if not IsString(Elem) then
        Exit(ThrowTypeError('parse compat mode names must be strings'));
      Mode := StrToUnicode(StrOf(Elem));
      if not TryParseCompatibilityModeName(Mode, CompatFlag) then
        Exit(ThrowError('RangeError', 'Unknown compat mode: "' + Mode + '"'));
      Include(Opts.Compatibility, CompatFlag);
    end;
  end
  else
    Opts := ActivePipelineOptions(False);
  try
    Json := ASTReportJSON(ArgStr(Args, Argc, 1), Opts, Flag(2), Flag(3), Flag(4), Flag(5),
      ArgStr(Args, Argc, 6), MAX_STRING_LENGTH);
  except
    on E: EGocciaASTSyntaxError do Exit(ThrowError('SyntaxError', UTF8DecodeKeepingNoncharacters(E.Message)));
    { a report longer than a string can be, stopped before its buffer outgrows it }
    on EGocciaASTReportTooLong do Exit(ThrowError('RangeError', 'Invalid string length'));
    { the run's limits stopped the parse (Goccia.NativeLimits CheckCompileLimits): the stop recorded the abort, and
      its error, thrown here, is the run's uncatchable one }
    on ECompileStopped do Exit(ThrowError(AbortErrorName, AbortErrorMessage));
  end;
  Result := StrFromUnicodeChecked(Json, Res);
end;

{ dataParse(kind, text): a parse as Goccia.DataTree's JSON (DataTreeToJSON), which datatree.js rebuilds: kind 0 YAML
  (YAML.parse), 1 the YAML documents (YAML.parseDocuments), 2 TOML. Text that does not parse throws a SyntaxError,
  nesting past the parsers' depth limit a RangeError, as the CLIs' modules do. }
function Host_DataParse(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Tree: TGocciaDataTree; YAML: TGocciaYAMLParser; TOML: TGocciaTOMLParser; Text, Json: UnicodeString;
begin
  Text := '';
  if (Argc >= 2) and IsString(Args[2]) and not StrToUnicodeChecked(StrOf(Args[2]), Text) then Exit(False);
  Tree := nil;
  try
    try
      case Round(PrimitiveToNumber(Args[1])) of
        0, 1:
          begin
            YAML := TGocciaYAMLParser.Create;
            try
              if Round(PrimitiveToNumber(Args[1])) = 0 then Tree := YAML.Parse(Text) else Tree := YAML.ParseDocuments(Text);
            finally
              YAML.Free;
            end;
          end;
      else
        TOML := TGocciaTOMLParser.Create;
        try
          Tree := TOML.Parse(Text);
        finally
          TOML.Free;
        end;
      end;
      Json := DataTreeToJSON(Tree.Root);
    finally
      Tree.Free;
    end;
  except
    on E: EGocciaYAMLParseError do Exit(ThrowError('SyntaxError', UTF8DecodeKeepingNoncharacters(E.Message)));
    on E: EGocciaTOMLParseError do Exit(ThrowError('SyntaxError', UTF8DecodeKeepingNoncharacters(E.Message)));
    on E: EGocciaDataDepthError do Exit(ThrowError('RangeError', UTF8DecodeKeepingNoncharacters(E.Message)));
    on E: ENativeDepthLimit do Exit(ThrowError('RangeError', UTF8DecodeKeepingNoncharacters(E.Message)));
    on E: EGocciaDataTypeError do Exit(ThrowError('TypeError', UTF8DecodeKeepingNoncharacters(E.Message)));
    { a spent limit, polled through CheckDataWork: its abort is pending }
    on ENativeWorkStopped do Exit(False);
    { any other parser failure is still the text's: never let a Pascal exception into the VM }
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      Exit(ThrowError('SyntaxError', UTF8DecodeKeepingNoncharacters(E.Message)));
    end;
  end;
  Result := StrFromUnicodeChecked(Json, Res);
end;

{ RFC 8089: a host path as a file: URL (absolute, percent-encoded), as GocciaScript's import.meta.url has it }
function FileURLOf(const Path: string): string;
var Abs: string;
begin
  Abs := ExpandHostFileName(Path);
  {$IFDEF MSWINDOWS}
  Abs := StringReplace(Abs, '\', '/', [rfReplaceAll]);
  { \\?\Volume<GUID>\x, where `?` can be no host: file:////%3F/Volume<GUID>/x }
  if Copy(Abs, 1, 4) = '//?/' then Exit(FILE_URL_SCHEME + '//' + PercentEncodePath(Abs));
  if (Length(Abs) >= 2) and (Abs[1] = '/') and (Abs[2] = '/') then Exit(FILE_URL_SCHEME + PercentEncodePath(Abs));
  {$ENDIF}
  { a path that starts with a drive: file:///C:/x }
  if (Abs <> '') and (Abs[1] <> '/') then Abs := '/' + Abs;
  Result := FILE_URL_SCHEME + '//' + PercentEncodePath(Abs);
end;

const
  { added to twice the count when SandboxPathOf's list of names grows }
  SANDBOX_PATH_PARTS_CAPACITY_STEP = 8;

{ a sandbox path, Path against the directory Base, as the sandbox's file system canonicalizes it
  (TSandboxVirtualFileSystem.Normalize, without its root-clamp audit, since resolving a name reads nothing): '/'-rooted,
  either slash a separator, '.' dropped and '..' stopping at the root; a trailing slash stays. A host path would get a
  Windows drive from ExpandFileName. Each name stays the UTF-16 text it was given, as the file system keeps it: a
  TStringList would take it through the system code page, which turns a lone surrogate into U+FFFD, so a module's
  address would name a file the sandbox does not hold. A '..' after a name with an embedded NUL or an unpaired surrogate
  is kept, as ExpandHostFileName keeps it for a host path: such a name names no file, and folding it away would answer
  with the path of one that may exist (ADR 0372). }
function SandboxPathOf(const Path, Base: string): string;
var Combined, Segment: string; Parts: array of string; Count, I, Start: Integer; AfterMalformed: Boolean;
begin
  Combined := NormalizeSandboxPathSeparators(Path);
  if (Combined = '') or (Combined[1] <> '/') then
    Combined := NormalizeSandboxPathSeparators(Base) + '/' + Combined;
  Parts := nil;
  Count := 0;
  Start := 1;
  AfterMalformed := False;
  for I := 1 to Length(Combined) + 1 do
    if (I > Length(Combined)) or (Combined[I] = '/') then
    begin
      Segment := Copy(Combined, Start, I - Start);
      Start := I + 1;
      if (Segment = '..') and not AfterMalformed then
      begin
        if Count > 0 then Dec(Count);
      end
      else if (Segment <> '') and (Segment <> '.') then
      begin
        if Count = Length(Parts) then SetLength(Parts, Count * 2 + SANDBOX_PATH_PARTS_CAPACITY_STEP);
        Parts[Count] := Segment;
        Inc(Count);
        if HostPathIsMalformed(Segment) then AfterMalformed := True;
      end;
    end;
  Result := '';
  for I := 0 to Count - 1 do Result := Result + '/' + Parts[I];
  { a directory named with a trailing slash keeps it, as a URL does }
  if (Result = '') or (Combined[Length(Combined)] = '/') then Result := Result + '/';
end;

{ the file: URL of a module's path: a sandbox's own path, or a host path (FileURLOf) }
function ModuleFileURL(const Path: string): string;
begin
  if SandboxActive then Result := FILE_URL_SCHEME + '//' + PercentEncodePath(SandboxPathOf(Path, '/'))
  else Result := FileURLOf(Path);
end;

{ the directory of a module's path, for a relative specifier: a sandbox's own path, or a host path }
function ModuleDirOf(const Path: string): string;
var Cut: Integer;
begin
  { cut from the path, not folded away by a '..': only the module's own name goes, whatever it holds, and the names
    above it stay as import.meta.url has them }
  if SandboxActive then
  begin
    Result := SandboxPathOf(Path, '/');
    Cut := Length(Result);
    if (Cut > 1) and (Result[Cut] = '/') then Dec(Cut);
    while Result[Cut] <> '/' do Dec(Cut);
    SetLength(Result, Cut);
  end
  else Result := IncludeTrailingPathDelimiter(ExtractFilePath(ExpandHostFileName(Path)));
end;

threadvar
  InspectDepth: Integer;   { 0: DEFAULT_INSPECT_DEPTH }

procedure SetInspectDepth(ADepth: Integer);
begin
  if ADepth <= 0 then InspectDepth := 0
  else if ADepth > MAX_INSPECT_DEPTH then InspectDepth := MAX_INSPECT_DEPTH
  else InspectDepth := ADepth;
end;

{ inspectDepth(): how many levels deep console output renders objects (console.js) }
function Host_InspectDepth(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if InspectDepth = 0 then Res := MkNumber(DEFAULT_INSPECT_DEPTH) else Res := MkNumber(InspectDepth);
  Result := True;
end;

{ ownNamedKeys(obj): own enumerable non-symbol string keys stored in an object's shape that are not array indices
  (console.js uses it for arrays and typed arrays, so large buffers do not materialize every index as an atom; an index
  a frozen, sealed or redefined array keeps in its shape is printed as an element) }
function Host_OwnNamedKeys(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O, A: PObj; S: PShape; Key: PStr; I: Integer; Idx: Int64;
begin
  Result := True;
  if (Argc < 1) or not IsObject(Args[1]) then
  begin
    Res := MkPtr(NewArray(0, 0));
    Exit;
  end;
  PushRoot(Args[1]);
  A := NewArray(0, 4);
  PushRoot(MkPtr(A));
  O := ObjOf(RootAt(TempTop - 2));
  S := O^.Shape;
  for I := 0 to S^.Count - 1 do
  begin
    Key := S^.Keys[I];
    if Key^.Hdr.Extra <> 0 then Continue;
    if (S^.PFlags[I] and pfEnumerable) = 0 then Continue;
    if IndexFromString(Key, Idx) then Continue;
    if not PollInterrupt then begin PopRoots(2); Exit(False); end;
    if not ArrayPushChecked(ObjOf(RootAt(TempTop - 1)), MkPtr(Key)) then begin PopRoots(2); Exit(False); end;
    S := ObjOf(RootAt(TempTop - 2))^.Shape;
  end;
  Res := RootAt(TempTop - 1);
  PopRoots(2);
end;

const
  { ownKeyKinds' answers, which console.js names alike }
  OWN_NAMED_KEYS = 1; OWN_SYMBOL_KEYS = 2; OWN_KEYS_OF_PROXY = 4; OWN_ACCESSORS = 8; OWN_INDEX_KEYS = 16;
  OWN_QUOTED_KEYS = 32; OWN_KEYED = 64;
  OWN_STRING_KEYS = OWN_NAMED_KEYS or OWN_SYMBOL_KEYS or OWN_INDEX_KEYS or OWN_QUOTED_KEYS;
  { the internal slot ownKeyKinds reports in its bits from 7 up (SLOT_SHIFT), which console.js names alike: a Date, a
    RegExp, a Number, String, Boolean, BigInt or Symbol wrapper, a module namespace, an arguments object, a Map or a
    Set, a typed array, an ArrayBuffer, a SharedArrayBuffer or a DataView, a Promise, the iterator a Map's or a Set's
    keys, values or entries give, and SLOT_PRIVATE for an object of any other kind with a private element or a
    built-in's slot (kfBuiltinSlot), such as a WeakMap or a WeakSet the builtins prelude defines }
  SLOT_SHIFT = 7;
  SLOT_DATE = 1; SLOT_REGEXP = 2; SLOT_NUMBER = 3; SLOT_STRING = 4; SLOT_BOOLEAN = 5; SLOT_BIGINT = 6;
  SLOT_SYMBOL = 7; SLOT_MODULE_NAMESPACE = 8; SLOT_ARGUMENTS = 9; SLOT_MAP_OR_SET = 10; SLOT_BINARY = 11;
  SLOT_PROMISE = 12; SLOT_MAP_ITERATOR = 13; SLOT_SET_ITERATOR = 14; SLOT_PRIVATE = 15;
  okDate = 18;   { Goccia.Date's }
  okPromise = 20;   { Goccia.Promise's }

{ ownKeyKinds(obj): which own keys an object has beyond its elements, read from its shape without listing them:
  OWN_NAMED_KEYS when an enumerable string key that is not an array index is there (what ownNamedKeys lists),
  OWN_SYMBOL_KEYS when it may have a symbol key (one in its shape, or any for a module namespace, whose keys are not
  in its shape), OWN_INDEX_KEYS when its shape holds an enumerable array index (an index a String object holds past
  its characters, or one a frozen array keeps there), OWN_QUOTED_KEYS unless it is a plain object without elements
  whose enumerable string keys are all identifiers of ASCII letters, digits and underscores other than __proto__ (the
  keys util.inspect prints without quotes), OWN_ACCESSORS when one of its own properties may be an accessor, and for
  a proxy OWN_KEYS_OF_PROXY
  with OWN_SYMBOL_KEYS, since only its traps know its keys. Its bits from SLOT_SHIFT up name the internal slot the
  object has, which a script cannot add or fake (its prototype does not count): 0 for none of those named above.
  console.js asks it first, so printing an object or a list without such keys allocates nothing for them, and an
  object without an accessor is read without a descriptor for each property. With a second argument true it stops
  before the keys: the proxy and slot bits, OWN_ACCESSORS and the kind's OWN_QUOTED_KEYS only (not SLOT_PRIVATE,
  which takes a look at each key of the shape). With a second argument 2 it gives those, SLOT_PRIVATE included, and
  OWN_KEYED when the object has an own enumerable key util.inspect lists, an array's or a typed array's indices and a
  String object's characters aside (an arguments object's elements count), looking for keys no further than the
  first: console.js asks it for an object past the depth, which prints whole when it has none }
function Host_OwnKeyKinds(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; S: PShape; Key: PStr; I, Kinds: Integer; Idx: Int64; E: PValueArray; Indexed: Boolean;

  { whether Key is an identifier util.inspect prints without quotes }
  function Unquoted(Key: PStr): Boolean;
  const PROTO_KEY: UnicodeString = '__proto__';
  var P: PWideChar; J: Integer; C: WideChar;
  begin
    if Key^.Len = 0 then Exit(False);
    P := StrChars(Key);
    for J := 0 to Key^.Len - 1 do
    begin
      C := P[J];
      if not (((C >= 'a') and (C <= 'z')) or ((C >= 'A') and (C <= 'Z')) or (C = '_') or
        ((J > 0) and (C >= '0') and (C <= '9'))) then Exit(False);
    end;
    if Key^.Len <> Length(PROTO_KEY) then Exit(True);
    for J := 0 to Key^.Len - 1 do
      if P[J] <> PROTO_KEY[J + 1] then Exit(True);
    Result := False;
  end;

begin
  Result := True;
  Kinds := 0;
  if (Argc >= 1) and IsObject(Args[1]) then
  begin
    O := ObjOf(Args[1]);
    case O^.OKind of
      okProxy: Kinds := OWN_KEYS_OF_PROXY or OWN_SYMBOL_KEYS;
      okModuleNS: Kinds := OWN_SYMBOL_KEYS or (SLOT_MODULE_NAMESPACE shl SLOT_SHIFT);
      okDate: Kinds := SLOT_DATE shl SLOT_SHIFT;
      okRegExp: Kinds := SLOT_REGEXP shl SLOT_SHIFT;
      okNumber: Kinds := SLOT_NUMBER shl SLOT_SHIFT;
      okStringObj: Kinds := SLOT_STRING shl SLOT_SHIFT;
      okBoolean: Kinds := SLOT_BOOLEAN shl SLOT_SHIFT;
      okSymbolObj: Kinds := SLOT_SYMBOL shl SLOT_SHIFT;
      okArguments, okArgumentsOrd: Kinds := SLOT_ARGUMENTS shl SLOT_SHIFT;
      okMap, okSet: Kinds := SLOT_MAP_OR_SET shl SLOT_SHIFT;
      okTypedArray, okArrayBuffer, okDataView: Kinds := SLOT_BINARY shl SLOT_SHIFT;
      okPromise: Kinds := SLOT_PROMISE shl SLOT_SHIFT;
      okIterator:
        case KindFlags(O) of
          5, 6, 7: Kinds := SLOT_MAP_ITERATOR shl SLOT_SHIFT;
          ikSetValues, ikSetEntries: Kinds := SLOT_SET_ITERATOR shl SLOT_SHIFT;
        end;
      okPlain: if IsBigInt(O^.Aux1) then Kinds := SLOT_BIGINT shl SLOT_SHIFT;   { ToObjectV's BigInt wrapper }
    end;
    if (O^.OKind <> okPlain) or ((O^.Elements <> nil) and (O^.Elements^.Len > 0)) then
      Kinds := Kinds or OWN_QUOTED_KEYS;
    S := O^.Shape;
    if S^.HasAccessors and (O^.OKind <> okProxy) then Kinds := Kinds or OWN_ACCESSORS;
    { ownKeyKinds(obj, true): what the object is, without its keys, at a cost that does not grow with them }
    if (Argc >= 2) and (Args[2] = VTrue) then
    begin
      Res := MkNumber(Kinds);
      Exit;
    end;
    { (looking for a private element or a built-in's slot takes a look at each key) }
    if ((Kinds shr SLOT_SHIFT) = 0) and HasBuiltinSlot(O) then Kinds := Kinds or (SLOT_PRIVATE shl SLOT_SHIFT);
    if (Argc >= 2) and IsNumber(Args[2]) and (NumOf(Args[2]) = 2) then
    begin
      if O^.OKind <> okProxy then
      begin
        { (an array's, a typed array's and a String object's elements print as elements, not keys) }
        Indexed := O^.OKind in [okArray, okTypedArray, okStringObj];
        E := O^.Elements;
        if (E <> nil) and not Indexed and (O^.OKind <> okModuleNS) then
          for I := 0 to E^.Len - 1 do
          begin
            if ((I and $FFFF) = $FFFF) and not PollInterrupt then Exit(False);
            if E^.Data[I] <> VHole then
            begin
              Kinds := Kinds or OWN_KEYED;
              Break;
            end;
          end;
        if (Kinds and OWN_KEYED) = 0 then
          for I := 0 to S^.Count - 1 do
          begin
            if ((I and $FFF) = $FFF) and not PollInterrupt then Exit(False);
            Key := S^.Keys[I];
            if ((S^.PFlags[I] and pfEnumerable) = 0) or ((Key^.Hdr.Extra and not kfSymbol) <> 0) then Continue;
            { (a String object's shape holds only the indices past its characters, which are keys) }
            if (O^.OKind in [okArray, okTypedArray]) and ((Key^.Hdr.Extra and kfSymbol) = 0) and
              IndexFromString(Key, Idx) then Continue;
            Kinds := Kinds or OWN_KEYED;
            Break;
          end;
      end;
      Res := MkNumber(Kinds);
      Exit;
    end;
    for I := 0 to S^.Count - 1 do
    begin
      if ((I and $FFF) = $FFF) and not PollInterrupt then Exit(False);
      Key := S^.Keys[I];
      if (Key^.Hdr.Extra and kfSymbol) <> 0 then Kinds := Kinds or OWN_SYMBOL_KEYS
      else if (Key^.Hdr.Extra = 0) and ((S^.PFlags[I] and pfEnumerable) <> 0) then
      begin
        { (an identifier is never an index) }
        if Unquoted(Key) then Kinds := Kinds or OWN_NAMED_KEYS
        else if IndexFromString(Key, Idx) then Kinds := Kinds or OWN_INDEX_KEYS or OWN_QUOTED_KEYS
        else Kinds := Kinds or OWN_NAMED_KEYS or OWN_QUOTED_KEYS;
      end;
      if (Kinds and OWN_STRING_KEYS) = OWN_STRING_KEYS then Break;
    end;
  end;
  Res := MkNumber(Kinds);
end;

{ inspectTarget(v): what console.js prints for v without running a trap: v itself when it is not a proxy, the
  innermost target of a proxy (through any proxies it wraps), and null when one of them is revoked }
function Host_InspectTarget(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var V: TValue;
begin
  Result := True;
  if Argc < 1 then V := VUndefined else V := Args[1];
  while IsObject(V) and (ObjOf(V)^.OKind = okProxy) do
  begin
    if not PollInterrupt then Exit(False);
    if not IsObject(ObjOf(V)^.Aux2) then
    begin
      Res := VNull;
      Exit;
    end;
    V := ObjOf(V)^.Aux1;
  end;
  Res := V;
end;

{ proxyDetails(v): a proxy's own target and handler as a new array, as console.js prints a proxy for %o (util.inspect's
  showProxy), read without running a trap: the target is not looked through when it is a proxy itself; null for a
  revoked proxy and undefined for any other value }
function Host_ProxyDetails(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O, A: PObj;
begin
  Result := True;
  Res := VUndefined;
  if (Argc < 1) or not IsObject(Args[1]) or (ObjOf(Args[1])^.OKind <> okProxy) then Exit;
  if not IsObject(ObjOf(Args[1])^.Aux2) then
  begin
    Res := VNull;
    Exit;
  end;
  PushRoot(Args[1]);
  A := NewArray(2, 2);
  O := ObjOf(RootAt(TempTop - 1));
  A^.Elements^.Data[0] := O^.Aux1;
  A^.Elements^.Data[1] := O^.Aux2;
  PopRoots(1);
  Res := MkPtr(A);
end;

{ iteratorEntries(it, limit): what a Map's or a Set's keys, values or entries iterator has left to give, read without
  stepping it, as util.inspect previews it: a new array [pairs, count, item ...], pairs true for an entries iterator,
  whose items then come two by two (key and value; a Set's value twice), count the entries left and the items those of
  the first limit of them; undefined for any other value }
function Host_IteratorEntries(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O, A: PObj; E: PValueArray; I, J, Count, Shown, Limit, Per, At: Integer; K: Byte; Src: TValue; Pairs: Boolean;

  { E and I: the list the iterator steps through next and its data index there, as Goccia.VM's MapIterAdvance finds
    them, without moving the iterator }
  procedure Locate;
  begin
    Src := O^.Aux1;
    I := Integer(PtrUInt(O^.Native));
    E := PValueArray(PtrOf(O^.Aux2));
    if O^.Pad <> ObjOf(Src)^.Pad then
    begin
      I := 0;
      E := PValueArray(PtrOf(ObjOf(Src)^.Aux1));
    end
    else if (E^.Hdr.Extra and MEL_FORWARD) <> 0 then
      MapListFollow(E, I);
  end;

begin
  Result := True;
  Res := VUndefined;
  if (Argc < 1) or not IsObject(Args[1]) or (ObjOf(Args[1])^.OKind <> okIterator) then Exit;
  O := ObjOf(Args[1]);
  K := KindFlags(O);
  if not (K in [5, 6, 7, ikSetValues, ikSetEntries]) then Exit;
  Pairs := K in [7, ikSetEntries];
  if Pairs then Per := 2 else Per := 1;
  Limit := MaxInt;
  if (Argc >= 2) and IsNumber(Args[2]) and (NumOf(Args[2]) >= 0) and (NumOf(Args[2]) < MaxInt) then
    Limit := Trunc(NumOf(Args[2]));
  Count := 0;
  if O^.Aux1 <> VUndefined then
  begin
    Locate;
    J := I;
    while J < Integer(E^.Len) do
    begin
      if ((J and $1FFFE) = $1FFFE) and not PollInterrupt then Exit(False);
      if E^.Data[J] <> VHole then Inc(Count);
      Inc(J, 2);
    end;
  end;
  if Count < Limit then Shown := Count else Shown := Limit;
  PushRoot(Args[1]);
  A := NewArray(2 + Shown * Per, 2 + Shown * Per);
  A^.Elements^.Data[0] := MkBool(Pairs);
  A^.Elements^.Data[1] := MkInt(Count);
  if Shown > 0 then
  begin
    { (the allocation may have moved the iterator and its lists) }
    O := ObjOf(RootAt(TempTop - 1));
    Locate;
    At := 2;
    J := I;
    while (At < 2 + Shown * Per) and (J < Integer(E^.Len)) do
    begin
      if E^.Data[J] <> VHole then
      begin
        case K of
          5, ikSetValues: A^.Elements^.Data[At] := E^.Data[J];
          6: A^.Elements^.Data[At] := E^.Data[J + 1];
          7:
            begin
              A^.Elements^.Data[At] := E^.Data[J];
              A^.Elements^.Data[At + 1] := E^.Data[J + 1];
            end;
          ikSetEntries:
            begin
              A^.Elements^.Data[At] := E^.Data[J];
              A^.Elements^.Data[At + 1] := E^.Data[J];
            end;
        end;
        Inc(At, Per);
      end;
      Inc(J, 2);
    end;
  end;
  PopRoots(1);
  Res := MkPtr(A);
end;

{ denseLength(array): how many of an array's first elements are held in its dense storage, from index 0 up to the
  first hole, so console.js reads each of them as a value (none is an accessor) and lists the array's keys only when
  it has a hole; 0 for any other object }
function Host_DenseLength(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj; E: PValueArray; I: Integer;
begin
  Result := True;
  I := 0;
  if (Argc >= 1) and IsObject(Args[1]) and (ObjOf(Args[1])^.OKind = okArray) then
  begin
    O := ObjOf(Args[1]);
    E := O^.Elements;
    if E <> nil then
      while (I < E^.Len) and (E^.Data[I] <> VHole) do
      begin
        if ((I and $FFFF) = $FFFF) and not PollInterrupt then Exit(False);
        Inc(I);
      end;
  end;
  Res := MkNumber(I);
end;

{ fileURL(key): a module's import.meta.url: the file: URL of its path, or a virtual module's address as it is, a bare name
  too }
function Host_FileURL(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Key: UnicodeString;
begin
  Key := ArgStr(Args, Argc, 1);
  case LookupVirtualKey(Key) of
    1: Result := StrFromUnicodeChecked(Key, Res);
    0: Result := StrFromUnicodeChecked(ModuleFileURL(Key), Res);
  else
    Result := False;
  end;
end;

{ metaResolve(modulePath, argc, specifier, module): import.meta.resolve(specifier) of the module (its record's id) at
  modulePath, a host module's address or a file: URL. A specifier that an alias or import map maps, or a bare one, gives
  the address of the module a literal import of it there loads, symbolic links not followed; when that finds no file, or
  the read policy refuses it before a look at the file, the path it is mapped to, and for an unmapped one the path of
  that name beside the module. Any other relative or absolute specifier is its path as written, whether or not a file is
  there }
function Host_MetaResolve(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Spec, Path, RefPath: string; S: TValue; Ref, Registered: UnicodeString; Resolver: TModuleResolver;
  Rules: TLoadRules; Mapped, External, Absolute, Relative: Boolean;
begin
  if (Argc < 2) or (PrimitiveToNumber(Args[2]) < 1) then
    Exit(ThrowTypeError('import.meta.resolve requires a specifier argument'));
  if (Argc < 3) or not ToStringV(Args[3], S) then Exit(False);
  Spec := StrToUnicode(StrOf(S));
  Ref := ArgStr(Args, Argc, 1);
  { as an import of this module resolves }
  if (Argc >= 4) and IsInt(Args[4]) then Rules := LoadRulesOf(IntOf(Args[4])) else Rules := lrEngine;
  Resolver := ResolverUnder(Rules);
  Relative := IsRelativeSpecifier(Spec);
  Absolute := (Spec <> '') and ((Spec[1] = '/') or (Spec[1] = '\') or ((Length(Spec) >= 2) and (Spec[2] = ':')));
  Result := True;
  { a host module (a virtual one too) by its key; a relative specifier in a virtual module against its address. A
    refusal of the lookup's copy of the specifier is the script's error, as an import's is (HostResolveSpec) }
  case LookupHostModuleKey(UnicodeString(Spec), Registered) of
    1:
    begin
      { one named by a file path has that path's file: URL, as its import.meta.url }
      if IsAbsoluteFilePath(Registered) then Registered := ModuleFileURL(Registered);
      Exit(StrFromUnicodeChecked(Registered, Res));
    end;
    -1: Exit(False);
  end;
  if IsVirtualKey(Ref) and Relative then
    Exit(StrFromUnicodeChecked(ResolveRelativeVirtualAddress(UnicodeString(Spec), Ref), Res));
  if IsVirtualKey(Ref) or (Ref = '') or (Ref[1] = '<') then RefPath := ''
  { a sandbox's paths are its own, as HostResolveSpec has them }
  else if SandboxActive then RefPath := Ref
  else RefPath := ExpandHostFileName(Ref);
  Mapped := False;
  External := False;
  try
    { an alias or import-map entry that maps the specifier. A registered relative address goes first, as
      HostResolveSpec has it: importing the specifier loads that module, so its address is the answer below }
    if not (Relative and (RefPath <> '') and not SandboxActive and
       FindHostModuleKey(UnicodeString(ExpandHostFileName(IncludeTrailingPathDelimiter(ExtractFileDir(RefPath)) + Spec)),
       Registered)) then
      Mapped := Resolver.TryAliasTarget(Spec, RefPath, Path, External);
    { one that names a provider package answers with the provider address: resolving it would grant, download and audit
      a package the script only asked the name of (docs/provider-imports.md) }
    if External then Exit(StrFromUnicodeChecked(UnicodeString(Path), Res));
  except
    on E: Exception do
      if IsEngineFault(E) then raise;
  end;
  { the file an import of a mapped or a bare specifier finds there, by the read policy's judgment of a literal import }
  if Mapped or not (Relative or Absolute or (Spec = '')) then
  begin
    try
      Registered := UnicodeString(ResolveUnderPolicy(Resolver, Spec, RefPath, LoadIsJudged(Rules), True, Rules));
      { a bytecode file's module has the address of the source it was compiled from }
      if SameText(ExtractFileExt(Registered), '.gbc') and not IsVirtualModuleURI(Registered) then
        Registered := BytecodeFileModulePath(Registered);
      if IsVirtualModuleURI(Registered) then Exit(StrFromUnicodeChecked(Registered, Res));
      Exit(StrFromUnicodeChecked(ModuleFileURL(Registered), Res));
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        { a name an import would ask the host for: its module's address, whether or not the host has it }
        if (E is EModuleNameUnknown) and FallbackMaySupply(UnicodeString(Spec)) then
          Exit(StrFromUnicodeChecked(UnicodeString(Spec), Res));
      end;
    end;
  end;
  if Mapped then
  begin
    if not SandboxActive then Path := ExpandHostFileName(Path);
  end
  else if SandboxActive then
  begin
    { a virtual module's address is in no directory of the sandbox: its root }
    if IsVirtualKey(Ref) then Path := SandboxPathOf(Spec, '/') else Path := SandboxPathOf(Spec, ModuleDirOf(Ref));
  end
  else if Absolute or IsVirtualKey(Ref) then
    Path := ExpandHostFileName(Spec)
  else
    Path := ExpandHostFileName(ModuleDirOf(Ref) + Spec);
  Result := StrFromUnicodeChecked(ModuleFileURL(Path), Res);
end;

{ Goccia.Modules's import.meta hook: shared.initImportMeta(meta, path, module) (modules.js) }
function HostInitImportMeta(Meta: TValue; const Path: UnicodeString; ModuleId: Integer): Boolean;
var A: array[0..2] of TValue; F, R: TValue;
begin
  Result := True;
  if not IsObject(SharedV) then Exit;
  PushRoot(Meta);
  A[1] := StrFromUnicode(Path);
  PushRoot(A[1]);
  if not GetV(SharedV, AtomOf('initImportMeta'), F) or not IsCallable(F) then begin PopRoots(2); Exit; end;
  A[0] := RootAt(TempTop - 2);
  A[1] := RootAt(TempTop - 1);
  A[2] := MkInt(ModuleId);
  Result := CallValue(F, SharedV, @A[0], 3, R);
  PopRoots(2);
end;

{ the specifier the module at Key was first imported by (Key itself when none was recorded), as a load error's message
  shows it (ShownSpecifier) }
function HostModuleSpecifier(const Key: UnicodeString): UnicodeString;
var First: UnicodeString;
begin
  CountModuleRecordLookup(1);
  if (ImportSpecifiers <> nil) and ImportSpecifiers.TryGetValue(Key, First) then Result := ShownSpecifier(First)
  else Result := ShownSpecifier(Key);
end;

{ specifierOf(key): HostModuleSpecifier }
function Host_SpecifierOf(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := StrFromUnicodeChecked(HostModuleSpecifier(ArgStr(Args, Argc, 1)), Res);
end;

{ Goccia.Modules's JSON module exports hook: shared.jsonExports(value) (modules.js) }
function HostJSONExports(V: TValue; var Exp: TValue): Boolean;
var F: TValue; A: array[0..0] of TValue;
begin
  Exp := VUndefined;
  Result := True;
  if not IsObject(SharedV) then Exit;
  PushRoot(V);
  if not GetV(SharedV, AtomOf('jsonExports'), F) or not IsCallable(F) then begin PopRoots(1); Exit; end;
  A[0] := RootAt(TempTop - 1);
  Result := CallValue(F, SharedV, @A[0], 1, Exp);
  PopRoots(1);
end;

threadvar
  { InstallTestingAPI installs goccia:test module-only (GocciaRunner's import of it): no testing globals, and the
    job errors keep failing the run outside runTests }
  TestModuleOnly: Boolean;
  { the engine whose goccia:test is installed (FirstInEngine's generation) }
  TestModuleGen: Integer;

{ n.testingModule(): goccia:test outside the test runner, the testing API installed on its first import, module-only;
  its exports }
function Host_TestingModule(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Err: UnicodeString;
begin
  if not SameEngine(TestModuleGen) then
  begin
    TestModuleOnly := True;
    try
      Result := InstallTestingAPI(Err);
    finally
      TestModuleOnly := False;
    end;
    if not Result then Exit(ThrowError('Error', 'goccia:test could not be installed: ' + Err));
    FirstInEngine(TestModuleGen);
  end;
  Result := GetV(TestApiV, AtomOf('api'), Res);
end;

{ ---- installing the preludes ---- }

{ calls the prelude's function value (Source's completion) with the Argc temp roots from Base; Res its result. Kind
  says what the prelude is (Goccia.Instructions' TPreludeKind): pkBuiltins for one that defines built-in objects of
  the web platform or the host, pkLibrary for a library module's source (node:async_hooks, goccia:test and the like,
  whose classes are ordinary classes). }
function CallPrelude(const Name, Source: UnicodeString; Kind: TPreludeKind; Base, Argc: Integer; var Res: TValue;
  var Err: UnicodeString): Boolean;
var T: PFuncTemplate; Clo, Fn, S: TValue; A: array[0..15] of TValue; I: Integer;
begin
  Result := False;
  if not CompilePrelude(Name, Source, Kind, T, Err) then Exit;
  if MakeScriptClosure(T, Clo) and CallValue(Clo, VUndefined, nil, 0, Fn) then
  begin
    PushRoot(Fn);
    for I := 0 to Argc - 1 do A[I] := RootAt(Base + I);
    Result := CallValue(RootAt(TempTop - 1), VUndefined, @A[0], Argc, Res);
    PopRoots(1);
  end;
  if not Result then
  begin
    if ToStringV(Pending, S) and IsString(S) then Err := StrToUnicode(StrOf(S)) else Err := Name + ' failed';
    Pending := VUndefined;
  end;
end;

{ the natives object the host preludes share }
function HostNatives: TValue;
begin
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 16)));
  DefineNative(RootAt(TempTop - 1), 'gc', Host_GC, 0);
  DefineNative(RootAt(TempTop - 1), 'gcBytes', Host_GCBytes, 0);
  DefineNative(RootAt(TempTop - 1), 'gcMaxBytes', Host_GCMaxBytes, 0);
  DefineNative(RootAt(TempTop - 1), 'gcSuggestedMaxBytes', Host_GCSuggestedMaxBytes, 0);
  DefineNative(RootAt(TempTop - 1), 'urlParse', Host_URLParse, 2);
  DefineNative(RootAt(TempTop - 1), 'urlOrigin', Host_URLOrigin, 4);
  DefineNative(RootAt(TempTop - 1), 'urlSet', Host_URLSet, 3);
  DefineNative(RootAt(TempTop - 1), 'urlEncodeUserinfo', Host_URLEncodeUserinfo, 1);
  DefineNative(RootAt(TempTop - 1), 'formParse', Host_FormParse, 1);
  DefineNative(RootAt(TempTop - 1), 'formSerialize', Host_FormSerialize, 2);
  DefineNative(RootAt(TempTop - 1), 'plainCloneable', Host_PlainCloneable, 1);
  DefineNative(RootAt(TempTop - 1), 'cloneRefusalTag', Host_CloneRefusalTag, 1);
  DefineNative(RootAt(TempTop - 1), 'viewInfo', Host_ViewInfo, 1);
  DefineNative(RootAt(TempTop - 1), 'utf8Length', Host_Utf8Length, 1);
  DefineNative(RootAt(TempTop - 1), 'utf8Write', Host_Utf8Write, 3);
  DefineNative(RootAt(TempTop - 1), 'utf8Decode', Host_Utf8Decode, 4);
  DefineNative(RootAt(TempTop - 1), 'utf16Decode', Host_Utf16Decode, 5);
  DefineNative(RootAt(TempTop - 1), 'encodingFor', Host_EncodingFor, 1);
  DefineNative(RootAt(TempTop - 1), 'encodingName', Host_EncodingName, 1);
  DefineNative(RootAt(TempTop - 1), 'singleByteDecode', Host_SingleByteDecode, 3);
  DefineNative(RootAt(TempTop - 1), 'multiByteDecode', Host_MultiByteDecode, 5);
  DefineNative(RootAt(TempTop - 1), 'hrNow', Host_HrNow, 0);
  DefineNative(RootAt(TempTop - 1), 'monotonicNow', Host_MonotonicNow, 0);
  DefineNative(RootAt(TempTop - 1), 'performanceNow', Host_PerformanceNow, 0);
  DefineNative(RootAt(TempTop - 1), 'writeLine', Host_WriteLine, 1);
  DefineNative(RootAt(TempTop - 1), 'semver', Host_Semver, 6);
  DefineNative(RootAt(TempTop - 1), 'setClock', Host_SetClock, 2);
  DefineNative(RootAt(TempTop - 1), 'passTime', Host_PassTime, 1);
  DefineNative(RootAt(TempTop - 1), 'clocksFollowTimers', Host_ClocksFollowTimers, 0);
  DefineNative(RootAt(TempTop - 1), 'realNow', Host_RealNow, 0);
  DefineNative(RootAt(TempTop - 1), 'timeOrigin', Host_TimeOrigin, 0);
  DefineNative(RootAt(TempTop - 1), 'asyncGet', Host_AsyncGet, 0);
  DefineNative(RootAt(TempTop - 1), 'asyncSet', Host_AsyncSet, 1);
  DefineNative(RootAt(TempTop - 1), 'testingModule', Host_TestingModule, 0);
  DefineNative(RootAt(TempTop - 1), 'astParse', Host_ASTParse, 7);
  DefineNative(RootAt(TempTop - 1), 'dataParse', Host_DataParse, 2);
  DefineNative(RootAt(TempTop - 1), 'fileURL', Host_FileURL, 1);
  DefineNative(RootAt(TempTop - 1), 'inspectDepth', Host_InspectDepth, 0);
  DefineNative(RootAt(TempTop - 1), 'ownNamedKeys', Host_OwnNamedKeys, 1);
  DefineNative(RootAt(TempTop - 1), 'ownKeyKinds', Host_OwnKeyKinds, 2);
  DefineNative(RootAt(TempTop - 1), 'inspectTarget', Host_InspectTarget, 1);
  DefineNative(RootAt(TempTop - 1), 'denseLength', Host_DenseLength, 1);
  DefineNative(RootAt(TempTop - 1), 'iteratorEntries', Host_IteratorEntries, 2);
  DefineNative(RootAt(TempTop - 1), 'proxyDetails', Host_ProxyDetails, 1);
  DefineNative(RootAt(TempTop - 1), 'specifierOf', Host_SpecifierOf, 1);
  DefineNative(RootAt(TempTop - 1), 'metaResolve', Host_MetaResolve, 4);
  DefineNative(RootAt(TempTop - 1), 'readText', Host_ReadText, 2);
  DefineNative(RootAt(TempTop - 1), 'fileSize', Host_FileSize, 1);
  DefineNative(RootAt(TempTop - 1), 'isAbsolutePath', Host_IsAbsolutePath, 1);
  DefineNative(RootAt(TempTop - 1), 'expandPath', Host_ExpandPath, 2);
  DefineNative(RootAt(TempTop - 1), 'virtualFileKey', Host_VirtualFileKey, 1);
  DefineNative(RootAt(TempTop - 1), 'moduleLoaded', Host_ModuleLoaded, 1);
  DefineNative(RootAt(TempTop - 1), 'nativeModuleRegistered', Host_NativeModuleRegistered, 1);
  DefineNative(RootAt(TempTop - 1), 'promiseState', Host_PromiseState, 1);
  DefineNative(RootAt(TempTop - 1), 'promiseHandled', Host_PromiseHandled, 1);
  DefineNative(RootAt(TempTop - 1), 'nextRejected', Host_NextRejected, 1);
  DefineNative(RootAt(TempTop - 1), 'rejectionNotified', Host_RejectionNotified, 2);
  DefineNative(RootAt(TempTop - 1), 'protoFrom', Host_ProtoFrom, 2);
  DefineNative(RootAt(TempTop - 1), 'newError', Host_NewError, 3);
  DefineNative(RootAt(TempTop - 1), 'errorHeader', Host_ErrorHeader, 1);
  DefineNative(RootAt(TempTop - 1), 'nameProxy', Host_NameProxy, 2);
  DefineNative(RootAt(TempTop - 1), 'regexpExec', RegExpInternalExec, 2);
  DefineFetchNatives(RootAt(TempTop - 1));
  if SandboxActive then DefineSandboxNatives(RootAt(TempTop - 1));
  { deferred set-up (Goccia.LazySetup): the host preludes' whenDefined, and the group of a prelude built on first use }
  PushRoot(LazyNatives);
  DefineOwn(RootAt(TempTop - 2), AtomOf('lazy'), RootAt(TempTop - 1), pfHidden);
  PopRoots(1);
  Result := RootAt(TempTop - 1);
  PopRoots(1);
end;

{ a new realm of a CLI host: the conformance host's extras left out, as host.js leaves them out of the first realm
  (eval stays off: no flag, config key or engine setting installs it; escape and unescape stay under compat-annex-b) }
procedure CLIRealmInit;
begin
  DeleteIfConfigurable(ObjOf(GlobalObj), AtomOf('print'));
  DeleteIfConfigurable(ObjOf(GlobalObj), AtomOf('eval'));
  if not HostAnnexB then
  begin
    DeleteIfConfigurable(ObjOf(GlobalObj), AtomOf('escape'));
    DeleteIfConfigurable(ObjOf(GlobalObj), AtomOf('unescape'));
  end;
end;

{ the realm's PermissionDenied for its permission checks (Goccia.VM NewPermissionDenied): the constructor host.js left
  in shared, read before any script runs, so a script that replaces the global binding does not change it }
procedure HostPermissionDenied(Shared: TValue);
var C: TValue;
begin
  if GetV(Shared, AtomOf('PermissionDenied'), C) and IsCallable(C) then PermissionDeniedCtor := C
  else PermissionDeniedCtor := VUndefined;
end;

{ LazyFinishInstall for the host's install: in eager mode the builds of the preludes it ran, now (Goccia.LazySetup) }
function FinishHostInstall(Mark: Integer; var Err: UnicodeString): Boolean;
var Msg: TValue;
begin
  Result := LazyFinishInstall(Mark);
  if not Result then
  begin
    if ToStringV(Pending, Msg) and IsString(Msg) then Err := StrToUnicode(StrOf(Msg))
    else Err := 'a host prelude''s deferred build failed';
    { the failure is Err now, as CallPrelude leaves it }
    Pending := VUndefined;
  end;
end;

{ the running realm's natives and shared internals for the host preludes, on the root stack from Base on: G, n, shared,
  and host.js's infoJson, testMode, shadowRealm and configJson }
procedure PushPreludeArgs(ShadowRealm, TestMode, AnnexB: Boolean; const ConfigJson: UnicodeString);
var Base: Integer;
begin
  Base := TempTop;
  PushRoot(GlobalObj);
  PushRoot(HostNatives);
  { the preludes' shared internals, runtimeGlobals the names they install }
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 8)));
  PushRoot(MkPtr(NewArray(0, 16)));
  DefineOwn(RootAt(Base + 2), AtomOf('runtimeGlobals'), RootAt(TempTop - 1), pfHidden);
  PopRoots(1);
  { host.js keeps escape and unescape (compat-annex-b) }
  if AnnexB then DefineOwn(RootAt(Base + 2), AtomOf('annexB'), VTrue, pfDefault);
  PushRoot(StrFromUnicode(InfoJson));
  PushRoot(MkBool(TestMode));
  PushRoot(MkBool(ShadowRealm));
  PushRoot(StrFromUnicode(ConfigJson));
end;

{ the preludes of the web globals, which every realm of the host's has, with the arguments from Base on }
function CallWebPreludes(Base: Integer; var Err: UnicodeString): Boolean;
var R: TValue;
begin
  Result := CallPrelude('<goccia:modules>', ModulesSrc, pkBuiltins, Base, 3, R, Err) and
    CallPrelude('<goccia:console>', ConsoleSrc, pkBuiltins, Base, 3, R, Err) and
    CallPrelude('<goccia:url>', UrlSrc, pkBuiltins, Base, 3, R, Err) and
    CallPrelude('<goccia:web>', WebSrc, pkBuiltins, Base, 3, R, Err) and
    CallPrelude('<goccia:events>', EventsSrc, pkBuiltins, Base, 3, R, Err) and
    CallPrelude('<goccia:fetch>', FetchSrc, pkBuiltins, Base, 3, R, Err);
end;

function InstallHostGlobals(ShadowRealm, TestMode: Boolean; const ConfigJson: UnicodeString;
  var Err: UnicodeString; ExposeTimers: Boolean; Bare: Boolean; AnnexB: Boolean): Boolean;
var Goccia, R: TValue; Base, Mark: Integer; T: PFuncTemplate;
begin
  { the host preludes' deferred builds (ADR 0266) run at the end of this install in eager mode }
  Mark := LazyMark;
  if HeapCeiling <= 0 then HeapCeiling := DefaultHeapCeiling;
  RealmHostInit := @CLIRealmInit;
  HostRealm := CurRealm;
  HostAnnexB := AnnexB;
  HostShadowRealm := ShadowRealm;
  HostIsWhole := False;
  HostRealmBytes := 0;
  if FirstInEngine(EventLoopRootedGen) then
  begin
    AddRoot(@FireNextV); AddRoot(@SharedV); AddRoot(@LoadHostModuleV); AddRoot(@FindHostModuleV);
    AddRoot(@TestingInstallV);
    AddRoot(@DiscardTimersV);
    AddRoot(@TimerQueue); AddRoot(@TimerOneShots); AddRoot(@TimerIntervals);
    AddRoot(@TimerHostTasks);
    AddRoot(@TimerRearmed); AddRoot(@SettleTimersV);
    AddRoot(@RejectionTaskV);
  end;
  FireNextV := VUndefined;
  RejectionTaskV := VUndefined;
  SetRejectionEvents(False);
  DiscardTimersV := VUndefined;
  TimerQueue := VUndefined;
  TimerOneShots := VUndefined;
  TimerIntervals := VUndefined;
  TimerHostTasks := VUndefined;
  TimerRearmed := VUndefined;
  SettleTimersV := VUndefined;
  SharedV := VUndefined;
  LoadHostModuleV := VUndefined;
  FindHostModuleV := VUndefined;
  TestingInstallV := VUndefined;
  Base := TempTop;
  PushPreludeArgs(ShadowRealm, TestMode, AnnexB, ConfigJson);
  { (G, n, shared), then host.js's (G, n, shared, infoJson, testMode, shadowRealm, configJson), in the order the
    CLIs' runtime extensions install (Goccia.runtimeGlobals lists their names in it) }
  if Bare then
  begin
    { host.js trims the global object to the bare surface (shared.bare) }
    DefineOwn(RootAt(Base + 2), AtomOf('bare'), VTrue, pfDefault);
    Result := CallPrelude('<goccia:modules>', ModulesSrc, pkBuiltins, Base, 3, R, Err) and
      CallPrelude('<goccia:web>', WebSrc, pkBuiltins, Base, 3, R, Err) and
      CallPrelude('<goccia:host>', HostSrc, pkBuiltins, Base, 7, Goccia, Err);
    { rooted while the builds may allocate }
    if Result then
    begin
      PushRoot(Goccia);
      Result := FinishHostInstall(Mark, Err);
      Goccia := RootAt(TempTop - 1);
    end;
    { import resolution and import.meta as the CLIs have them; no host modules (goccia:*) and no timers }
    if Result then
    begin
      SharedV := RootAt(Base + 2);
      HostPermissionDenied(SharedV);
      ImportMetaInitHook := @HostInitImportMeta;
      SetHostResolveHook(@HostResolveSpec);
    end;
    PopRoots(TempTop - Base);
    if not Result then Exit;
    PushRoot(Goccia);
    DefineOwn(GlobalObj, AtomOf('Goccia'), Goccia, pfHidden);
    PopRoots(1);
    Result := ParseAndCompile('const Goccia = globalThis.Goccia;', '<goccia:host>', False, T, Err, 1) and RunScript(T);
    if not Result and (Err = '') then Err := 'Goccia binding failed';
    Exit;
  end;
  { the timer globals and goccia:timers, or only the queue (ExposeTimers False): known to the host prelude too }
  if not ExposeTimers then DefineOwn(RootAt(Base + 2), AtomOf('exposeTimers'), VFalse, pfDefault);
  Result := CallWebPreludes(Base, Err) and
    CallPrelude('<goccia:json5>', Json5Src, pkLibrary, Base, 3, R, Err) and
    CallPrelude('<goccia:csv>', DelimitedSrc, pkLibrary, Base, 3, R, Err) and
    CallPrelude('<goccia:jsonl>', JsonlSrc, pkLibrary, Base, 3, R, Err) and
    CallPrelude('<goccia:yaml>', DataTreeSrc, pkLibrary, Base, 3, R, Err) and
    CallPrelude('<goccia:semver>', SemverSrc, pkLibrary, Base, 3, R, Err) and
    CallPrelude('<goccia:host>', HostSrc, pkBuiltins, Base, 7, Goccia, Err);
  if Result then
  begin
    PushRoot(Goccia);
    Result := CallPrelude('<goccia:timers>', TimersSrc, pkBuiltins, Base, 3, R, Err) and
      CallPrelude('<node:async_hooks>', AsyncHooksSrc, pkLibrary, Base, 3, R, Err) and
      { it returns at once in a host without the shim; called in every one, so that every build's prelude snapshot
        holds it }
      CallPrelude('<goccia:vitest>', VitestSrc, pkLibrary, Base, 3, R, Err) and
      { sandbox mode's fs, goccia and goccia:search over the thread's virtual file system }
      (not SandboxActive or CallPrelude('<goccia:sandbox>', SandboxSrc, pkLibrary, Base, 3, R, Err));
    { goccia:test's captures, taken now: its first import may come after a script changed the intrinsics }
    if Result then
    begin
      PushRoot(GlobalObj);
      PushRoot(RootAt(Base + 2));
      Result := CallPrelude('<goccia:test>', TestingSrc, pkLibrary, TempTop - 2, 2, TestingInstallV, Err);
      PopRoots(2);
    end;
    if Result then Result := FinishHostInstall(Mark, Err);
    { (read after the last call that allocates: a collection moves it) }
    Goccia := RootAt(TempTop - 1);
    { shared.timers.fireNext, for the event loop }
    if Result and GetV(RootAt(Base + 2), AtomOf('timers'), R) and IsObject(R) then
    begin
      PushRoot(R);
      Result := GetV(RootAt(TempTop - 1), AtomOf('fireNext'), FireNextV) and
        GetV(RootAt(TempTop - 1), AtomOf('discard'), DiscardTimersV) and
        GetV(RootAt(TempTop - 1), AtomOf('queue'), TimerQueue) and
        GetV(RootAt(TempTop - 1), AtomOf('oneShots'), TimerOneShots) and
        GetV(RootAt(TempTop - 1), AtomOf('intervals'), TimerIntervals) and
        GetV(RootAt(TempTop - 1), AtomOf('hostTasks'), TimerHostTasks) and
        GetV(RootAt(TempTop - 1), AtomOf('rearmed'), TimerRearmed) and
        GetV(RootAt(TempTop - 1), AtomOf('settle'), SettleTimersV);
      PopRoots(1);
    end;
    SharedV := RootAt(Base + 2);
    if Result then HostPermissionDenied(SharedV);
    { the global object's unhandledrejection and rejectionhandled events, from the events prelude }
    if Result then
    begin
      Result := GetV(SharedV, AtomOf('rejectionTask'), RejectionTaskV);
      SetRejectionEvents(Result and IsCallable(RejectionTaskV));
    end;
    if Result then Result := GetV(SharedV, AtomOf('loadHostModule'), LoadHostModuleV) and
      GetV(SharedV, AtomOf('findHostModule'), FindHostModuleV);
    if Result then
    begin
      InstallHostModuleHook;
      ImportMetaInitHook := @HostInitImportMeta;
      JSONExportsHook := @HostJSONExports;
      ModuleSpecifierHook := @HostModuleSpecifier;
      SetHostResolveHook(@HostResolveSpec);
      HostIsWhole := True;
    end;
  end;
  PopRoots(TempTop - Base);
  if not Result then Exit;
  { Goccia: a const binding of the global scope, mirrored on the global object as the CLIs mirror theirs }
  DefineOwn(GlobalObj, AtomOf('Goccia'), Goccia, pfHidden);
  Result := ParseAndCompile('const Goccia = globalThis.Goccia;', '<goccia:host>', False, T, Err, 1) and RunScript(T);
  if not Result and (Err = '') then Err := 'Goccia binding failed';
end;

{ realm R, made last and after Mark (LazyMark), is not the running one and goes, with all that would keep it }
procedure DropRealm(R, Mark: Integer);
begin
  AbandonRealm(CurRealm, R);
  ForgetDroppedRealms(Mark);
end;

{ CreateHostRealm's part that runs as a set-up: the realm and the preludes its globals come from; Res its index }
function Host_NewRealm(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Goccia, V: TValue; Base, First, Mark, Caller, R: Integer; Err: UnicodeString;
begin
  First := LazyMark;
  if not CreateRealmOrForget(R) then Exit(False);
  Mark := LazyMark;
  Err := '';
  Caller := CurRealm;
  Base := TempTop;
  Result := False;
  SwitchRealm(R);
  try
    PushPreludeArgs(HostShadowRealm, False, HostAnnexB, '{}');
    { fetch.js and events.js leave out what needs the engine's one queue of requests, and of rejected promises }
    DefineOwn(RootAt(Base + 2), AtomOf('furtherRealm'), VTrue, pfDefault);
    { AbortSignal.timeout waits in the first realm's timers, which only the preludes see }
    if not GetV(SharedV, AtomOf('timers'), V) then V := VUndefined;
    DefineOwn(RootAt(Base + 2), AtomOf('timers'), V, pfDefault);
    Result := CallWebPreludes(Base, Err) and
      CallPrelude('<goccia:host>', HostSrc, pkBuiltins, Base, 7, Goccia, Err) and
      FinishHostInstall(Mark, Err);
    if Result then
    begin
      HostPermissionDenied(RootAt(Base + 2));
      { old before a script runs, as a new realm's intrinsics are }
      CollectMinor;
    end;
  finally
    PopRoots(TempTop - Base);
    SwitchRealm(Caller);
    { (an exception goes on to RunSetup's caller, without the realm) }
    if not Result then DropRealm(R, First);
  end;
  if not Result then
  begin
    Exit(ThrowError('Error', 'the realm''s host globals could not be installed: ' + Err));
  end;
  Res := MkInt(R);
end;

const
  { more than a set-up leaves behind when its realm is dropped (its literals): a script that frees as much as the drop
    gave back has not made room for the next realm }
  HOST_REALM_LEFT = 64 * 1024;

function CreateHostRealm(var R: Integer): Boolean;
var Res: TValue; Ran: Boolean; Mark: Integer; Held: Int64;
begin
  if not HostIsWhole or not IsObject(SharedV) then Exit(ThrowTypeError('the host has no globals to give another realm'));
  { once one did not fit, the next is not tried without room for it: a set-up runs outside the limits, and leaves its
    code behind when its realm is dropped }
  if (HostRealmBytes > 0) and not HeapReserve(HostRealmBytes) then Exit(ThrowMemoryLimit);
  Res := VUndefined;
  Mark := LazyMark;
  if not RunSetup(NewNativeFunction(Host_NewRealm, '', 0), Res, Ran, nil, 0) then Exit(False);
  { the set-up held the memory limit back: a realm that does not fit is dropped again, before anything refers to it }
  if not HeapReserve(0) then
  begin
    { (what this engine holds alone: other threads change HeapExternalBytes) }
    Held := HeapUsedBytes + HeapNativeBytes;
    DropRealm(IntOf(Res), Mark);
    { the realm's heap goes now: what the caller makes next may fit }
    CollectMinor;
    CollectMajor;
    HostRealmBytes := Max(HostRealmBytes, Held - HeapUsedBytes - HeapNativeBytes + HOST_REALM_LEFT);
    Exit(ThrowMemoryLimit);
  end;
  R := IntOf(Res);
  Result := True;
end;

threadvar
  SnapshotState: TGocciaSnapshotState;

{ what the matches keep until the file's tests have ended counts against the memory limit, for as long as the engine
  lives }
procedure HoldSnapshot(const ABytes: Int64);
begin
  if not HeapKeepForHost(ABytes) then raise EHeapExternalMemoryLimit.CreateRefused(SErrorMemoryLimitExceeded);
end;

procedure SetTestSnapshots(const Host: IGocciaSnapshotHost; Mode: TGocciaSnapshotUpdateMode);
begin
  FreeAndNil(SnapshotState);
  if Host = nil then Exit;
  SnapshotState := TGocciaSnapshotState.Create(Host, Mode);
  SnapshotState.OnHold := @HoldSnapshot;
end;

procedure TestSnapshotsDone;
begin
  FreeAndNil(SnapshotState);
end;

{ [passed, failure message] }
function SnapshotOutcome(Passed: Boolean; const Message: string; var Res: TValue): Boolean;
begin
  PushRoot(MkPtr(NewArray(0, 2)));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), MkBool(Passed));
  PushRoot(StrFromUnicode(Message));
  ArrayPush(ObjOf(RootAt(TempTop - 2)), RootAt(TempTop - 1));
  PopRoots(1);
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ a snapshot state's failure (its file unreadable or malformed) as the matcher's error }
function SnapshotFailed(const E: Exception): Boolean;
begin
  Result := ThrowError('Error', UTF8DecodeKeepingNoncharacters(E.Message));
end;

{ snapshot.available() }
function Snap_Available(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(SnapshotState <> nil);
  Result := True;
end;

{ snapshot.matchExternal(testName, hint, received) }
function Snap_MatchExternal(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Msg: string; Passed: Boolean;
begin
  if SnapshotState = nil then Exit(ThrowError('Error', 'toMatchSnapshot is only available when a snapshot host is installed'));
  try
    Passed := SnapshotState.MatchExternal(ArgStr(Args, Argc, 1), ArgStr(Args, Argc, 2),
      ArgStr(Args, Argc, 3), Msg);
  except
    on E: EHeapExternalMemoryLimit do Exit(ThrowHostRefusal(E));
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      Exit(SnapshotFailed(E));
    end;
  end;
  Result := SnapshotOutcome(Passed, Msg, Res);
end;

{ snapshot.matchInline(testName, hint, received, inline, hasInline, argumentIndex): the call site is the user's frame
  that called the matcher }
function Snap_MatchInline(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Msg: string; Passed: Boolean; Src: UnicodeString; Line, Col, ArgIndex: Integer;
begin
  if SnapshotState = nil then
    Exit(ThrowError('Error', 'toMatchInlineSnapshot is only available when a snapshot host is installed'));
  Src := '';
  Line := 0;
  Col := 0;
  CallSiteNow(Src, Line, Col);
  ArgIndex := 0;
  if (Argc >= 6) and IsNumber(Args[6]) then ArgIndex := Trunc(NumOf(Args[6]));
  try
    Passed := SnapshotState.MatchInline(ArgStr(Args, Argc, 1), ArgStr(Args, Argc, 2),
      ArgStr(Args, Argc, 3), ArgStr(Args, Argc, 4), (Argc >= 5) and ToBool(Args[5]),
      U8(Src), Line, Col, ArgIndex, Msg);
  except
    on E: EHeapExternalMemoryLimit do Exit(ThrowHostRefusal(E));
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      Exit(SnapshotFailed(E));
    end;
  end;
  Result := SnapshotOutcome(Passed, Msg, Res);
end;

{ snapshot.check(testName, hint, keepExternal): a matcher that ends before it compares counts its snapshot's key and
  marks it checked (TGocciaSnapshotState.CheckKey) }
function Snap_Check(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if SnapshotState <> nil then
    try
      SnapshotState.CheckKey(ArgStr(Args, Argc, 1), ArgStr(Args, Argc, 2), (Argc >= 3) and ToBool(Args[3]));
    except
      on E: EHeapExternalMemoryLimit do Exit(ThrowHostRefusal(E));
    end;
  Res := VUndefined;
  Result := True;
end;

{ snapshot.preserve(testName): a skipped or todo test keeps its snapshots }
function Snap_Preserve(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if SnapshotState <> nil then SnapshotState.PreserveTestSnapshots(ArgStr(Args, Argc, 1));
  Res := VUndefined;
  Result := True;
end;

{ snapshot.finish(processUnchecked): the file's snapshots written and the obsolete ones handled; the errors, a list
  of strings }
function Snap_Finish(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Errors: TStringList; I: Integer;
begin
  Errors := TStringList.Create;
  try
    if SnapshotState <> nil then
      try
        SnapshotState.Finish(Errors, (Argc < 1) or ToBool(Args[1]));
      except
        on E: Exception do
        begin
          if IsEngineFault(E) then raise;
          Errors.Add('Snapshot finalization failed: ' + E.Message);
        end;
      end;
    PushRoot(MkPtr(NewArray(0, Errors.Count)));
    for I := 0 to Errors.Count - 1 do
    begin
      PushRoot(StrFromUnicode(UTF8DecodeKeepingNoncharacters(Errors[I])));
      ArrayPush(ObjOf(RootAt(TempTop - 2)), RootAt(TempTop - 1));
      PopRoots(1);
    end;
    Res := RootAt(TempTop - 1);
    PopRoots(1);
  finally
    Errors.Free;
  end;
  Result := True;
end;

{ deadline.callWithin(fn, ms): a test's body under its own deadline (--test-timeout), the work it leaves pending run
  here too, so a wait (a fetch) counts against it; ['ok', the promise or value fn returned], ['threw', the error], or
  ['timeout'] once the deadline ended it. A file deadline sooner than ms stays the one in force, and ends the run.
  That work runs above whatever frames are live when the native is entered, so the testing library enters it for a
  test as a job, with none live (underDeadline in prelude/testing.js); a describe callback (--describe-timeout) is
  called as runTests collects the suites, once the file's code has run (collectSuite, ADR 0392). With a third argument, a function, the result is handed to it before the native returns
  and what it returns is the native's result: the code that awaits a job goes on only after the jobs queued when the
  job returns, those an ended body left among them, and the library acts on a timeout before them. }
function Test_CallWithin(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Ms, Outer, OuterLimit, Elapsed: Int64; NoOuter, Binding, Ok: Boolean; Start: QWord; R, E: TValue;
  Status: UnicodeString; Mark: Integer; ImportsMade, TaskMark: Int64; HostMark: QWord; Work: TEmbedderWork;

  { the body's own deadline ends, however the body did. With no file deadline its timer is stopped first and a
    timeout's abort cleared after: the timer's thread can fire until the stop, and a fire after the clear would end
    what runs next. With a file deadline the timer goes back to what is left of it and the abort is cleared in one
    step with that move, so neither a fire of the test's deadline outlives the clear nor a fire of the file's is
    lost to it (ADR 0285). A timeout of the deadline that is back in force reports that deadline's length again
    (OuterLimit: the limit in force when the body started, the file's), not what is left of it }
  procedure EndOwnDeadline;
  begin
    if not Binding then Exit;
    if NoOuter then
    begin
      LimitsDropTimer;
      ClearTimeoutAbort;
    end
    else
      LimitsRestoreDeadline(Outer - Elapsed, OuterLimit);
  end;

begin
  if (Argc < 1) or not IsCallable(Args[1]) then Exit(ThrowTypeError('callWithin needs a function'));
  Ms := 0;
  if (Argc >= 2) and IsNumber(Args[2]) then Ms := Trunc(NumOf(Args[2]));
  Outer := LimitRemainingMs;
  NoOuter := Outer = 0;
  Binding := (Ms > 0) and (NoOuter or (Ms < Outer));
  OuterLimit := 0;
  if Binding then OuterLimit := LimitsSetDeadline(Ms);
  Mark := FetchMark;
  TaskMark := FetchTaskMark;
  ImportsMade := ImportMark;
  Work := EmbedderWork;
  HostMark := 0;
  if Work <> nil then HostMark := Work.Mark;
  Start := GetTickMilliseconds;
  R := VUndefined;
  Ok := CallValue(Args[1], VUndefined, nil, 0, R);
  PushRoot(R);
  if Ok then Ok := RunEventLoopIn(False);
  Elapsed := Int64(GetTickMilliseconds - Start);
  E := VUndefined;
  if not Ok and Binding and (AbortKind = 1) then
  begin
    EndOwnDeadline;
    Pending := VUndefined;
    { the requests the body started are not waited for after it: their promises stay pending. An abandoned event the
      sink could not record ends the run, as any failed audit does }
    if not FetchCancelFrom(Mark) then
    begin
      PopRoots(1);
      Exit(False);
    end;
    { nor do the fetch tasks it queued (ADR 0284) and the imports it left waiting run in the next test; the ones before
      it stay, and those imports try again: their modules may have come as the deadline passed (PumpEmbedderWork) }
    DiscardFetchTasksFrom(TaskMark);
    DiscardWaitingImportsFrom(ImportsMade);
    ResumeImports;
    if (Work <> nil) and (Work = EmbedderWork) then Work.DiscardFrom(HostMark);
    Status := 'timeout';
  end
  else if not Ok then
  begin
    if Aborting then
    begin
      { another limit ended the run: it goes on unwinding }
      PopRoots(1);
      if Binding and NoOuter then LimitsDropTimer;
      Exit(False);
    end;
    { a deadline that fired as the body threw is not a timeout }
    EndOwnDeadline;
    E := Pending;
    Pending := VUndefined;
    Status := 'threw';
  end
  else
  begin
    { a deadline that fired as the body finished is not a timeout }
    EndOwnDeadline;
    Status := 'ok';
  end;
  PushRoot(E);
  PushRoot(MkPtr(NewArray(0, 2)));
  PushRoot(StrFromUnicode(Status));
  ArrayPush(ObjOf(RootAt(TempTop - 2)), RootAt(TempTop - 1));
  PopRoots(1);
  if Status = 'ok' then ArrayPush(ObjOf(RootAt(TempTop - 1)), RootAt(TempTop - 3))
  else if Status = 'threw' then ArrayPush(ObjOf(RootAt(TempTop - 1)), RootAt(TempTop - 2));
  if (Argc >= 3) and IsCallable(Args[3]) then
  begin
    R := RootAt(TempTop - 1);
    Result := CallValue(Args[3], VUndefined, @R, 1, Res);
    PopRoots(3);
    Exit;
  end;
  Res := RootAt(TempTop - 1);
  PopRoots(3);
  Result := True;
end;

{ work.mark(): the rejection mark of the unit starting (Goccia.Promise RejectionMark) }
function Work_Mark(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(RejectionMark);
  Result := True;
end;

{ the oldest rejection task (Goccia.Promise TakeRejectionTask), after the end of a microtask checkpoint has queued the
  about-to-be-notified list; Ran whether one ran. False when the events prelude's task function failed (an abort: it
  reports a listener's exception itself) }
function RunRejectionTask(var Ran: Boolean): Boolean;
var T, R: TValue; A: array[0..1] of TValue;
begin
  Ran := False;
  Result := True;
  { RejectionTaskV is this engine's only while its events are on (Goccia.Promise RejectionsPending checks the
    engine): another engine on this thread, such as the test262 runner's, may have freed the heap it points into }
  if not RejectionsPending or not IsCallable(RejectionTaskV) then Exit;
  RejectionCheckpoint;
  T := VUndefined;
  while TakeRejectionTask(T) do
  begin
    Ran := True;
    A[0] := T;
    A[1] := MkBool(IsPromiseValue(T));
    if not CallValue(RejectionTaskV, VUndefined, @A[0], 2, R) then Exit(False);
    Exit;
  end;
end;

{ HTML 8.1.7.3 "perform a microtask checkpoint", which ends by notifying about rejected promises, and then the tasks
  that queues, or the rejectionhandled ones queued meanwhile, each with a checkpoint after it (ADR 0282). The event
  loop's checkpoint after each task, and RunHostLoop's (Goccia.Atomics HostCheckpoint). False, with its error, once the
  entry module threw after it had waited at a top-level await: the run fails with that and ends there, as when a module
  throws at once, before a listener hears of it or anything else runs. A step takes its entry's promise over
  (TakeEntryEvaluation), and reports the failure itself }
function Checkpoint: Boolean;
var Ran, Told: Boolean; Reason: TValue;

  { the next rejection that is still without a handler, and whose promise the host does not hold, to the host's sink. The
    host may let go of one before it when it is told, so there is another walk after one that told it }
  function TellOfRejection: Boolean;
  var Sink: TRejectionSink; V: TValue;
  begin
    Sink := RejectionSink;
    Ran := Assigned(Sink) and (TakeNextRejection(RejectionHolds, V) or
      (Told and TakeNextRejection(RejectionHolds, V)));
    Told := Ran;
    Result := not Ran or Sink(V);
  end;

begin
  Told := False;
  StartRejectionWalk;
  repeat
    if not RunMicrotasks then Exit(False);
    if EntryEvaluationFailed(Reason) then
    begin
      Pending := Reason;
      Exit(False);
    end;
    if not RunRejectionTask(Ran) then Exit(False);
    if not Ran and not TellOfRejection then Exit(False);
  until not Ran;
  ForgetServedModules;
  Result := True;
end;

{ work.notify(): the unit ends, so what it left rejected is notified about now (HTML 8.1.4.7), before the runner
  takes it: the end of a microtask checkpoint, then the oldest rejection task; true when one ran. The testing prelude
  calls it only once the job queue is empty, as a checkpoint ends only then, and lets the jobs that task queued run
  before it calls again, as the event loop's checkpoint after a task does, so an
  unhandledrejection listener that cancels the event, or attaches a handler from a job, keeps the rejection from
  failing the unit, and a listener's exception is the unit's (ADR 0282) }
function Work_Notify(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Ran: Boolean;
begin
  Result := RunRejectionTask(Ran);
  Res := MkBool(Ran);
end;

{ work.rejectionsPending(): whether a rejection is yet to be notified about, or a rejection task to run
  (Goccia.Promise RejectionsPending) }
function Work_RejectionsPending(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(RejectionsPending);
  Result := True;
end;

{ work.pendingJobs(): the jobs queued and not yet run (Goccia.Promise PendingJobCount) }
function Work_PendingJobs(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(PendingJobCount);
  Result := True;
end;

{ work.take(mark): the promises rejected without a handler since the mark, no longer tracked for the run: a list for
  work.unhandled }
function Work_Take(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var From: Integer;
begin
  From := 0;
  if (Argc >= 1) and IsNumber(Args[1]) then From := Trunc(NumOf(Args[1]));
  Res := TakeRejections(From);
  Result := True;
end;

{ [true, V] when Found, else [false] }
function FoundPair(Found: Boolean; V: TValue): TValue;
begin
  PushRoot(V);
  PushRoot(MkPtr(NewArray(0, 2)));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), MkBool(Found));
  if Found then ArrayPush(ObjOf(RootAt(TempTop - 1)), RootAt(TempTop - 2));
  Result := RootAt(TempTop - 1);
  PopRoots(2);
end;

{ work.unhandled(list): [true, reason] for the first promise of the list work.take gave that still has no handler,
  else [false]. The list no longer keeps it nor those before it, so the next call goes on behind it }
function Work_Unhandled(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Reason: TValue; Found: Boolean;
begin
  Reason := VUndefined;
  Found := (Argc >= 1) and FirstUnhandledOf(Args[1], Reason);
  Res := FoundPair(Found, Reason);
  Result := True;
end;

{ work.jobError(only): [true, error] for the oldest error a queued callback threw that was not taken yet, else
  [false]; with only true, the others are dropped }
function Work_JobError(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var E: TValue; Found: Boolean;
begin
  if (Argc >= 1) and (Args[1] = VTrue) then Found := TakeJobErrors(E) else Found := TakeJobError(E);
  Res := FoundPair(Found, E);
  Result := True;
end;

{ work.markNoFailure(error), work.isNoFailure(value): an error thrown to end something, as a test's skip throws one. A
  promise rejected with it, a queued callback or a timer that throws it is reported nowhere, after the tests' report
  too }
function Work_MarkNoFailure(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if (Argc >= 1) and IsObject(Args[1]) and (ObjOf(Args[1])^.OKind = okError) then
    ObjOf(Args[1])^.OFlags := ObjOf(Args[1])^.OFlags or ofNoFailure;
  Res := VUndefined;
  Result := True;
end;

function Work_IsNoFailure(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool((Argc >= 1) and IsNoFailure(Args[1]));
  Result := True;
end;

{ work.stalled(f): f is called once, with no arguments, when the event loop has nothing left to run, and nothing can
  settle what the test it waits for waits on, or with the limit's error when the timers spend the limit while it
  waits (TimerBudgetStalls); undefined takes it back }
function Work_Stalled(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if FirstInEngine(StallRootedGen) then AddRoot(@StallV);
  if (Argc >= 1) and IsCallable(Args[1]) then StallV := Args[1] else StallV := VUndefined;
  Res := VUndefined;
  Result := True;
end;

{ the event loop has nothing left: the stall callback, when one waits, taken and called (True), so the loop goes on
  with the jobs it queued; Failed when it threw or met a limit }
function StallCalled(out Failed: Boolean): Boolean;
var F, R: TValue;
begin
  Failed := False;
  if not SameEngine(StallRootedGen) or not IsCallable(StallV) then Exit(False);
  F := StallV;
  StallV := VUndefined;
  PushRoot(F);
  Failed := not CallValue(F, VUndefined, nil, 0, R);
  PopRoots(1);
  Result := True;
end;

function UnitWaits: Boolean;
begin
  Result := SameEngine(StallRootedGen) and IsCallable(StallV);
end;

{ work.collected(): the suites are collected; from now on a job that throws is only recorded }
function Work_Collected(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  JobErrorsDropWork := False;
  Res := VUndefined;
  Result := True;
end;

{ work.point(): where the queued jobs, fetch tasks and waiting imports stand now, for a work.discard before any of them
  runs }
function Work_Point(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  PushRoot(MkPtr(NewArray(0, 3)));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), MkInt(PendingJobCount));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), MkNumber(FetchTaskMark));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), MkNumber(ImportMark));
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ work.discard(...point): the jobs, fetch tasks and waiting imports made since the point dropped (what a hook that threw
  queued must not run in the next one); those before it stay. Without a point, all of them (a benchmark that failed) }
function Work_Discard(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := VUndefined;
  if Argc = 0 then
  begin
    DiscardJobs;
    DropWaitingImports;
    DiscardFetchTasks;
    Exit(True);
  end;
  if (Argc < 3) or not IsNumber(Args[1]) or not IsNumber(Args[2]) or not IsNumber(Args[3]) then
    Exit(ThrowTypeError('discard needs a point'));
  DiscardJobsAfter(Trunc(NumOf(Args[1])));
  DiscardFetchTasksFrom(Trunc(NumOf(Args[2])));
  DiscardWaitingImportsFrom(Trunc(NumOf(Args[3])));
  { no import waits: nor does a module that came for one }
  if not ImportsWaiting then DropWaitingImports;
  Result := True;
end;

{ deadline.settle(p) (runTests of goccia:test outside the test runner): the jobs and timers run until none is left,
  the job errors a test leaves attributed to its unit as the test runner attributes them; p's value, or its
  rejection thrown }
function Test_Settle(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var P, V: TValue; SavedToHost, SavedDrop, Ok: Boolean;
begin
  if Argc >= 1 then P := Args[1] else P := VUndefined;
  if not IsPromiseValue(P) then begin Res := P; Exit(True); end;
  PushRoot(P);
  SavedToHost := JobErrorsToHost;
  SavedDrop := JobErrorsDropWork;
  JobErrorsToHost := True;
  JobErrorsDropWork := False;
  Ok := RunEventLoopIn(True);
  JobErrorsToHost := SavedToHost;
  JobErrorsDropWork := SavedDrop;
  P := RootAt(TempTop - 1);
  PopRoots(1);
  if not Ok then Exit(False);
  case PromiseStatus(P, V) of
    1: begin Res := V; Result := True; end;
    2: begin Pending := V; Result := False; end;
  else
    Result := ThrowError('Error', 'runTests did not finish: a hook or callback waits on work that never comes');
  end;
end;

{ deadline.clock(): nanoseconds on the monotonic clock (runTests' duration) }
function Test_Clock(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(GetNanoseconds);
  Result := True;
end;

{ deadline.callTest(fn, ...args): a test function called with args and with --max-stack counted from its own frame }
function Test_CallTest(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if (Argc < 1) or not IsCallable(Args[1]) then Exit(ThrowTypeError('callTest needs a function'));
  Res := VUndefined;
  Result := CallRebased(Args[1], VUndefined, @Args[2], Argc - 1, Res);
end;

function InstallTestingAPI(var Err: UnicodeString): Boolean;
var Base: Integer; Install, S: TValue;
begin
  if NativeModuleRegistered('goccia:test') then
  begin
    Err := 'Module is already registered: goccia:test';
    Exit(False);
  end;
  if FirstInEngine(TestApiRootedGen) then AddRoot(@TestApiV);
  Base := TempTop;
  { shared.snapshot: the snapshot natives the matchers call }
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 8)));
  DefineNative(RootAt(TempTop - 1), 'available', Snap_Available, 0);
  DefineNative(RootAt(TempTop - 1), 'matchExternal', Snap_MatchExternal, 3);
  DefineNative(RootAt(TempTop - 1), 'matchInline', Snap_MatchInline, 6);
  DefineNative(RootAt(TempTop - 1), 'check', Snap_Check, 3);
  DefineNative(RootAt(TempTop - 1), 'preserve', Snap_Preserve, 1);
  DefineNative(RootAt(TempTop - 1), 'finish', Snap_Finish, 1);
  { --heap-snapshots: expect() hands what it is given to the round trip (Goccia.HeapSnapshot) }
  if HeapObserving then DefineNative(RootAt(TempTop - 1), 'observe', SnapshotObserve, 1);
  DefineOwn(SharedV, AtomOf('snapshot'), RootAt(TempTop - 1), pfDefault);
  PopRoots(1);
  { shared.deadline: the per-test timeout and the runner's settings }
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 4)));
  DefineNative(RootAt(TempTop - 1), 'callWithin', Test_CallWithin, 2);
  DefineOwn(RootAt(TempTop - 1), AtomOf('testTimeoutMs'), MkNumber(TestTimeoutMs), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('describeTimeoutMs'), MkNumber(DescribeTimeoutMs), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('reporter'), MkBool(TestReporterOn), pfDefault);
  DefineNative(RootAt(TempTop - 1), 'print', Host_WriteLine, 1);
  DefineNative(RootAt(TempTop - 1), 'callTest', Test_CallTest, 1);
  DefineNative(RootAt(TempTop - 1), 'settle', Test_Settle, 1);
  DefineNative(RootAt(TempTop - 1), 'clock', Test_Clock, 0);
  DefineOwn(SharedV, AtomOf('deadline'), RootAt(TempTop - 1), pfDefault);
  PopRoots(1);
  { shared.work: the host work each unit leaves (rejections, job errors), attributed to it }
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 8)));
  DefineNative(RootAt(TempTop - 1), 'mark', Work_Mark, 0);
  DefineNative(RootAt(TempTop - 1), 'take', Work_Take, 1);
  DefineNative(RootAt(TempTop - 1), 'notify', Work_Notify, 0);
  DefineNative(RootAt(TempTop - 1), 'pendingJobs', Work_PendingJobs, 0);
  DefineNative(RootAt(TempTop - 1), 'rejectionsPending', Work_RejectionsPending, 0);
  DefineNative(RootAt(TempTop - 1), 'unhandled', Work_Unhandled, 1);
  DefineNative(RootAt(TempTop - 1), 'jobError', Work_JobError, 1);
  DefineNative(RootAt(TempTop - 1), 'markNoFailure', Work_MarkNoFailure, 1);
  DefineNative(RootAt(TempTop - 1), 'isNoFailure', Work_IsNoFailure, 1);
  DefineNative(RootAt(TempTop - 1), 'point', Work_Point, 0);
  DefineNative(RootAt(TempTop - 1), 'discard', Work_Discard, 3);
  DefineNative(RootAt(TempTop - 1), 'collected', Work_Collected, 0);
  DefineNative(RootAt(TempTop - 1), 'stalled', Work_Stalled, 1);
  DefineOwn(SharedV, AtomOf('work'), RootAt(TempTop - 1), pfDefault);
  PopRoots(1);
  DefineOwn(SharedV, AtomOf('moduleOnly'), MkBool(TestModuleOnly), pfDefault);
  { a test file's queued callbacks that throw fail the unit that queued them, not the run (module-only: only while
    runTests runs, deadline.settle) }
  if not TestModuleOnly then
  begin
    JobErrorsToHost := True;
    JobErrorsDropWork := True;
  end;
  { the library, from the captures InstallHostGlobals took (a host without them: taken now) }
  Install := TestingInstallV;
  if not IsCallable(Install) then
  begin
    PushRoot(GlobalObj);
    PushRoot(SharedV);
    Result := CallPrelude('<goccia:test>', TestingSrc, pkLibrary, Base, 2, Install, Err);
    PopRoots(2);
    if not Result then Exit;
  end;
  PushRoot(Install);
  Result := CallValue(RootAt(TempTop - 1), VUndefined, nil, 0, TestApiV);
  PopRoots(1);
  { kept until the library is made: a later import after a failed one makes it from the same captures }
  if Result then TestingInstallV := VUndefined
  else
  begin
    if ToStringV(Pending, S) and IsString(S) then Err := StrToUnicode(StrOf(S)) else Err := '<goccia:test> failed';
    Pending := VUndefined;
  end;
end;

{ report's done(json, error) }
function Test_Done(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: TValue;
begin
  ReportDone := True;
  { no unit is left to take an exception of the work the tests left: a timer's or a queued callback's is uncaught
    (RunTestSuites' Late) }
  JobErrorsToHost := False;
  if (Argc >= 1) and IsString(Args[1]) then ReportJson := StrToUnicode(StrOf(Args[1]))
  else if (Argc >= 2) and ToStringV(Args[2], S) and IsString(S) then ReportErr := StrToUnicode(StrOf(S))
  else ReportErr := 'the test run failed';
  Res := VUndefined;
  Result := True;
end;

procedure HoistTestMocks(const FileName: string; const Source: UnicodeString);
begin
  HoistFile := FileName;
  HoistSource := Source;
end;

{ whether Source names vi.mock, vi.unmock, vitest.mock or vitest.unmock anywhere, a comment included: one pass, which
  looks at the run's limits as it goes }
function MentionsModuleMocks(const Source: UnicodeString): Boolean;
var I, N, Steps: Integer;

  function TextAt(At: Integer; const Text: UnicodeString): Boolean;
  var K: Integer;
  begin
    if (At < 1) or (At + Length(Text) - 1 > N) then Exit(False);
    for K := 1 to Length(Text) do
      if Source[At + K - 1] <> Text[K] then Exit(False);
    Result := True;
  end;

begin
  N := Length(Source);
  Steps := COMPILE_LIMIT_STEPS;
  for I := 1 to N do
  begin
    Dec(Steps);
    if Steps <= 0 then CheckCompileLimits(Steps);
    if (Source[I] = '.') and (TextAt(I - 2, 'vi') or TextAt(I - 6, 'vitest')) and
       (TextAt(I + 1, 'mock') or TextAt(I + 1, 'unmock')) then
      Exit(True);
  end;
  Result := False;
end;

function RunHoistedMocks(const FileName: string): Boolean;
var Lines: TStringList; R: TMockResolver; Mocks: TGocciaMockModules; I: Integer; Path: string; Source: UnicodeString;
  Mock: TMockModule; Base: UnicodeString; SavedSpecifiers: TDictionary<UnicodeString, UnicodeString>;
begin
  Result := True;
  if (HoistFile = '') or (HoistFile <> FileName) then Exit;
  Source := HoistSource;
  HoistFile := '';
  HoistSource := '';
  try
    if not MentionsModuleMocks(Source) then Exit;
    Lines := CreateFileTextLines(NormalizeNewlinesToLF(Source, @CheckCompileLimitsNow), @CheckCompileLimitsNow);
    Path := ExpandHostFileName(FileName);
    Base := HostRealFilePath(UnicodeString(Path));
    if Base = '' then Base := UnicodeString(Path);
    { a load error names a module by the first import of it, which a mock's specifier is not }
    SavedSpecifiers := ImportSpecifiers;
    ImportSpecifiers := nil;
    R := TMockResolver.Create;
    try
      R.Base := Base;
      Mocks := CollectModuleMocks(Lines, Path, [ppJSX], R.Resolve);
    finally
      ImportSpecifiers.Free;
      ImportSpecifiers := SavedSpecifiers;
      R.Free;
      Lines.Free;
    end;
  except
    on ECompileStopped do Exit(False);
  end;
  if Length(Mocks) = 0 then Exit;
  MockSourceName := UnicodeString(FileName);
  MockImportBase := Base;
  if not Assigned(MockModules) then
  begin
    MockModules := TDictionary<UnicodeString, TMockModule>.Create(TSeededUnicodeStringComparer.Create);
    MockFiles := TDictionary<UnicodeString, TMockModule>.Create(TSeededUnicodeStringComparer.Create);
  end;
  { an address the list holds twice keeps its first entry, as the list's lookup did }
  for I := 0 to High(Mocks) do
  begin
    Mock.Address := UnicodeString(Mocks[I].Address);
    Mock.RealPath := UnicodeString(Mocks[I].RealPath);
    Mock.Source := UnicodeString(Mocks[I].Source);
    if not MockModules.ContainsKey(MockKey(Mock.Address)) then MockModules.Add(MockKey(Mock.Address), Mock);
    if Mock.RealPath <> '' then MockFiles.AddOrSetValue(Mock.RealPath, Mock);
  end;
  for I := 0 to High(Mocks) do
    if (Mocks[I].RealPath <> '') and MockFiles.TryGetValue(UnicodeString(Mocks[I].RealPath), Mock) and
       not MockModules.ContainsKey(MockKey(Mock.RealPath)) then MockModules.Add(MockKey(Mock.RealPath), Mock);
end;

function PumpEmbedderWork(TimeoutMs: Cardinal): Boolean;
var Work: TEmbedderWork; Queued, Base: Integer; Waiting: TValue; Stops: Boolean;
begin
  Work := EmbedderWork;
  { the deadline is read here too, not only from the timer thread's flag, which it sets once it is scheduled }
  if (Interrupt <> 0) or LimitDeadlinePassed then Exit(AbortInterrupted);
  Queued := PendingJobCount;
  Waiting := WaitingImportList;
  Base := TempTop;
  PushRoot(Waiting);
  { the pump is the embedder's, and may raise }
  try
    Result := Work.Pump(TimeoutMs);
  finally
    Waiting := RootAt(Base);
    PopRoots(TempTop - Base);
  end;
  { a pump that failed, or during which the deadline passed, delivered nothing the run goes on with: the reactions
    its results queued do not run, as a job taken after an abort does not (a timed-out test's continuation stays
    stopped, and the next run on the engine does not see them) }
  Stops := (Interrupt <> 0) or LimitDeadlinePassed;
  if not Result or Stops then
  begin
    DiscardJobsAfter(Queued);
    { an import the pump resumed lost its job: it waits as before, for the timeout to take only the test's own }
    PutBackWaitingImports(Waiting);
    ServeLateModulesAgain;
  end;
  if Stops then Result := AbortInterrupted;
end;

const
  { how long the embedder's Pump may wait before the engine looks at its other work }
  MAX_PUMP_WAIT_MS = 10;

function EmbedderWorkSlice: Cardinal;
var Remaining: Int64;
begin
  Result := MAX_PUMP_WAIT_MS;
  Remaining := LimitRemainingMs;
  if (Remaining > 0) and (Remaining < Result) then Result := Remaining;
end;

{ the same, and no longer than until the next async wait's timeout }
function EmbedderWorkWait: Cardinal;
var Due, Now_: QWord;
begin
  Result := EmbedderWorkSlice;
  if not AsyncWaitsPending then Exit;
  Due := NextAsyncDeadline;
  Now_ := GetTickMilliseconds;
  if Due <= Now_ then Exit(0);
  if Due - Now_ < Result then Result := Due - Now_;
end;

{ Goccia.Modules' ModuleHostTaskHook: a module the host evaluates before its entry waits on fetch() alone, for a fetch
  task (a data: URL's response) or, while a request it started since Since is in flight, for the next answer, as
  RunEventLoopIn waits for it. No timer, async wait or cleanup runs meanwhile. The embedder's work does, because an
  answer may depend on it }
function RunModuleFetchWork(Since: Integer; out Ran: Boolean): Boolean;
var Due: QWord;
begin
  Ran := True;
  if FetchTaskPending then Exit(RunFetchTask);
  if FetchPendingSince(Since) then
  begin
    if FetchReady(Due, Since) then Exit(FetchPump(True, GetTickMilliseconds));
    if EmbedderWorkPending then Exit(PumpEmbedderWork(EmbedderWorkSlice));
    { a fetch handler's request without a signal deadline is no reason to wait: only the engine's own work answers it }
    if FetchWaitsOutside(Since) or (Due <> High(QWord)) then Exit(FetchPump(True));
  end;
  Ran := False;
  Result := True;
end;

{ async waits and fetches both wait, and the event loop waits for them together. A fetch handler's requests count while a
  wait with a timeout keeps the loop there }
function AsyncWaitsAndFetchesPending: Boolean;
begin
  Result := AsyncWaitsPending and (FetchWaitsOutside or (FetchWaitsInside and (NextAsyncDeadline <> High(QWord))));
end;

{ the async waits' loop returns to the event loop for embedder work, a fetch task, a module that arrived or a request (a
  reaction it ran started one), the fetch handler's also when no wait is left }
function OtherWorkPending: Boolean;
var Due: QWord;
begin
  Result := EmbedderWorkPending or FetchTaskPending or LateArrived or AsyncWaitsAndFetchesPending or
    (FetchWaitsInside and FetchReady(Due));
end;

threadvar
  { the next timer is the first of a run, which has its whole budget of virtual timers (prelude/timers.js spend) }
  TimerBudgetStarts: Boolean;

procedure StartRunTimers;
begin
  TimerBudgetStarts := True;
  ReportDone := False;
end;

{ the error a run that spent its budget of Limit timers fails with (ADR 0347) }
function TimerLimitText(Limit: TValue): UnicodeString;
begin
  Result := 'Timer limit reached: ' + IntToStr(Trunc(NumOf(Limit))) + ' timers started or repeated since the run''s ' +
    'first timer fired have run, and another is due. No real time passes between timers, so timers that keep starting ' +
    'timers would never let the run end';
end;

{ the run has spent its budget of Limit timers and another is due (ADR 0347). True ends the drain and leaves that timer
  queued: once a test file has loaded, whose tests go on with it on a budget of their own, and after the test report,
  when no test waits for it and RunTestSuites drops it. A test that waits is told by TimerBudgetStalls instead (ADR
  0393). Everywhere else, a test file whose top-level await still waits included, the run fails with an error that
  names the limit, or the test that ran under its own deadline does, and the timers go with it }
function TimerBudgetSpent(Limit: TValue): Boolean;
var R, KeepError: TValue;
begin
  if ReportDone or (JobErrorsDropWork and not EntryEvaluationPending) then Exit(True);
  { the exception a timer threw before stays for the unit the limit ends to report (timers.js discard) }
  KeepError := MkBool(True);
  if IsCallable(DiscardTimersV) and not CallValue(DiscardTimersV, VUndefined, @KeepError, 1, R) then Exit(False);
  TimerBudgetStarts := True;
  Result := ThrowError('Error', TimerLimitText(Limit));
end;

{ the run has spent its budget while a test (or a suite's callback) waits on what the timers do, an interval that keeps
  the event loop busy say: that wait is ended with the limit's error, which fails it alone, and the run goes on with
  the timer still queued, which the test runner drops with the unit's other timers (#3694, ADR 0393). True when a wait
  was told so; Failed when the callback threw or met a limit }
function TimerBudgetStalls(Limit: TValue; out Failed: Boolean): Boolean;
var F, R, E: TValue;
begin
  Failed := False;
  if ReportDone or not SameEngine(StallRootedGen) or not IsCallable(StallV) then Exit(False);
  F := StallV;
  StallV := VUndefined;
  PushRoot(F);
  PushRoot(MakeError(ErrorProto, TimerLimitText(Limit)));
  E := RootAt(TempTop - 1);
  Failed := not CallValue(RootAt(TempTop - 2), VUndefined, @E, 1, R);
  PopRoots(2);
  Result := True;
end;

function RunEventLoopIn(Intervals: Boolean): Boolean;
var R: TValue; A: array[0..4] of TValue; Due, Cap: QWord; HostPending, TimersIdle, StallFailed: Boolean;
  IdleCounter: Int64;
begin
  { set once the timers had nothing runnable while host work waits, with the instruction counter then: under an
    instruction limit, idle turns do not run the timers' bytecode again until some guest code (a job, a getter a pump
    ran, a timer's own work) has run and moved the counter }
  TimersIdle := False;
  IdleCounter := 0;
  while True do
  begin
    if not RunMicrotasks then Exit(False);
    { an interval whose callback and microtasks have run counts as started again now, before another host job
      (a fetch task, a FinalizationRegistry cleanup, a fetch, embedder work) can start a timer ahead of it }
    if IsObject(TimerRearmed) and (ArrayLen(ObjOf(TimerRearmed)) > 0) and IsCallable(SettleTimersV) and
      not CallValue(SettleTimersV, VUndefined, nil, 0, R) then Exit(False);
    { the rejection tasks the checkpoint queued, after the interval counts as started again (ADR 0282) }
    if not Checkpoint then Exit(False);
    { a fetch task (WHATWG Fetch, queue a fetch task): the response of a request answered without the network, a
      data: URL's, one task at a time, before the loop waits on any host work, so it waits on no network request,
      async wait or embedder work; like a fetch that finished, it comes before the timers. Each wait below returns
      here once a fetch task is queued. A test file's job that threw took the fetch tasks queued before it and the
      imports that wait for a module with it, as it takes the timers }
    if JobErrorDropsHostTasks then
    begin
      JobErrorDropsHostTasks := False;
      DiscardFetchTasks;
      DropWaitingImports;
    end;
    { the modules the host supplied since the imports last tried }
    if ServeArrivedModules then Continue;
    if FetchTaskPending then
    begin
      if not RunFetchTask then Exit(False);
      Continue;
    end;
    { a fetch handler answers with the engine's own timers and promise callbacks, so nothing waits for its requests here
      (Goccia.FetchHandler): what is ready of them goes on, and the loop with it. The waits that fell due settle first,
      as the answers may start requests for as long as a wait lasts }
    if FetchWaitsInside and FetchReady(Due) then
    begin
      if AsyncWaitsPending then
      begin
        PumpAsyncWaits;
        if not Checkpoint then Exit(False);
      end;
      if not FetchPump(True, GetTickMilliseconds) then Exit(False);
      Continue;
    end;
    HostPending := EmbedderWorkPending;
    if HostPending then
    begin
      if not PumpEmbedderWork(0) or not Checkpoint then Exit(False);
      if FetchTaskPending or LateArrived or not EmbedderWorkPending then Continue;
      { while an embedder can make progress, take only ready built-in work before returning to it }
      PumpAsyncWaits;
      if not Checkpoint then Exit(False);
      if FetchWaitsOutside and (not FetchPump(True, GetTickMilliseconds) or not Checkpoint) then Exit(False);
      if FetchTaskPending or not EmbedderWorkPending then Continue;
    end
    { async waits and fetches both pending: the waits that fell due settle, then the fetches are waited for until
      the next wait's timeout, so neither holds the other up. A fetch handler's requests too, whose signals have a time,
      while a wait with a timeout keeps the loop here }
    else if AsyncWaitsAndFetchesPending then
    begin
      PumpAsyncWaits;
      if not Checkpoint then Exit(False);
      if FetchTaskPending or EmbedderWorkPending or LateArrived or not AsyncWaitsAndFetchesPending then Continue;
      { a wait those reactions started and notified is ready by now: what is there of the fetches is taken, unslept }
      Cap := GetTickMilliseconds;
      if not AsyncWaitsReady(Due) then Inc(Cap, 50);
      if Due > Cap then Due := Cap;
      if not FetchPump(True, Due) then Exit(False);
      Continue;
    end
    else
    begin
      if not RunHostLoop(False, @OtherWorkPending) then Exit(False);
      if OtherWorkPending then Continue;
    end;
    { a FinalizationRegistry's cleanup: one job (one dead cell) at a time, the microtasks it queues before the
      next (9.13 HostEnqueueFinalizationRegistryCleanupJob) }
    if WeakCleanupPending then
    begin
      ClearKeptObjects;
      if not RunWeakCleanup then Exit(False);
      Continue;
    end;
    { the fetches that finished settle first; while any is in flight the loop waits for it before the timers, which
      do not keep real time }
    if FetchWaitsOutside then
    begin
      if EmbedderWorkPending then
      begin
        if not PumpEmbedderWork(EmbedderWorkWait) then Exit(False);
      end
      else if not FetchPump(True) then Exit(False);
      Continue;
    end;
    if TimersIdle and not (InstrCounted and (InstrLeft = IdleCounter)) then TimersIdle := False;
    if IsObject(FireNextV) and (not HostPending or JobErrorDropsTimers or
      (IsObject(TimerHostTasks) and (ArrayLen(ObjOf(TimerHostTasks)) > 0)) or
      (not TimersIdle and IsObject(TimerQueue) and (MapCount(TimerQueue) > 0))) then
    begin
      { a test file's job that threw took the pending timers with it }
      if JobErrorDropsTimers then
      begin
        JobErrorDropsTimers := False;
        if IsCallable(DiscardTimersV) and not CallValue(DiscardTimersV, VUndefined, nil, 0, R) then Exit(False);
      end;
      ClearKeptObjects;
      { after the test report, the work the tests left still runs: its timers, not its intervals (ADR 0259) }
      A[0] := MkBool(Intervals and not ReportDone);
      A[3] := MkBool(ReportDone);
      { real outstanding host work comes before virtual time, as an in-flight fetch does (ADR 0113): while it waits,
        only a timer already due runs }
      A[1] := MkBool(HostPending);
      { a test runner keeps a callback's exception for the unit that scheduled it, as it does a queued callback's;
        otherwise, after the report too (Test_Done), it ends the loop as an uncaught error and fails the run }
      A[2] := MkBool(JobErrorsToHost);
      A[4] := MkBool(TimerBudgetStarts);
      TimerBudgetStarts := False;
      if not CallValue(FireNextV, VUndefined, @A[0], 5, R) then Exit(False);
      if R = VTrue then Continue;
      { a loop that runs intervals tells the test that waits, as it tells one that nothing can settle }
      if IsNumber(R) and Intervals and TimerBudgetStalls(R, StallFailed) then
      begin
        if StallFailed then Exit(False);
        Continue;
      end;
      if IsNumber(R) and not TimerBudgetSpent(R) then Exit(False);
      { only intervals or fake timers wait: nothing changes for them until guest code runs }
      TimersIdle := HostPending and InstrCounted;
      IdleCounter := InstrLeft;
    end;
    if EmbedderWorkPending then
    begin
      if not PumpEmbedderWork(EmbedderWorkWait) then Exit(False);
      Continue;
    end;
    { a request of the fetch handler's may still end by its signal's time }
    if FetchWaitsInside then
    begin
      FetchReady(Due);
      if Due <> High(QWord) then
      begin
        if not FetchPump(True) then Exit(False);
        Continue;
      end;
    end;
    { nothing left to run: while a FinalizationRegistry cell still waits on its target, the host collects once
      (it may at any time, 9.13), so a target that died while nothing allocated still has its cleanup run (a
      sandbox caller's, whose nested run, an engine of its own, collects nothing of the caller's) }
    if IsObject(FireNextV) and WeakCellsWaiting then
    begin
      CollectMinor;
      CollectMajor;
      if WeakCleanupPending then Continue;
    end;
    { a test that waits on what nothing left can settle is told so (work.stalled), and the run goes on; only in a
      loop that runs intervals (the suites' own, Test_Settle's), as one that does not (Test_CallWithin's, under
      --test-timeout) ends with an interval still waiting }
    if Intervals and StallCalled(StallFailed) then
    begin
      if StallFailed then Exit(False);
      Continue;
    end;
    Exit(True);
  end;
end;

function RunEventLoop: Boolean;
begin
  Result := RunEventLoopIn(False);
end;

{ ---------------- pending work in steps (ADR 0359) ---------------- }

constructor TWakeSignal.Create;
begin
  inherited Create;
  FEvent := RTLEventCreate;
  { on Windows a system without room for another handle gives none, and a wait on none would not wait }
  if FEvent = nil then raise EOSError.Create('The engine could not make the event that wakes it');
end;

destructor TWakeSignal.Destroy;
begin
  if FEvent <> nil then RTLEventDestroy(FEvent);
  inherited Destroy;
end;

procedure TWakeSignal.Wake;
begin
  InterlockedExchange(FRequested, 1);
  RTLEventSetEvent(FEvent);
end;

function TWakeSignal.Take: Boolean;
begin
  Result := InterlockedExchange(FRequested, 0) <> 0;
end;

{ shared.timers[Name](Arg), in Res; True with Res undefined in a host without timers }
function CallTimers(const Name: UnicodeString; Arg: TValue; out Res: TValue): Boolean;
var T, F: TValue; Timers, Key: PStr;
begin
  Res := VUndefined;
  if not IsObject(FireNextV) then Exit(True);
  { both atoms first: making one may collect, and then nothing allocates before the call }
  Timers := AtomOf('timers');
  Key := AtomOf(Name);
  Result := GetV(SharedV, Timers, T) and GetV(T, Key, F) and CallValue(F, VUndefined, @Arg, 1, Res);
end;

{ shared.timers[Name](Arg), a call that runs nothing of the script's: outside the entry's limits, so that it is not
  charged and a low frame limit does not refuse it }
function AskTimers(const Name: UnicodeString; Arg: TValue; out Res: TValue): Boolean;
var T, F: TValue; Timers, Key: PStr; Ran: Boolean;
begin
  Res := VUndefined;
  Timers := AtomOf('timers');
  Key := AtomOf(Name);
  Result := GetV(SharedV, Timers, T) and GetV(T, Key, F) and RunSetup(F, Res, Ran, @Arg, 1);
end;

function TimersWaiting: Boolean;
begin
  Result := (IsObject(TimerQueue) and (MapCount(TimerQueue) > 0)) or
    (IsObject(TimerHostTasks) and (ArrayLen(ObjOf(TimerHostTasks)) > 0));
end;

function SetTimersPaced(On: Boolean): Boolean;
var R: TValue;
begin
  Result := CallTimers('setPaced', MkBool(On), R);
end;

procedure TimersPassed(Ms: Double);
var R: TValue;
begin
  if IsObject(FireNextV) and not AskTimers('passed', MkNumber(Ms), R) then Pending := VUndefined;
end;

procedure RecoverTimers;
var R: TValue;
begin
  if IsObject(FireNextV) and not AskTimers('stopped', VUndefined, R) then Pending := VUndefined;
end;

function RunReadyJobs: Boolean;
begin
  Result := Checkpoint;
end;

function ReadPendingWork(out Work: TPendingWork): Boolean;
var R: TValue; Fetches, Waits, Now_: QWord; FetchesReady, WaitsReady, Outside: Boolean;
begin
  Result := True;
  FetchesReady := FetchReady(Fetches);
  WaitsReady := AsyncWaitsReady(Waits);
  { a wait without a timeout is work once it is notified (WaitsReady): nothing says that it will be }
  Work.HoldsClock := FetchWaitsOutside or EmbedderWorkPending or (Waits <> High(QWord)) or HostPromisesOpen;
  Outside := FetchPending or Work.HoldsClock or ImportsWaiting;
  Work.OutsideMs := -1;
  if FetchesReady or WaitsReady or (PendingJobCount > 0) or JobErrorHeld or RejectionsPending or FetchTaskPending or
    WeakCleanupPending or (LateArrived and ImportsWaiting) then
    Work.OutsideMs := 0
  else
  begin
    if Waits < Fetches then Fetches := Waits;
    if Fetches <> High(QWord) then
    begin
      Now_ := GetTickMilliseconds;
      if Fetches > Now_ then Work.OutsideMs := Fetches - Now_ else Work.OutsideMs := 0;
    end;
  end;
  Work.TimerMs := -1;
  if TimersWaiting then
  begin
    Result := AskTimers('untilDue', VUndefined, R);
    { timers are there whatever kept the look from them }
    if not Result then Work.TimerMs := 0
    else if IsNumber(R) then Work.TimerMs := NumOf(R);
  end;
  Work.Any := Outside or (Work.OutsideMs >= 0) or (Work.TimerMs >= 0);
end;

{ the embedder's work waits for its own wake, for at most Ms, on time of its own: the run's limit gets that time back.
  Its code that runs past Ms is on the run's time, and so is the whole wait when it called the script (the getter of a
  result it delivers), which nothing tells apart from the waiting. An end that the run has beside its limit
  (LimitEndsBy) holds for the wait too, here and below }
function PumpWait(Ms: Cardinal): Boolean;
var Left, Now_: Int64;
begin
  Left := LimitsSuspend(True);
  if Left > 0 then LimitsResume(Left + Ms);
  MarkCalls;
  try
    Result := PumpEmbedderWork(Ms);
  finally
    if Left > 0 then
    begin
      Now_ := LimitsSuspend(True);
      if CallsSinceMark then Left := Max(1, Now_ - Ms)
      else if Now_ < Left then Left := Now_;
      LimitsResume(Left);
    end;
  end;
end;

procedure EventWait(E: PRTLEvent; Ms: Cardinal);
var Left: Int64;
begin
  Left := LimitsSuspend(True);
  try
    WaitForRunEvent(E, Ms);
  finally
    LimitsResume(Left);
  end;
end;

function WaitForPendingWork(TimeoutMs: Int64; Signal: TWakeSignal; ClockStands: Boolean): Boolean;
const
  LONGEST_WAIT_MS = 3600000;
  LONGEST_TIMEOUT_MS = 1000000000000;   { some 30 years: in nanoseconds it is within an Int64 }
var Work: TPendingWork; Until_, Left: Int64; Slice: Cardinal; Ms: Double; R: TValue; Woken: Boolean;
begin
  Until_ := 0;
  Woken := False;
  if TimeoutMs > LONGEST_TIMEOUT_MS then TimeoutMs := LONGEST_TIMEOUT_MS;
  if TimeoutMs > 0 then Until_ := GetNanoseconds + TimeoutMs * 1000000;
  try
    while True do
    begin
      { before the looks below: what comes after them sets it again }
      RTLEventResetEvent(Signal.Event);
      { each time: a pump below may have started the first fetch or wait there is }
      FetchAlsoWakes(Signal.Event);
      SharedAsyncAlsoWakes(Signal.Event);
      if (Interrupt <> 0) or LimitDeadlinePassed then Exit(AbortInterrupted);
      if Woken then Exit(True);
      if not ReadPendingWork(Work) then Exit(False);
      if not Work.Any or (Work.OutsideMs = 0) or (Work.TimerMs = 0) or (TimeoutMs = 0) then Exit(True);
      if ClockStands and not Work.HoldsClock and (Work.TimerMs > 0) then
      begin
        { nothing but a timer comes by itself, at a time that comes when it is asked for }
        if (TimeoutMs < 0) or (Work.TimerMs < TimeoutMs) then Ms := Work.TimerMs else Ms := TimeoutMs;
        Exit(AskTimers('pass', MkNumber(Ms), R));
      end;
      { from here on it waits, which a wake that came before ends }
      if Signal.Take then Exit(True);
      Ms := LONGEST_WAIT_MS;
      if TimeoutMs > 0 then
      begin
        Left := Until_ - GetNanoseconds;
        if Left <= 0 then Exit(True);
        if Left / 1000000 < Ms then Ms := Left / 1000000;
      end;
      if (Work.OutsideMs > 0) and (Work.OutsideMs < Ms) then Ms := Work.OutsideMs;
      if not ClockStands and (Work.TimerMs > 0) and (Work.TimerMs < Ms) then Ms := Work.TimerMs;
      Slice := Trunc(DCeil(Ms));
      try
        if EmbedderWorkPending then
        begin
          { its Pump waits for the embedder's own wake, and the engine's other work is looked at between its waits }
          if Slice > MAX_PUMP_WAIT_MS then Slice := MAX_PUMP_WAIT_MS;
          if not PumpWait(Slice) then Exit(False);
        end
        else EventWait(Signal.Event, Slice);
      finally
        { a wake that came meanwhile ends this wait, however the wait ends, and no other }
        Woken := Signal.Take;
      end;
    end;
  finally
    FetchAlsoWakes(nil);
    SharedAsyncAlsoWakes(nil);
  end;
end;

function RunTurn: Boolean;
const
  { a cleanup may leave the next cell dead: a turn takes a finite number of them }
  MAX_CLEANUPS = 100;
var R: TValue; Tasks: Int64; Due: QWord; I: Integer; Fires: Boolean;
begin
  Result := False;
  { what it runs is settled before the first promise callback, whose code may start more: which fetch tasks and timers,
    and the answers that came from outside, whose promise callbacks run with those that are ready }
  Tasks := FetchTaskMark;
  Fires := TimersWaiting;
  if Fires then
  begin
    if not AskTimers('startTurn', VUndefined, R) then Exit;
    Fires := R = VTrue;
  end;
  ClearKeptObjects;
  if AsyncWaitsPending then PumpAsyncWaits;
  { ready without one pending: a cancelled request that has ended, to be let go of }
  if (FetchPending or FetchReady(Due)) and not FetchSettleReady then Exit;
  if EmbedderWorkPending and not PumpEmbedderWork(0) then Exit;
  ServeArrivedModules;
  if not Checkpoint then Exit;
  while FetchTaskPendingBefore(Tasks) do
    if not RunFetchTask or not Checkpoint then Exit;
  for I := 1 to MAX_CLEANUPS do
  begin
    if not WeakCleanupPending then Break;
    ClearKeptObjects;
    if not RunWeakCleanup or not Checkpoint then Exit;
  end;
  while Fires do
  begin
    ClearKeptObjects;
    if not CallTimers('fireDue', VUndefined, R) then Exit;
    if R <> VTrue then Break;
    if not Checkpoint then Exit;
    { an interval counts as started again once the microtasks of its callback have run }
    if IsObject(TimerRearmed) and (ArrayLen(ObjOf(TimerRearmed)) > 0) and
      not CallValue(SettleTimersV, VUndefined, nil, 0, R) then Exit;
  end;
  Result := True;
end;

procedure DiscardFailedRunWork(WeakMark, ModuleMark: Int64; Thrown: TValue; const FailText: UnicodeString;
  HasThrown: Boolean);
var JobError: TValue;
begin
  if ModuleEvaluationsPendingSince(ModuleMark) then
  begin
    { an abort's own error: a job that met the limit may have taken the one it threw. Pending stays the run's. }
    if AbortKind = 3 then Thrown := MakeError(RangeErrorProto, AbortErrorMessage)
    else if AbortKind <> 0 then Thrown := MakeError(ErrorProto, AbortErrorMessage)
    else if not HasThrown then
      if HostErrorHeld and SameEngine(HostErrorRootedGen) then Thrown := HostErrorV
      else Thrown := MakeError(ErrorProto, FailText);
    FailModuleEvaluationsSince(ModuleMark, Thrown);
  end;
  { the embedder's HasPending and Discard may raise: the engine's own work is discarded whatever they did, and the
    exception goes on to the caller }
  try
    DiscardEmbedderWork;
  finally
    DiscardJobs;
    DropWaitingImports;
    { first, because the host holds those until then }
    TakeJobErrors(JobError);
    DiscardRejections(RejectionHolds);
    JobErrorDropsTimers := False;
    JobErrorDropsHostTasks := False;
    if SameEngine(EventLoopRootedGen) then
    begin
      if IsObject(TimerQueue) then DiscardMapEntries(TimerQueue);
      if IsObject(TimerOneShots) then ArraySetLength(ObjOf(TimerOneShots), 0);
      if IsObject(TimerIntervals) then ArraySetLength(ObjOf(TimerIntervals), 0);
      if IsObject(TimerHostTasks) then ArraySetLength(ObjOf(TimerHostTasks), 0);
      if IsObject(TimerRearmed) then ArraySetLength(ObjOf(TimerRearmed), 0);
    end;
    if AbortKind <> 0 then RestoreAsyncContext;
    DiscardFetches;
    DiscardAsyncWaits;
    DiscardWeakCleanup(WeakMark);
  end;
end;

function RunTestSuites(var Json, Err, Late: UnicodeString): Boolean;
var A: array[0..0] of TValue; Report, R, ReportPromise, Reason: TValue; SavedToHost: Boolean; Mark: Integer;
begin
  ReportJson := ''; ReportErr := '';
  StartRunTimers;
  Late := '';
  SavedToHost := JobErrorsToHost;
  if not GetV(TestApiV, AtomOf('report'), Report) then Exit(False);
  { the roots pushed here and JobErrorsToHost are restored however the run ends, an embedder's exception included
    (Test_Done turns JobErrorsToHost off) }
  Mark := TempTop;
  try
    { report is read again from its root after the done function's allocation (a collection moves it) }
    PushRoot(Report);
    PushRoot(NewNativeFunction(Test_Done, 'done', 2));
    A[0] := RootAt(TempTop - 1);
    Report := RootAt(TempTop - 2);
    { the report's promise, rooted across the loop }
    ReportPromise := VUndefined;
    PushRoot(ReportPromise);
    Result := CallValue(Report, TestApiV, @A[0], 1, ReportPromise);
    { read again from its root after the loop (a collection moves it) }
    TempRoots[TempTop - 1] := ReportPromise;
    Result := Result and RunEventLoopIn(True);
    ReportPromise := RootAt(TempTop - 1);
  finally
    JobErrorsToHost := SavedToHost;
    PopRoots(TempTop - Mark);
  end;
  if not Result then
  begin
    { an uncaught error the work the tests left threw after the report: the report stands, and the error fails the
      file as a late rejection does (ADR 0214). An abort's error is the run's. }
    if not ReportDone or (AbortKind <> 0) then
    begin
      Err := TakePendingString;
      Exit;
    end;
    Late := TakePendingString;
    { a thrown value whose text is empty (throw "") still fails the file }
    if Late = '' then Late := 'uncaught exception';
  end
  else if ReportDone then
  begin
    { a queued callback that threw after the last unit took its errors and before the report was done was recorded
      for a unit that never came: the first one is the late error }
    if TakeJobErrors(Reason) then
    begin
      Pending := Reason;
      Late := TakePendingString;
      if Late = '' then Late := 'uncaught exception';
    end;
    { a timer the tests left that the event loop did not reach (an interval, a chain that spent the budget) ends with
      them. An abort meanwhile is the caller's to report }
    if IsCallable(DiscardTimersV) and not CallValue(DiscardTimersV, VUndefined, nil, 0, R) then Pending := VUndefined;
  end;
  if not ReportDone then
  begin
    { the report's own work threw before it called done, as an allocation the memory limit refused while it made the
      report's text does: its promise holds what it threw, the suites' error. Its text is made without running script,
      from the strings the error already holds, so the spent limit cannot refuse it (#3557) }
    if IsPromiseValue(ReportPromise) and (PromiseStatus(ReportPromise, Reason) = 2) then
      Err := ThrownText(Reason);
    Exit(False);
  end;
  Json := ReportJson;
  Err := ReportErr;
  Result := ReportErr = '';
end;

{ ---- the benchmark API (prelude/microbench.js) ---- }

{ n.pendingJobs(): the jobs queued and not yet run, so a synchronous batch drains the jobs its calls queue instead of
  holding all of them until it ends }
function Bench_PendingJobs(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(PendingJobCount);
  Result := True;
end;

threadvar
  BenchApiV: TValue;
  BenchApiRootedGen: Integer;
  { the clock's origin: now() counts from the install, so its nanoseconds stay exact in a double }
  BenchClockBase: Int64;
  BenchEntries: TGocciaBenchEntries;
  BenchEntryCount: Integer;
  BenchTotal: Integer;
  BenchDuration: Int64;

{ a setting as GocciaBenchmarkRunner reads it: the variable's integer, else the default }
function BenchEnvInt(const Name: string; Default: Integer): Integer;
begin
  if not TryStrToInt(GetEnvironmentVariable(Name), Result) then Result := Default;
end;

function ArgNum(Args: PValue; Argc, I: Integer): Double;
begin
  if (I <= Argc) and IsNumber(Args[I]) then Result := NumOf(Args[I]) else Result := 0;
end;

{ now(): nanoseconds on the monotonic clock since the API was installed }
function Bench_Now(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkNumber(GetNanoseconds - BenchClockBase);
  Result := True;
end;

{ forget(): the promises the bodies left rejected without a handler, no longer tracked. A benchmark measures and does
  not assert, so nothing would ever take them (Goccia.Builtins.Benchmark SettleBatch) }
function Bench_Forget(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  DiscardRejections(nil);
  Res := VUndefined;
  Result := True;
end;

{ progress(suite, name, index, total): the host's progress line }
function Bench_Progress(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if Assigned(BenchProgress) then
    CallBenchProgress(ArgStr(Args, Argc, 1), ArgStr(Args, Argc, 2), Trunc(ArgNum(Args, Argc, 3)),
      Trunc(ArgNum(Args, Argc, 4)));
  Res := VUndefined;
  Result := True;
end;

{ entry(suite, name, summaryScope, boxplotScope, failed, thrown, iterations, opsPerSec, meanMs, variancePercentage,
  setupMs, teardownMs, minOpsPerSec, maxOpsPerSec, sampleCount, minSampleMs, p25Ms, medianMs, p75Ms, p99Ms,
  p999Ms, maxSampleMs): one result (for a benchmark that failed, what it threw and no numbers) }
function Bench_Entry(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var E: TGocciaBenchEntry;
begin
  E := Default(TGocciaBenchEntry);
  E.Suite := ArgStr(Args, Argc, 1);
  E.Name := ArgStr(Args, Argc, 2);
  E.SummaryScope := Trunc(ArgNum(Args, Argc, 3));
  E.BoxplotScope := Trunc(ArgNum(Args, Argc, 4));
  E.Failed := (Argc >= 5) and (Args[5] = VTrue);
  if E.Failed then
  begin
    if (Argc >= 6) and Assigned(BenchDescribeThrown) then
      CallBenchDescribeThrown(Args[6], E);
    if E.Error = '' then
      E.Error := 'benchmark failed';
  end
  else
  begin
    E.Iterations := Trunc(ArgNum(Args, Argc, 7));
    E.OpsPerSec := ArgNum(Args, Argc, 8);
    E.MeanMs := ArgNum(Args, Argc, 9);
    E.VariancePercentage := ArgNum(Args, Argc, 10);
    E.SetupMs := ArgNum(Args, Argc, 11);
    E.TeardownMs := ArgNum(Args, Argc, 12);
    E.MinOpsPerSec := ArgNum(Args, Argc, 13);
    E.MaxOpsPerSec := ArgNum(Args, Argc, 14);
    E.SampleCount := Trunc(ArgNum(Args, Argc, 15));
    E.MinSampleMs := ArgNum(Args, Argc, 16);
    E.P25Ms := ArgNum(Args, Argc, 17);
    E.MedianMs := ArgNum(Args, Argc, 18);
    E.P75Ms := ArgNum(Args, Argc, 19);
    E.P99Ms := ArgNum(Args, Argc, 20);
    E.P999Ms := ArgNum(Args, Argc, 21);
    E.MaxSampleMs := ArgNum(Args, Argc, 22);
  end;
  if BenchEntryCount = Length(BenchEntries) then
    SetLength(BenchEntries, 2 * BenchEntryCount + 8);
  BenchEntries[BenchEntryCount] := E;
  Inc(BenchEntryCount);
  Res := VUndefined;
  Result := True;
end;

{ report's done(total, durationNanoseconds) or done(undefined, undefined, error) }
function Bench_Done(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  ReportDone := True;
  if (Argc >= 1) and IsNumber(Args[1]) then
  begin
    BenchTotal := Trunc(NumOf(Args[1]));
    BenchDuration := Trunc(ArgNum(Args, Argc, 2));
  end
  else
  begin
    ReportErr := ArgStr(Args, Argc, 3);
    if ReportErr = '' then ReportErr := 'the benchmark run failed';
  end;
  Res := VUndefined;
  Result := True;
end;

function InstallBenchmarkAPI(var Err: UnicodeString): Boolean;
var Base, Rounds: Integer;
begin
  if NativeModuleRegistered('goccia:microbench') then
  begin
    Err := 'Module is already registered: goccia:microbench';
    Exit(False);
  end;
  if FirstInEngine(BenchApiRootedGen) then AddRoot(@BenchApiV);
  BenchClockBase := GetNanoseconds;
  BenchEntries := nil;
  BenchEntryCount := 0;
  Rounds := BenchEnvInt('GOCCIA_BENCH_ROUNDS', 7);
  if Rounds > 50 then Rounds := 50;
  if Rounds < 1 then Rounds := 1;
  Base := TempTop;
  PushRoot(GlobalObj);
  PushRoot(SharedV);
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 16)));
  DefineNative(RootAt(TempTop - 1), 'now', Bench_Now, 0);
  DefineNative(RootAt(TempTop - 1), 'collect', Host_GC, 0);
  DefineNative(RootAt(TempTop - 1), 'forget', Bench_Forget, 0);
  DefineNative(RootAt(TempTop - 1), 'discardJobs', Work_Discard, 0);
  DefineNative(RootAt(TempTop - 1), 'pendingJobs', Bench_PendingJobs, 0);
  DefineNative(RootAt(TempTop - 1), 'progress', Bench_Progress, 4);
  DefineNative(RootAt(TempTop - 1), 'entry', Bench_Entry, 22);
  DefineOwn(RootAt(TempTop - 1), AtomOf('progressOn'), MkBool(Assigned(BenchProgress)), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('warmup'), MkNumber(BenchEnvInt('GOCCIA_BENCH_WARMUP', 5)), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('calibrationMs'),
    MkNumber(BenchEnvInt('GOCCIA_BENCH_CALIBRATION_MS', 200)), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('calibrationBatch'),
    MkNumber(BenchEnvInt('GOCCIA_BENCH_CALIBRATION_BATCH', 5)), pfDefault);
  DefineOwn(RootAt(TempTop - 1), AtomOf('rounds'), MkNumber(Rounds), pfDefault);
  Result := CallPrelude('<goccia:microbench>', MicrobenchSrc, pkLibrary, Base, 3, BenchApiV, Err);
  PopRoots(3);
end;

function RunBenchmarkSuites(Deterministic: Boolean; out Entries: TGocciaBenchEntries; out Total: Integer;
  out DurationNanoseconds: Int64; var Err: UnicodeString): Boolean;
var A: array[0..1] of TValue; Report, R: TValue;
begin
  Entries := nil;
  Total := 0;
  DurationNanoseconds := 0;
  ReportJson := ''; ReportErr := '';
  StartRunTimers;
  BenchEntryCount := 0;
  BenchTotal := 0;
  BenchDuration := 0;
  if not GetV(BenchApiV, AtomOf('report'), Report) then Exit(False);
  PushRoot(NewNativeFunction(Bench_Done, 'done', 3));
  A[0] := MkBool(Deterministic);
  A[1] := RootAt(TempTop - 1);
  Result := CallValue(Report, BenchApiV, @A[0], 2, R) and RunEventLoop;
  PopRoots(1);
  if not Result then
  begin
    Err := TakePendingString;
    Exit;
  end;
  if not ReportDone then
  begin
    Err := 'the benchmarks did not finish';
    Exit(False);
  end;
  Err := ReportErr;
  Result := ReportErr = '';
  Entries := Copy(BenchEntries, 0, BenchEntryCount);
  Total := BenchTotal;
  DurationNanoseconds := BenchDuration;
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaHostAPIThreadvarCleanup;
begin
  BenchEntries := nil;
  ReadPolicy.Free;
  ReadPolicy := nil;
  MockModules.Free;
  MockModules := nil;
  MockFiles.Free;
  MockFiles := nil;
  HoistFile := '';
  MockSourceName := '';
  MockImportBase := '';
  HoistSource := '';
  ReportJson := '';
  ReportErr := '';
  ResolveCandidate := '';
  FreeAndNil(ImportSpecifiers);
  ShadowWarned.Free;
  ShadowWarned := nil;
  ManifestWritten := '';
  ManifestPath := '';
  GuestScopeDir := '';
end;

initialization
  {$I Goccia.HostAPI.ThreadState.inc}
  InitCriticalSection(InfoJsonLock);
  RegisterThreadvarCleanup(@GocciaHostAPIThreadvarCleanup);
  { a module load failure records the path its missing module resolved to }
  TakeLoadFailureResolved := @TakeResolveCandidate;
  ModuleHostTaskHook := @RunModuleFetchWork;
  ModuleHostWorkMark := @FetchMark;
  { SysUtils fills TrueBoolStrs and FalseBoolStrs on the first BoolToStr(B, True), without a lock: fill them here, on
    the main thread before any engine thread starts, so every later call only reads them }
  BoolToStr(True, True);
  { the YAML and TOML parsers' CheckDataWork polls the run's limits (dataParse): a long parse stops at a spent
    deadline, instruction budget or host abort, one unit per poll }
  DataTreeGuards.CheckWork := @CheckNativeWork;
  { their passes over the whole text or tree poll the same limits without a charge }
  DataTreeGuards.CheckLimits := @CheckNativeLimits;
  { RunHostLoop's checkpoint runs the promise rejection events' tasks too (ADR 0282) }
  HostCheckpoint := @Checkpoint;
finalization
  HostModulesDone;
  DoneCriticalSection(InfoJsonLock);
end.
