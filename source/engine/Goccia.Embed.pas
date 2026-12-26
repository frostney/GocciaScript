unit Goccia.Embed;
{ The engine as a host embeds it: one TGocciaEngine per thread at a time (its state is the thread's, Goccia.Engine).
  Create builds the engine; the settings (language profile, source kind, host config, limits) apply to the run
  that follows; Run compiles and runs one entry file as a script or a module, then its jobs and timers (the
  event loop), and reports how it ended. The command-line hosts (goccia.dpr, and the apps through the host engine)
  build on this instead of on the engine's units. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

uses
  SysUtils, Goccia.Capabilities, Goccia.CapabilityAudit, Goccia.FetchTransport, Goccia.HostEnvironment, Goccia.ModuleResolver, Goccia.Core, Goccia.HostAPI, Goccia.Modules, Goccia.VM,
  Goccia.Instructions, Goccia.InstructionBudget, Goccia.Artifact, Goccia.Clone;

type
  { a console line and the method that wrote it (Goccia.HostAPI TConsoleSink) }
  TGocciaConsoleEvent = TConsoleSink;
  TGocciaNativeModuleFactory = TNativeModuleFactory;
  { a module an embedder supplies when it is first imported: its source text or a bytecode file (DefineModuleProvider) }
  TGocciaModuleProvider = TModuleProvider;
  TGocciaModuleProviderAnswer = TModuleProviderAnswer;
  TGocciaEmbedderWork = TEmbedderWork;
  IGocciaAbortHandle = Goccia.VM.IGocciaAbortHandle;
  { how the entry's completion value is reported: not at all, as String(value) (--print), or as JSON (a CLI's JSON
    report: JSON.stringify's text, with undefined as null and a function or what JSON leaves out as its quoted
    String form) }
  TGocciaResultForm = (grfNone, grfString, grfJSON, grfSandbox, grfREPL, grfREPLColor);
  { a warning of the entry's parse (warning-unsupported-features), given to the host before the entry runs }
  TGocciaWarningEvent = procedure(const Message, Suggestion: UnicodeString; Line, Column: Integer) of object;
  { a warning of an imported module's parse, given as the module compiles (FileName the module's path) }
  TGocciaModuleWarningEvent = procedure(const FileName, Message, Suggestion: UnicodeString; Line, Column: Integer)
    of object;

  { how the entry is compiled: a script, a module, or as the source shows (a top-level import or export
    declaration makes a module); a .mjs file is a module unless the kind says otherwise, and a .cjs file is always a
    script, whatever the kind, in which an import or export declaration is a SyntaxError (ADR 0212) }
  TGocciaSourceKind = (gskDetect, gskScript, gskModule);
  { a run ended by a spent limit (Goccia.VM LimitsArm) rather than by the script }
  TGocciaAbort = (gaNone, gaTimeout, gaInstructionLimit,
    { eight memory refusals in a row (MaxMemory) freed nothing; ErrorText says how much }
    gaMemoryLimit,
    { the host ended the run, past every handler: its abort handle was requested, or AuditSink could not record a
      decision (ErrorText says which) }
    gaHostAbort);

  { a set-up step (TGocciaEngine.BeginSetUpStep and EndSetUpStep): what it puts back when it ends, and the marks of
    the work a step that a limit stopped leaves to discard }
  TGocciaSetUpStep = record
    WeakMark, ModuleMark, EvaluationMark: Int64;
    RecordMark: Integer;
    Rules: TLoadRules;
    { Loads: the step loads modules (BeginSetUpLoads); Armed: it armed the run's limits, which a step asked for from
      a callback of an entry does not, the entry's being in force; DiscardOnError: an error it ends with discards its
      work as a spent limit does }
    Sources, Loads, Armed, DiscardOnError: Boolean;
    { the audit hook in place when the step began (one a run left between runs), which it puts back }
    AuditHook: TAuditHook;
  end;

  { the engine's heap now (Memory): what a CLI's JSON report shows under memory.gc }
  TGocciaMemoryStats = record
    { the heap's bytes, garbage included until a collection frees it; the most it has held }
    LiveBytes, PeakLiveBytes: Int64;
    { every byte the heap has allocated since the engine was made }
    AllocatedBytes: Int64;
    { the heap limit (MaxMemory, else the default ceiling) }
    LimitBytes: Int64;
    { the collections run, less those that ended the engine's set-up (EngineInit's InitIntrinsics) and the host's
      (InstallHost), which are the engine's own: a run that never collects reports none }
    Collections: Integer;
  end;

  { a heap snapshot round trip's object (TGocciaEngine.HeapSnapshotObserved): what the source engine wrote of it and
    how it described it, or why it refused }
  TGocciaHeapRoot = record
    Data: TBytes;
    Description: UnicodeString;
    Refusal: UnicodeString;
  end;
  { a restored object's outcome (TGocciaEngine.HeapSnapshotVerify) }
  TGocciaHeapVerdict = (ghvPassed, ghvRefused, ghvFailed);

  TGocciaRunResult = record
    Ok: Boolean;
    Aborted: TGocciaAbort;
    { the entry was compiled: False for a syntax error, whose message is in ErrorMessage }
    Compiled: Boolean;
    IsModule: Boolean;
    { the uncaught error (ToString), or the limit's message when Aborted }
    ErrorMessage: UnicodeString;
    { the error in parts, for a host's diagnostic: its name and message (ErrorIsError: the thrown value was an
      object with a string name or message, or a syntax error; otherwise ErrorMessage is the thrown value as a
      string), where it was made (the link declaration, first engine-recorded stack frame, or where the source
      was rejected; ErrorLine 0 when unknown) and the parser's suggestion }
    ErrorIsError: Boolean;
    ErrorName, ErrorText, ErrorFile, ErrorSuggestion: UnicodeString;
    ErrorLine, ErrorColumn: Integer;
    { a static import that failed to load: the path its resolution tried, for the host's "Resolved to" line }
    ErrorResolvedPath: UnicodeString;
    { nanoseconds spent parsing and compiling the entry (lexing included), and running it with its event loop }
    CompileNanoseconds, ExecuteNanoseconds: Int64;
    { Dispatch and native work charged while running this entry and its event loop; with a shared
      InstructionBudget attached, the job's count so far instead (do not add those up across engines) }
    HasInstructionCount: Boolean;
    InstructionCount: QWord;
    { ResultForm: the entry's completion value as String(value) or JSON (a module's too: the value of its last
      expression statement), converted after the event loop under the run's limits; a conversion that throws fails
      the run }
    HasResult: Boolean;
    ResultText: UnicodeString;
  end;

  TGocciaEngineTemplate = class;

  { what PrepareHost's install reads of an engine's settings, which an engine template fixes (ADR 0274): every engine
    the template gives starts with these and its host installed }
  TGocciaHostSettings = record
    Profile: TLangProfile;
    ConfigJson: UnicodeString;
    ExposeTimers: Boolean;
    TestMode: Boolean;
    Bare: Boolean;
    Deterministic: Boolean;
    { the thread runs a sandbox (Goccia.Sandbox SetSandbox) when the host is installed: its fs, goccia and
      goccia:search modules are installed then }
    Sandbox: Boolean;
  end;

  TGocciaEngine = class
  private
    FProfile: TLangProfile;
    FSourceKind: TGocciaSourceKind;
    FConfigJson: UnicodeString;
    FTestMode: Boolean;
    FBenchMode: Boolean;
    FHeapSnapshots: Boolean;
    FTimeoutMs, FMaxInstructions, FMaxMemory: Int64;
    FMeasureInstructions: Boolean;
    FInstructionBudget: IGocciaInstructionBudget;
    FSetupAborted: TGocciaAbort;
    FSetupAbortFile: UnicodeString;
    { the set-up steps running now (BeginSetUpStep): one a callback of a step's code starts runs under that step's
      limits }
    FSetUpDepth: Integer;
    { Run left its limits armed for the suites (a test or benchmark file whose entry ran to its end) until RunTests or
      RunBenchmarks ends: a step called in between runs under them }
    FSuiteLimitsHeld: Boolean;
    FNextRunAbort: IRunAbortSignal;
    FMaxFrames: Integer;
    FNativeStackReserve: PtrUInt;
    FHostReady: Boolean;
    { the template the engine came from (NewEngine), and whether it is a clone of its image whose per-engine host
      settings PrepareHost has still to apply }
    FTemplate: TGocciaEngineTemplate;
    FCloned: Boolean;
    FClonePending: Boolean;
    { the collections that ended the engine's set-up (counted in Create) and the host's (InstallHost), left out of
      Memory's count }
    FSetUpCollections: Integer;
    FExposeTimers: Boolean;
    FBare: Boolean;
    FResultForm: TGocciaResultForm;
    FOnConsole: TGocciaConsoleEvent;
    FResolver: TModuleResolver;
    FModuleContentCheck: TModuleContentCheck;
    FModuleCacheLookup: TModuleCacheLookup;
    FModuleCacheStore: TModuleCacheStore;
    FProviderGraph: TProviderGraphCheck;
    FOnWarning: TGocciaWarningEvent;
    FOnModuleWarning: TGocciaModuleWarningEvent;
    FDeterministic: Boolean;
    { a deterministic run's Math.random streams: realm 0 seeded as GocciaScript's deterministic profile is, each
      other realm a fork of it in the order the realms first draw }
    FRandoms: array of IGocciaHostRandom;
    FRandomForks: UInt64;
    FFailOnUnhandledRejection: Boolean;
    { RunTests' late error (LateError) }
    FLateError: UnicodeString;
    { --host-environment: the provider module ('' none), its four exports once loaded (epochNanoseconds,
      monotonicNanoseconds, timeZoneIdentifier, random; rooted), each realm's random stream id (set: first drawn),
      and whether a clock or random export is running (a provider that reads its own source is refused) }
    FHostEnvironment: UnicodeString;
    FEnvLoaded: Boolean;
    { FEnvFns is a root of the engine (registered once) }
    FEnvRooted: Boolean;
    FEnvFns: array[0..3] of TValue;
    FEnvStreams: array of UInt64;
    FEnvStreamSet: array of Boolean;
    FEnvClockCalling, FEnvRandomCalling: Boolean;
    { the module records before the run's entry: those are the host's (globals, manifests, the provider) }
    FModuleMark: Integer;
    { registrations made during the entry and its test or benchmark suites }
    FWeakCleanupMark: Int64;
    { the asynchronous module evaluations started before the run (Goccia.Modules ModuleEvaluationMark) }
    FModuleEvaluationMark: Int64;
    { the module records before the run's entry, and the module evaluations started before it: an abort supersedes the
      unfinished records after the first and the unfinished evaluations after the second (SupersedeAbortedModules) }
    FRunModuleMark: Integer;
    FRunEvaluationStartMark: Int64;
    FAuditSink: TGocciaCapabilityAuditSink;
    { the audit sink failed during the current run, which then ended with HostAbort (Audit) }
    FAuditDeliveryFailed: Boolean;
    { the capability set FFI.open judges libraries by (Capabilities); FFI is installed when it grants ffi }
    FCapabilities: TGocciaCapabilities;
    FFetchMaxResponseBytes: Integer;
    FFetchTransport: IGocciaFetchTransport;
    FInspectDepth: Integer;
    FDiagnosticPathRoot: UnicodeString;
    FCoverage: Boolean;
    FRandomRoot: IGocciaHostRandom;
    FProfileOpcodes, FProfileFunctions: Boolean;
    FJSModuleSources: Boolean;
    { Run, RunTests and RunBenchmarks under way (a host callback such as a module provider runs inside them) }
    FEntryDepth: Integer;
    FProjectRoot: string;
    FHostEnvironmentGuest: Boolean;
    { the entry's file name (Run): an audited decision made outside every script frame is the entry's }
    FRunFile: UnicodeString;
    { RunArtifact's entry: the bytecode file's bytes, run instead of compiling Run's source }
    FArtifactEntry: Boolean;
    FArtifactBytes: RawByteString;
    { Goccia.Modules' TArtifactCheck: a bytecode module's profile against this engine's settings }
    function CheckArtifact(const A: TGocciaArtifact; var Err: UnicodeString): Boolean;
    { the artifact entry loaded: a Script's template in T, or a Module provided under its logical address
      (EntryKey); False with R's error fields set }
    function LoadEntryArtifact(const FileName: string; var T: PFuncTemplate; var EntryKey: UnicodeString;
      var R: TGocciaRunResult): Boolean;
    function NextRandom(Realm: Integer; out D: Double): Boolean;
    function AuditRead(Allow: Boolean; const Subject, Reason: string): Boolean;
    function HostReady(var Err: UnicodeString): Boolean;
    { DefineConfigVirtualModules, from the file or (Held) from the config's bytes the host read already }
    function DefineConfigVirtualModulesFrom(const ConfigPath: UnicodeString; Held: Boolean; const Bytes: RawByteString;
      var Err: UnicodeString): Boolean;
    { Goccia.VM's AuditHook: the script's decisions, located at its call site }
    function AuditFromScript(Kind: TAuditKind; Allow: Boolean; const Subject, Reason: UnicodeString): Boolean;
    procedure SetCapabilities(const Value: TGocciaCapabilities);
    procedure SetProjectRoot(const Value: string);
    procedure SetResolver(Value: TModuleResolver);
    procedure SetContentCheck(const Value: TModuleContentCheck);
    procedure SetCacheLookup(const Value: TModuleCacheLookup);
    procedure SetCacheStore(const Value: TModuleCacheStore);
    procedure SetProviderGraph(const Value: TProviderGraphCheck);
    procedure InstallReadPolicy;
    procedure InstallImportSettings;
    function BeginSetUpLoads: TLoadRules;
    { a set-up step: what the host reads or evaluates for the engine before an entry (a globals module or data file, a
      --global value, a manifest, a config's virtual modules, a --module definition) runs under the run's four limits
      as an entry does: the memory limit, a timeout and an instruction budget of its own (a shared
      InstructionBudget, when one is attached, is charged instead, as for the entry), and the frame bound.
      EndSetUpStep sets SetupAborted, and SetupAbortFile from Path, when a limit stopped it }
    procedure BeginSetUpStep(var Step: TGocciaSetUpStep; Loads, DiscardOnError: Boolean);
    procedure EndSetUpStep(var Step: TGocciaSetUpStep; const Path: UnicodeString; var Ok: Boolean;
      var Err: UnicodeString);
    function ProviderRandom(Realm: Integer; out D: Double): Boolean;
    function ProviderClock(Kind: Integer; out Ns: Int64): Boolean;
    function LoadHostEnvironment: Boolean;
    { a run that ended before its entry ran: the shared budget's count, so the setup work it charged is reported }
    procedure ReportSharedCount(var R: TGocciaRunResult);
    function InstallHost(var Err: UnicodeString): Boolean;
    procedure ApplyEngineSettings(Clocks: Boolean);
    { a clone's host (PrepareHost): the per-engine settings applied, or the engine built again when a template
      setting was changed after NewEngine }
    function FinishClonedHost(var Err: UnicodeString): Boolean;
    function HostSettings: TGocciaHostSettings;
    procedure SetHeapSnapshots(V: Boolean);
    procedure SetOnModuleWarning(const Value: TGocciaModuleWarningEvent);
    procedure SetNativeStackReserve(Value: PtrUInt);
    function RunEntry(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
    function RunEntered(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
    function RunTestsEntered(var Json, Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
    function RunBenchmarksEntered(Deterministic: Boolean; out Entries: TGocciaBenchEntries; out Total: Integer;
      out DurationNanoseconds: Int64; var Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
  public
    { builds this thread's engine; one at a time per thread }
    constructor Create;
    { this thread's engine from a template (TGocciaEngineTemplate.NewEngine): its settings, a clone of its image when
      the image is available and an arena free, else built as Create builds it }
    constructor CreateFrom(Template: TGocciaEngineTemplate);
    { frees this thread's engine: values and closures from it are invalid afterwards }
    destructor Destroy; override;
    { the host's globals and modules (console, timers, URL, goccia:*, ...), installed before the first run: the
      ShadowRealm switch and ConfigJson (the host config as a JSON object of strings, goccia.json's keys) are
      read then. Run installs them when the host has not. }
    function PrepareHost(var Err: UnicodeString): Boolean;
    { whether the engine is a clone of a template's image (CreateFrom) }
    property Cloned: Boolean read FCloned;
    { Call on the engine thread before Run or RunArtifact. The returned handle targets that one entry. }
    function CaptureAbortHandle: IGocciaAbortHandle;
    function Run(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
    { Run for a bytecode file (a .gbc entry, Goccia.Artifact): its recorded goal unless SourceKind names one (a
      conflicting one is an error), its profile checked against the settings before anything of it runs, a
      Module's imports linked as a source module's }
    function RunArtifact(const FileName: string; const Bytes: RawByteString): TGocciaRunResult;
    { the Bundler's compile: Source compiled as Run would compile it (SourceKind, Profile, JSModuleSources), every
      function with its code, and written as a bytecode file (Goccia.Artifact) without running anything. False with
      R's error fields set for source that does not compile, a template the format cannot hold or a file that would
      pass GOCCIA_GBC_MAX_FILE_BYTES }
    function CompileArtifact(const FileName: string; const Source: UnicodeString; out Bytes: TBytes;
      var R: TGocciaRunResult): Boolean;
    { test mode, after Run: the file's suites (Goccia.HostAPI RunTestSuites) under the limits Run armed, which stay in force
      from the file's start; Json their report, else Err why they did not finish and Aborted the limit that ended
      them. The limits are disarmed after. }
    function RunTests(var Json, Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
    { after RunTests: a rejection still without a handler once the work the tests left has run (its text), which
      fails the file; '' for none, and after a LateError, whose discarded work takes pending rejections with it }
    function LateRejection: UnicodeString;
    { after RunTests: the uncaught error the work the tests left ended with after their report (a timer's, a queued
      callback's, a cleanup's or host work's, its text), or a queued callback's exception no test took, which fails
      the file and ends that work; '' for none }
    function LateError: UnicodeString;
    { test mode: the limits Run left armed disarmed, when RunTests does not follow }
    procedure EndTests;
    { benchmark mode, after Run: the file's benchmarks (Goccia.HostAPI RunBenchmarkSuites, once each when
      Deterministic) under the limits Run armed, which stay in force from the file's start, and the profile when
      one is recorded; their results, else Err why they did not finish and Aborted the limit that ended them. The
      limits are disarmed after (EndTests when RunBenchmarks does not follow). }
    function RunBenchmarks(Deterministic: Boolean; out Entries: TGocciaBenchEntries; out Total: Integer;
      out DurationNanoseconds: Int64; var Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
    { with HeapSnapshots, after the file's tests: each distinct object expect() was given, in the order first
      given, written as a heap snapshot (Goccia.HeapSnapshot) and described, or why it cannot be; Observations counts
      every object given, repeats included }
    function HeapSnapshotObserved(out Observations: Integer): TArray<TGocciaHeapRoot>;
    { a fresh engine, set up as the one that wrote Root was (globals, testing API, settings) and not run: restores
      Root, writes it again and describes it. Passed when both match the source's; Refused (Detail why) when this
      engine cannot restore it, a built-in the run changed say; Failed (Detail) when they differ }
    function HeapSnapshotVerify(const Root: TGocciaHeapRoot; const FileName: string; const Source: UnicodeString;
      out Detail: UnicodeString): TGocciaHeapVerdict;
    { whether the run's entry loaded a module from Path (an absolute path), not the host before it: a host shows a
      code frame of such a file only }
    function ModuleLoaded(const Path: UnicodeString): Boolean;
    function ModuleSourcePath(const Path: UnicodeString): UnicodeString;
    { the engine's heap now; call it on the engine's thread }
    function Memory: TGocciaMemoryStats;
    { a deterministic run's stream for a child engine (a sandbox's nested run), forked from realm 0's as a realm's
      is; nil when the run is not deterministic. Call it on the engine's thread. }
    function ForkRandom: IGocciaHostRandom;
    { a decision of the host's own (a node_modules grant) to AuditSink, at the script's call site, during a run on
      the engine's thread: False when the sink raised, the run then ending (gaHostAbort) }
    function Audit(Kind: TGocciaCapabilityKind; Allow: Boolean; const Subject, Reason: string): Boolean;
    { globals injection before Run (Goccia.HostAPI): a data file's globals, and one --global name=value }
    function InjectDataGlobals(const Text, Ext, Path: UnicodeString; var Err: UnicodeString): Boolean;
    function InjectInlineGlobal(const Name, ValueText: UnicodeString; var Err: UnicodeString): Boolean;
    { virtual modules before Run (Goccia.HostAPI) }
    function DefineConfigVirtualModules(const ConfigPath: UnicodeString; var Err: UnicodeString): Boolean;
    { the same for a config already read (a pipe, which cannot be read again): Bytes are its contents, ConfigPath
      names its format and the directory its relative paths resolve from }
    function DefineConfigVirtualModulesFromBytes(const ConfigPath: UnicodeString; const Bytes: RawByteString;
      var Err: UnicodeString): Boolean;
    function DefineManifestVirtualModules(const ManifestPath: UnicodeString; var Err: UnicodeString): Boolean;
    function DefineInlineVirtualModule(const Definition, Base: UnicodeString; var Err: UnicodeString): Boolean;
    { Registers a native factory for an import, with the same lifetime as this engine. }
    function DefineNativeModule(const Specifier: UnicodeString; Factory: TGocciaNativeModuleFactory;
      var Err: UnicodeString): Boolean;
    { Registers a provider asked for an import's source text or bytecode file when it is first imported, with the same
      lifetime as this engine; until then the registration holds nothing in the engine's heap. }
    function DefineModuleProvider(const Specifier: UnicodeString; Provider: TGocciaModuleProvider;
      var Err: UnicodeString): Boolean;
    { Whether an import() or a PreloadModule waits for a module its provider answered mpaLater for. }
    function ImportsWaiting: Boolean;
    { The imports waiting for such a module try again, once the script gives way: call it on the engine's thread, such
      as from a work source's Pump, when one of those modules arrived or is known not to come. Between two runs, they
      go on in the next, as a part of it. }
    procedure ResumeImports;
    { Loads a module and what it imports without running any of it (Goccia.Modules PreloadModule): a promise of undefined,
      which the engine roots only while the load is under way. Call it on the engine's thread while a run is under way, such as from a native; before the
      engine is set up it answers undefined and loads nothing. }
    function PreloadModule(const Specifier: UnicodeString): TValue;
    { Installs a work source for this engine. The caller keeps it alive until it is removed or the engine ends. }
    procedure SetHostWork(Work: TGocciaEmbedderWork);
    function InjectModuleGlobals(const Path: UnicodeString; var Err: UnicodeString): Boolean;
    function DefineModuleManifestVirtualModules(const Path: UnicodeString; var Err: UnicodeString): Boolean;
    property Profile: TLangProfile read FProfile write FProfile;
    property SourceKind: TGocciaSourceKind read FSourceKind write FSourceKind;
    property ConfigJson: UnicodeString read FConfigJson write FConfigJson;
    { the test framework's host: no process exit on an uncaught error, the testing API's globals }
    property TestMode: Boolean read FTestMode write FTestMode;
    { the benchmark runner's host: the limits Run arms stay armed for RunBenchmarks }
    property BenchMode: Boolean read FBenchMode write FBenchMode;
    { the TestRunner's --heap-snapshots: built-ins named before the entry compiles, and expect() keeping what it
      is given for HeapSnapshotObserved (set before InstallTestingAPI and Run) }
    property HeapSnapshots: Boolean read FHeapSnapshots write SetHeapSnapshots;
    { setTimeout and the other timer globals, and goccia:timers (True by default); without them the timer queue
      still serves the host's own users (AbortSignal.timeout) }
    property ExposeTimers: Boolean read FExposeTimers write FExposeTimers;
    { GocciaScriptLoaderBare's engine, the core without a runtime: the global object of Goccia.HostAPI's bare host
      (print, Goccia, no console or web APIs) and no module content provider, so an import of a file it may read
      (ProjectRoot, Capabilities) fails with ERR_MODULE_LOADING_UNSUPPORTED }
    property Bare: Boolean read FBare write FBare;
    { report the entry's completion value (TGocciaRunResult.ResultText) }
    property ResultForm: TGocciaResultForm read FResultForm write FResultForm;
    { console lines go here instead of to stdout (nil: stdout) }
    property OnConsole: TGocciaConsoleEvent read FOnConsole write FOnConsole;
    { the import settings (Resolver to ProviderGraph, Capabilities and ProjectRoot) hold from when they are set until
      they are changed or the engine is freed (set them on its thread): for every import of a script, between two runs too, and for none of the
      loads that set the engine up (globals modules, manifests; docs/embedding.md, Module Resolution).
      The resolver (an import map, aliases, node_modules) is not owned; nil for relative and absolute paths only }
    property Resolver: TModuleResolver read FResolver write SetResolver;
    { each module file's bytes before they load (the resolver's provider packages checked against their pins);
      nil for none }
    property ModuleContentCheck: TModuleContentCheck read FModuleContentCheck write SetContentCheck;
    { a cache of compiled modules (docs/embedding.md, Module compile cache): the entry and each module file it loads
      are looked up by path, source text and completion setting before they compile, and stored after a compile from
      source; nil for either: no lookups, or no stores }
    property ModuleCacheLookup: TModuleCacheLookup read FModuleCacheLookup write SetCacheLookup;
    property ModuleCacheStore: TModuleCacheStore read FModuleCacheStore write SetCacheStore;
    { whether a file is a provider package's, reached as that package (the read policy admits it); nil for none }
    property ProviderGraph: TProviderGraphCheck read FProviderGraph write SetProviderGraph;
    property OnWarning: TGocciaWarningEvent read FOnWarning write FOnWarning;
    { an imported module's parse warnings, from setup loads (virtual modules, globals) and the run alike; set on
      the engine's thread }
    property OnModuleWarning: TGocciaModuleWarningEvent read FOnModuleWarning write SetOnModuleWarning;
    { GocciaScript's deterministic profile (--deterministic): the epoch and monotonic clocks at 0, the time zone
      UTC, Math.random a seeded stream; set before the first run or PrepareHost }
    property Deterministic: Boolean read FDeterministic write FDeterministic;
    { a deterministic engine's Math.random stream for realm 0 (a parent's ForkRandom), instead of the profile's
      seed }
    property RandomRoot: IGocciaHostRandom read FRandomRoot write FRandomRoot;
    { GocciaScript's JavaScript host environment (--host-environment): the module at this path, evaluated before
      the first run's entry, exports the clocks, time zone and random streams the script reads (docs/
      host-environment.md); its time zone is read once, then. Not with Deterministic }
    property HostEnvironment: UnicodeString read FHostEnvironment write FHostEnvironment;
    { the capability decisions of the run (GocciaScript's capability audit, docs/capability-audit.md): the Function
      constructor's, a ShadowRealm's, an eval's, and what the host reports through Audit, each at the script's call
      site. A sink that raises ends the run past every handler (gaHostAbort). Set before Run }
    property AuditSink: TGocciaCapabilityAuditSink read FAuditSink write FAuditSink;
    { the engine's own audit sink could not take an event, which ended the operation with HostAbort (Aborted =
      gaHostAbort) before anything else ended it: reset when Run (and RunArtifact) starts, set by Run, which keeps it
      only for a run it returns as gaHostAbort, and by the test and benchmark suites (RunTests, RunBenchmarks) that run
      afterwards. The hosts that raise EGocciaCapabilityAuditDeliveryError tell that abort from a host's own by it }
    property AuditDeliveryFailed: Boolean read FAuditDeliveryFailed;
    { the engine's capability set (ADR 0122), TGocciaCapabilities.None until it is set: module files are read by its
      read scopes beside ProjectRoot, fetch() judges destinations by its net scopes, and with the ffi capability the
      FFI global is installed, and FFI.open judges each library by its scopes. Set before the host is prepared: set
      later, it reaches module reads alone, and fetch() and FFI keep the set the host was prepared with }
    property Capabilities: TGocciaCapabilities read FCapabilities write SetCapabilities;
    { fetch()'s response-body ceiling in bytes (--max-fetch-bytes); 0 for the default (8 MiB) }
    property FetchMaxResponseBytes: Integer read FFetchMaxResponseBytes write FFetchMaxResponseBytes;
    { the embedder's fetch transport (ADR 0146, Goccia.FetchTransport): each request fetch() starts is handed to it,
      after every check fetch() makes, in place of the network. nil (the default): the network. The engine's own;
      a sandbox child gets none unless its host gives it one. Set before the host is prepared }
    property FetchTransport: IGocciaFetchTransport read FFetchTransport write FFetchTransport;
    { how many levels deep console output renders objects (--inspect-depth), 1 to 64; 0 for the default (5) }
    property InspectDepth: Integer read FInspectDepth write FInspectDepth;
    { the root diagnostics show host files under (Goccia.DiagnosticPaths, --hide-paths): '' shows them as they are.
      The script's stack traces follow it; the host maps the paths it prints itself (an error's location) }
    property DiagnosticPathRoot: UnicodeString read FDiagnosticPathRoot write FDiagnosticPathRoot;
    { coverage of the run's code (Goccia.Coverage): its lines, branches and functions recorded in the calling
      thread's TGocciaCoverageTracker, which the host creates and enables; the run takes the interpreter only }
    property Coverage: Boolean read FCoverage write FCoverage;
    { the runtime profile of the run (--profile): opcode counts and the scalar fast path, and function calls, times
      and allocations, recorded in the calling thread's TGocciaProfiler (Goccia.Profile), which the host creates or
      adopts; the run takes the interpreter only }
    property ProfileOpcodes: Boolean read FProfileOpcodes write FProfileOpcodes;
    { GocciaScript's experimental JavaScript module source objects (--experimental-js-module-source): a source
      phase import of a source text module gives one }
    property JSModuleSources: Boolean read FJSModuleSources write FJSModuleSources;
    { the read capability's module-graph exemption (ADR 0122): a literal import inside this directory (canonical) needs
      no read grant. '' until the host sets it: no exemption, so only a read grant lets a script import a file (ADR
      0348). DiscoverProjectRoot finds the directory the command-line programs set. A sandbox's files are its own, and
      judged by neither }
    property ProjectRoot: string read FProjectRoot write SetProjectRoot;
    { what the host loads for a config between these (its manifests and globals modules) is read under the run's
      read capability, as the script's own reads are }
    { the error the host's last failed load threw (a globals module's, a manifest's) described in R as a run's:
      False when it threw none }
    function DescribeHostError(var R: TGocciaRunResult): Boolean;
    procedure BeginGuestLoads;
    procedure EndGuestLoads;
    { the config naming what the next guest load reads: its own tree needs no grant }
    procedure GuestScope(const Dir: string);
    { whether a file a config names may be read (under BeginGuestLoads): False with Err the refusal }
    function GuestReadAllowed(const Path: UnicodeString; var Err: UnicodeString): Boolean;
    { the host environment's module is a config's (read as the script's), not the command line's }
    property HostEnvironmentGuest: Boolean read FHostEnvironmentGuest write FHostEnvironmentGuest;
    property ProfileFunctions: Boolean read FProfileFunctions write FProfileFunctions;
    { a promise rejected with no handler that still has none when the run ends fails the run, its reason the
      uncaught error (GocciaRunner) }
    property FailOnUnhandledRejection: Boolean read FFailOnUnhandledRejection write FFailOnUnhandledRejection;
    { 0 for none }
    property TimeoutMs: Int64 read FTimeoutMs write FTimeoutMs;
    { the limit that stopped the last set-up step (gaNone: none): InjectModuleGlobals, InjectDataGlobals,
      InjectInlineGlobal, DefineModuleManifestVirtualModules, DefineManifestVirtualModules, DefineConfigVirtualModules
      or DefineInlineVirtualModule, which the host reports as it reports a run's; SetupAbortFile is the file the step
      read or evaluated then (a config's manifest rather than the config), '' for a --global value or a --module
      definition }
    property SetupAborted: TGocciaAbort read FSetupAborted;
    property SetupAbortFile: UnicodeString read FSetupAbortFile;
    property MaxInstructions: Int64 read FMaxInstructions write FMaxInstructions;
    { Count instructions when MaxInstructions is zero. Capped runs always report a count. }
    property MeasureInstructions: Boolean read FMeasureInstructions write FMeasureInstructions;
    { Engines sharing a job attach the same budget before Run. While one is attached it provides both the limit and
      the count, and MaxInstructions and MeasureInstructions are ignored; setup work (a globals module, the host
      environment) is charged to it too. }
    property InstructionBudget: IGocciaInstructionBudget read FInstructionBudget write FInstructionBudget;
    property MaxFrames: Integer read FMaxFrames write FMaxFrames;
    { the native stack in bytes that stays free for the host's own natives, however deep the script that calls them is;
      set on the engine's thread, in force at once. It keeps at most half the thread's stack and always leaves 2 MiB, so
      nothing on a stack of 2 MiB or less, and it reads back as it was set; 0 for the engine's margin alone }
    property NativeStackReserve: PtrUInt read FNativeStackReserve write SetNativeStackReserve;
    { the heap limit in bytes, set as the running thread's HeapCeiling when this engine runs (each thread has its
      own); 0 for the default (Goccia.HostAPI DefaultHeapCeiling) }
    property MaxMemory: Int64 read FMaxMemory write FMaxMemory;
  end;

  { An engine set up once and cloned for each engine it gives (Goccia.Clone, ADR 0274). Create captures an image of an
    engine with Settings and its host installed (on threads of its own; tens of milliseconds); NewEngine then gives
    the calling thread an engine with those settings and the host prepared, a clone of the image, the run's own
    settings (capabilities, limits, the resolver, callbacks) set on it as on any engine before Run or PrepareHost.
    PrepareHost applies the per-engine part of the install (Math.random's seed or a deterministic stream, fetch's
    policy, the inspect depth, the stack path root, FFI); a setting of Settings changed after NewEngine makes it build
    the engine again. Where cloning is not supported, or the image was refused (Reason), NewEngine builds the engine.
    A template is shared by every thread; free it after the engines it gave. }
  TGocciaEngineTemplate = class
  private
    FSettings: TGocciaHostSettings;
    FImage: TEngineImage;
    { a sandbox template's builds: a sandbox each, made here (outside every arena) and apart, so a build that kept
      its sandbox anywhere differs from the others there and the image is refused }
    FCaptureBoxes: array[0..3] of TObject;
    FCaptureBox: LongInt;
    function GetAvailable: Boolean;
    function GetReason: UnicodeString;
  public
    constructor Create(const Settings: TGocciaHostSettings);
    destructor Destroy; override;
    function NewEngine: TGocciaEngine;
    property Settings: TGocciaHostSettings read FSettings;
    { whether NewEngine clones (else it builds, Reason why) }
    property Available: Boolean read GetAvailable;
    property Reason: UnicodeString read GetReason;
    property Image: TEngineImage read FImage;
  end;

{ the recommended language profile: restricted, every compatibility switch off }
function RecommendedProfile: TLangProfile;
{ a new engine's settings as TGocciaEngine.Create leaves them: RecommendedProfile, an empty config object, timers exposed }
function DefaultHostSettings: TGocciaHostSettings;
function SameHostSettings(const A, B: TGocciaHostSettings): Boolean;
{ the project of an entry as the command-line programs name it (ProjectRoot): the nearest goccia config's directory
  above it, else its own directory, canonical }
function DiscoverProjectRoot(const EntryFileName: string): string;

implementation

uses
  Math, Goccia.FileUtils, Goccia.TimingUtils, Goccia.BigInteger, Goccia.Temporal.TimeZone, Goccia.Engine, Goccia.Eval,
  Goccia.Promise, Goccia.Builtins, Goccia.BigIntV, Goccia.ObjModel, Goccia.FFI, Goccia.Fetch, Goccia.Compiler, Goccia.Sandbox, Goccia.Profile, Goccia.Profiler.Compile, Goccia.Weak,
  Goccia.HeapSnapshot, Goccia.Bytecode.Profile, Goccia.EngineFault, Goccia.DiagnosticPaths, Goccia.FileExtensions, Goccia.RegExpV{$IFDEF GOCCIA_FAULT_INJECTION}, Goccia.FaultInjection{$ENDIF},
  Goccia.ThreadState, Goccia.Sandbox.Context;

var
  { the Math.random seeds InstallHost made in this process (FreshRandomSeed's count), shared by every engine thread }
  MathRandomSeedCount: LongInt = 0;

threadvar
  { the built-in JSON.stringify, taken when the host is installed: a script that replaces it does not change a
    report }
  StringifyFn: TValue;
  StringifyRootedGen: Integer;

{ the entry's goal as HostCompileEntry takes it (0 detected, 1 Script, 2 Module, 3 a Script that refuses module
  syntax): a .cjs file is always the last, as Node.js makes it CommonJS whatever else asks (ADR 0212); else the
  host's kind, and without one a .mjs file is a Module }
function EntryGoal(Kind: TGocciaSourceKind; const FileName: string): Integer;
var Ext: string;
begin
  if IsCommonJSFileName(FileName) then Exit(3);
  Ext := LowerCase(ExtractFileExt(FileName));
  case Kind of
    gskScript: Result := 1;
    gskModule: Result := 2;
  else
    if Ext = '.mjs' then Result := 2 else Result := 0;
  end;
end;

function JSONQuoted(const S: UnicodeString): UnicodeString;
var I: Integer; C: WideChar;
begin
  Result := '"';
  for I := 1 to Length(S) do
  begin
    C := S[I];
    case C of
      '"': Result := Result + '\"';
      '\': Result := Result + '\\';
      #8: Result := Result + '\b';
      #9: Result := Result + '\t';
      #10: Result := Result + '\n';
      #12: Result := Result + '\f';
      #13: Result := Result + '\r';
    else
      if Ord(C) < 32 then Result := Result + '\u' + UnicodeString(LowerCase(IntToHex(Ord(C), 4)))
      else Result := Result + C;
    end;
  end;
  Result := Result + '"';
end;

{ the JSON report's text of a completion value JSON leaves out: String(value) (22.1.1.1), so a symbol is its
  SymbolDescriptiveString (20.4.3.4.1) where ToString would throw, and the report's result is always there }
function CompletionString(V: TValue; var S: TValue): Boolean;
var D: TValue;
begin
  if IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol) then
  begin
    D := SymbolDescription(V);
    if D = VUndefined then S := StrFromUnicode('Symbol()')
    else Exit(StrFromUnicodeChecked('Symbol(' + StrToUnicode(StrOf(D)) + ')', S));
    Exit(True);
  end;
  Result := ToStringV(V, S);
end;

{ the report forms of the value at the top of the root stack; False with an exception pending when a conversion threw }
function ResultText(Form: TGocciaResultForm; var Text: UnicodeString): Boolean;
var V, S: TValue;
begin
  V := RootAt(TempTop - 1);
  if Form = grfString then
  begin
    { ToString: a Symbol, which has no string form, throws its TypeError (docs/build-system.md, --print) }
    Result := ToStringV(V, S) and IsString(S);
    if Result then Text := StrToUnicode(StrOf(S));
    Exit;
  end;
  { a sandbox child's value, for the calling engine to decode }
  if Form = grfSandbox then Exit(EncodeSandboxValue(V, Text));
  { the REPL's display of an input's value }
  if Form in [grfREPL, grfREPLColor] then Exit(ReplFormat(V, Form = grfREPLColor, Text));
  { JSON }
  if V = VUndefined then begin Text := 'null'; Exit(True); end;
  if not IsCallable(V) and IsObject(StringifyFn) then
  begin
    if not CallValue(StringifyFn, VUndefined, @V, 1, S) then Exit(False);
    if IsString(S) then
    begin
      Text := StrToUnicode(StrOf(S));
      { what JSON leaves out comes back null too: only null, booleans and numbers keep it }
      V := RootAt(TempTop - 1);
      if (Text <> 'null') or (V = VNull) or (V = VTrue) or (V = VFalse) or IsNumber(V) then Exit(True);
    end;
  end;
  V := RootAt(TempTop - 1);
  Result := CompletionString(V, S) and IsString(S);
  if Result then Text := JSONQuoted(StrToUnicode(StrOf(S)));
end;

{ "    at name (source:line:column)": the first located frame line of a stack text (a built-in's "at name (native)"
  line before it names the built-in that raised the error, and has no location) }
procedure FirstFrameOf(const Stack: UnicodeString; var R: TGocciaRunResult);
var P, Open, Close, C1, C2: Integer; Loc: UnicodeString;
begin
  P := Pos(#10'    at ', Stack);
  while True do
  begin
    if P = 0 then Exit;
    Close := P + 1;
    while (Close <= Length(Stack)) and (Stack[Close] <> #10) do Inc(Close);
    if Copy(Stack, Close - 9, 9) <> ' (native)' then Break;
    { the next frame line, if any }
    if (Close > Length(Stack)) or (Copy(Stack, Close, 8) <> #10'    at ') then Exit;
    P := Close;
  end;
  Dec(Close);
  if (Close <= P) or (Stack[Close] <> ')') then Exit;
  Open := Close;
  while (Open > P) and (Stack[Open] <> '(') do Dec(Open);
  if Open <= P then Exit;
  Loc := Copy(Stack, Open + 1, Close - Open - 1);
  C2 := Length(Loc);
  while (C2 > 0) and (Loc[C2] <> ':') do Dec(C2);
  C1 := C2 - 1;
  while (C1 > 0) and (Loc[C1] <> ':') do Dec(C1);
  if C1 <= 0 then Exit;
  R.ErrorFile := Copy(Loc, 1, C1 - 1);
  R.ErrorLine := StrToIntDef(string(Copy(Loc, C1 + 1, C2 - C1 - 1)), 0);
  R.ErrorColumn := StrToIntDef(string(Copy(Loc, C2 + 1, MaxInt)), 0);
end;

{ the uncaught value in parts (R.ErrorMessage already holds its text), from its string data properties only }
function DescribeThrown(V: TValue; var R: TGocciaRunResult): Boolean;
var Stack, Text, HN, HM: UnicodeString; HasHeader: Boolean;
begin
  Result := False;
  if not IsObject(V) then Exit;
  PushRoot(V);
  try
    { a host prelude's error (a DOMException) reads name and message through getters: the ones it was made with }
    HasHeader := ErrorHeader(RootAt(TempTop - 1), HN, HM);
    if StringDataProperty(RootAt(TempTop - 1), AtomOf('name'), Text) then
    begin
      R.ErrorIsError := True;
      R.ErrorName := Text;
    end
    else if HasHeader then
    begin
      R.ErrorIsError := True;
      R.ErrorName := HN;
    end;
    if StringDataProperty(RootAt(TempTop - 1), AtomOf('message'), Text) then
    begin
      R.ErrorIsError := True;
      R.ErrorText := Text;
    end
    else if HasHeader then
    begin
      R.ErrorIsError := True;
      R.ErrorText := HM;
    end;
    { located only from the provenance the engine recorded when it made the error, never from a thrown value's
      own stack string, which can name any file }
    Result := ErrorSourceLocation(RootAt(TempTop - 1), R.ErrorFile, R.ErrorLine, R.ErrorColumn);
    if not Result and ErrorStackProvenance(RootAt(TempTop - 1), Stack) then FirstFrameOf(Stack, R);
    { the host's suggestion for the error it threw (a PermissionDenied's grant) }
    if ErrorHostSuggestion(RootAt(TempTop - 1), Text) then R.ErrorSuggestion := Text;
  finally
    PopRoots(1);
  end;
  Pending := VUndefined;
end;

{ the place of an error a module load failed with: a module that did not parse, where its SyntaxError stands; a static
  import that did not load, at its declaration (GocciaScript's RuntimeError). An entry module, keyed EntryKey, keeps
  the name it was run under, EntryName, as parser errors do; a load with no entry passes '' for both. }
procedure LocateLoadFailure(const LoadFailed: TModuleLoadFailure; const EntryKey, EntryName: UnicodeString;
  var R: TGocciaRunResult);
begin
  R.ErrorIsError := True;
  R.ErrorFile := LoadFailed.Path;
  R.ErrorLine := LoadFailed.Line;
  R.ErrorColumn := LoadFailed.Column;
  if LoadFailed.Parse then
  begin
    R.ErrorName := LoadFailed.Name;
    if (EntryKey <> '') and (LoadFailed.Path = EntryKey) then R.ErrorFile := EntryName;
    R.ErrorSuggestion := LoadFailed.Suggestion;
  end
  else
  begin
    { a refused read stays the PermissionDenied it is, and a limit the load met (a refused allocation, an exhausted
      stack) the RangeError it is, located at the declaration }
    if (R.ErrorName <> 'PermissionDenied') and (R.ErrorName <> 'RangeError') then R.ErrorName := 'RuntimeError';
    R.ErrorResolvedPath := LoadFailed.Resolved;
  end;
end;

function RecommendedProfile: TLangProfile;
begin
  Result := Default(TLangProfile);
  Result.Restricted := True;
end;

function DefaultHostSettings: TGocciaHostSettings;
begin
  Result := Default(TGocciaHostSettings);
  Result.Profile := RecommendedProfile;
  Result.ConfigJson := '{}';
  Result.ExposeTimers := True;
end;

function SameHostSettings(const A, B: TGocciaHostSettings): Boolean;
begin
  Result := CompareByte(A.Profile, B.Profile, SizeOf(TLangProfile)) = 0;
  Result := Result and (A.ConfigJson = B.ConfigJson) and (A.ExposeTimers = B.ExposeTimers) and
    (A.TestMode = B.TestMode) and (A.Bare = B.Bare) and (A.Deterministic = B.Deterministic) and
    (A.Sandbox = B.Sandbox);
end;

{ GOCCIA_CLONE=1 (a test mode): every engine Create makes is a clone of one image of a bare engine (EngineInit), made
  by the first, so a whole suite runs on cloned engines }
var
  BareImageLock: TRTLCriticalSection;
  BareImageMode: Integer = -1;
  BareImage: TEngineImage;

function BuildBareImage(Data: Pointer; var Err: UnicodeString): Boolean;
begin
  EngineInit;
  Result := True;
end;

procedure TeardownBareImage(Data: Pointer);
begin
  EngineDone;
end;

function CloneBareEngine: Boolean;
var Err: UnicodeString;
begin
  if BareImageMode = 0 then Exit(False);
  EnterCriticalSection(BareImageLock);
  try
    if BareImageMode < 0 then
    begin
      if GetEnvironmentVariable('GOCCIA_CLONE') = '1' then
      begin
        BareImage := TEngineImage.Create(@BuildBareImage, @TeardownBareImage, nil);
        if EngineCloningSupported and not BareImage.Available then
          raise Exception.Create('GOCCIA_CLONE: ' + string(BareImage.Reason));
        BareImageMode := 1;
      end
      else BareImageMode := 0;
    end;
  finally
    LeaveCriticalSection(BareImageLock);
  end;
  Result := (BareImageMode = 1) and BareImage.Clone(Err);
end;

constructor TGocciaEngine.Create;
begin
  inherited Create;
  FCapabilities := TGocciaCapabilities.None;
  FProfile := RecommendedProfile;
  FConfigJson := '{}';
  FExposeTimers := True;
  if CloneBareEngine then FCloned := True
  else EngineInit;
  InstallImportSettings;
  { the heap's counters start at zero with it, so all it has run so far is set-up's (InitIntrinsics ends with one) }
  FSetUpCollections := GCMinorCount + GCMajorCount;
end;

constructor TGocciaEngine.CreateFrom(Template: TGocciaEngineTemplate);
var Err: UnicodeString;
begin
  inherited Create;
  FCapabilities := TGocciaCapabilities.None;
  FTemplate := Template;
  FProfile := Template.Settings.Profile;
  FConfigJson := Template.Settings.ConfigJson;
  FExposeTimers := Template.Settings.ExposeTimers;
  FTestMode := Template.Settings.TestMode;
  FBare := Template.Settings.Bare;
  FDeterministic := Template.Settings.Deterministic;
  if (Template.FImage <> nil) and Template.FImage.Clone(Err) then
  begin
    FCloned := True;
    FHostReady := True;
    FClonePending := True;
  end
  else
    EngineInit;
  InstallImportSettings;
  { set-up's collections, the host's included for a clone (its image's counts are the set-up's) }
  FSetUpCollections := GCMinorCount + GCMajorCount;
end;

function TGocciaEngine.NextRandom(Realm: Integer; out D: Double): Boolean;
begin
  if Realm >= Length(FRandoms) then SetLength(FRandoms, Realm + 1);
  if FRandoms[Realm] = nil then
  begin
    Inc(FRandomForks);
    FRandoms[Realm] := FRandoms[0].Fork(FRandomForks);
  end;
  D := FRandoms[Realm].NextDouble;
  Result := True;
end;

const
  STREAM_HASH_INCREMENT = UInt64($9E3779B97F4A7C15);
  STREAM_HASH_MULTIPLIER = UInt64($BF58476D1CE4E5B9);

{$PUSH}{$Q-}{$R-}
{ a child stream's id from its parent's and the child's number (Goccia.HostEnvironment.JavaScript's
  DeriveStreamId: a realm's stream is the provider's own fork of the engine's) }
function DeriveStreamId(Parent, Child: UInt64): UInt64;
begin
  Result := (Parent xor STREAM_HASH_INCREMENT) + Child;
  Result := (Result xor (Result shr 30)) * STREAM_HASH_MULTIPLIER;
  Result := Result xor (Result shr 27);
end;
{$POP}

function BigFromQWord(Q: UInt64): TBigInteger;
begin
  if Q shr 32 = 0 then Exit(TBigInteger.FromInt64(Int64(Q)));
  Result := TBigInteger.FromInt64(Int64(Q shr 32)).Multiply(TBigInteger.FromInt64($100000000)).Add(
    TBigInteger.FromInt64(Int64(Q and $FFFFFFFF)));
end;

{ Math.random through the provider's random(streamId): realm 0 stream 0n, each other realm a fork in the order
  the realms first draw }
function TGocciaEngine.ProviderRandom(Realm: Integer; out D: Double): Boolean;
var A: array[0..0] of TValue; R: TValue;
begin
  D := 0;
  if FEnvRandomCalling then
    Exit(ThrowTypeError('Host environment export "random" cannot call Math.random recursively'));
  if Realm >= Length(FEnvStreams) then
  begin
    SetLength(FEnvStreams, Realm + 1);
    SetLength(FEnvStreamSet, Realm + 1);
  end;
  if not FEnvStreamSet[Realm] then
  begin
    if Realm > 0 then
    begin
      Inc(FRandomForks);
      FEnvStreams[Realm] := DeriveStreamId(0, FRandomForks);
    end;
    FEnvStreamSet[Realm] := True;
  end;
  A[0] := BigToValue(BigFromQWord(FEnvStreams[Realm]));
  FEnvRandomCalling := True;
  try
    Result := CallValue(FEnvFns[3], VUndefined, @A[0], 1, R);
  finally
    FEnvRandomCalling := False;
  end;
  if not Result then Exit;
  if not IsNumber(R) then Exit(ThrowTypeError('Host environment export "random" must return a Number'));
  D := NumOf(R);
  if IsNan(D) or IsInfinite(D) or (D < 0) or (D >= 1) then
    Exit(ThrowError('RangeError', 'Host environment export "random" must return a finite Number greater ' +
      'than or equal to 0 and less than 1'));
end;

{ the provider's epochNanoseconds() (Kind 0) or monotonicNanoseconds() (1): an Int64-range BigInt or a safe
  integer Number }
function TGocciaEngine.ProviderClock(Kind: Integer; out Ns: Int64): Boolean;
var Name: UnicodeString; R: TValue; B: TBigInteger; D: Double;
begin
  Ns := 0;
  if Kind = 0 then Name := 'epochNanoseconds' else Name := 'monotonicNanoseconds';
  if FEnvClockCalling then
    Exit(ThrowTypeError('Host environment export "' + Name + '" cannot call a host time source recursively'));
  FEnvClockCalling := True;
  try
    Result := CallValue(FEnvFns[Kind], VUndefined, nil, 0, R);
  finally
    FEnvClockCalling := False;
  end;
  if not Result then Exit;
  if IsBigInt(R) then
  begin
    B := ValueToBig(R);
    if (B.Compare(TBigInteger.FromInt64(Low(Int64))) < 0) or (B.Compare(TBigInteger.FromInt64(High(Int64))) > 0) then
      Exit(ThrowError('RangeError', 'Host environment export "' + Name + '" must return an Int64-range BigInt'));
    Ns := B.ToInt64;
    Exit(True);
  end;
  if IsNumber(R) then
  begin
    D := NumOf(R);
    if IsNan(D) or IsInfinite(D) or (Frac(D) <> 0) or (Abs(D) > 9007199254740991.0) then
      Exit(ThrowError('RangeError', 'Host environment export "' + Name +
        '" must return a safe integer Number or Int64-range BigInt'));
    Ns := Trunc(D);
    Exit(True);
  end;
  Result := ThrowTypeError('Host environment export "' + Name + '" must return a Number or BigInt');
end;

function TGocciaEngine.DefineNativeModule(const Specifier: UnicodeString; Factory: TGocciaNativeModuleFactory;
  var Err: UnicodeString): Boolean;
begin
  Result := HostReady(Err) and Goccia.HostAPI.DefineNativeModule(Specifier, Factory, Err);
end;

function TGocciaEngine.DefineModuleProvider(const Specifier: UnicodeString; Provider: TGocciaModuleProvider;
  var Err: UnicodeString): Boolean;
begin
  Result := HostReady(Err) and Goccia.HostAPI.DefineModuleProvider(Specifier, Provider, Err);
end;

{ the provider module evaluated, its exports checked and taken, the clocks and Math.random routed through them,
  performance's time origin taken from them, then the time zone read; False with the error pending }
function TGocciaEngine.LoadHostEnvironment: Boolean;
const NAMES: array[0..3] of UnicodeString = ('epochNanoseconds', 'monotonicNanoseconds', 'timeZoneIdentifier',
  'random');
var NS, V, R: TValue; I: Integer; Z, C: string; PrevClock: THostClockFn; PrevRandom: THostRandomFn;
  Committed: Boolean; PrevOriginMs: Double; PrevOriginMonoNs: Int64;
begin
  if FDeterministic then
    Exit(ThrowTypeError('A host environment module cannot be combined with the deterministic profile'));
  Result := False;
  if not EvaluateModuleNamespace(UnicodeString(ExpandFileName(UTF8Encode(FHostEnvironment))), NS) then Exit;
  PushRoot(NS);
  try
    for I := 0 to 3 do
    begin
      if not GetV(RootAt(TempTop - 1), AtomOf(NAMES[I]), V) then Exit;
      if not IsCallable(V) then
        Exit(ThrowTypeError('Host environment module must export callable "' + NAMES[I] + '"'));
      FEnvFns[I] := V;
    end;
  finally
    PopRoots(1);
  end;
  if not FEnvRooted then
  begin
    AddRootRange(@FEnvFns[0], 4);
    FEnvRooted := True;
  end;
  FRandomForks := 0;
  SetLength(FEnvStreams, 0);
  SetLength(FEnvStreamSet, 0);
  PrevClock := HostClock;
  PrevRandom := HostRandom;
  PrevOriginMs := TimeOriginMs;
  PrevOriginMonoNs := TimeOriginMonoNs;
  HostClock := ProviderClock;
  HostRandom := ProviderRandom;
  { the provider counts as loaded only once its setup has finished: a setup an error or an abort stopped in one of its
    calls is undone, and the next run loads it again }
  Committed := False;
  try
    if not TimeOriginInit then Exit;
    { the default time zone, read once (Date's local time, Temporal.Now, Intl), as GocciaScript canonicalizes it }
    FEnvClockCalling := True;
    try
      if not CallValue(FEnvFns[2], VUndefined, nil, 0, R) then Exit;
    finally
      FEnvClockCalling := False;
    end;
    if not IsString(R) then Exit(ThrowTypeError('Host environment export "timeZoneIdentifier" must return a string'));
    Z := StrToUnicode(StrOf(R));
    if TimeZoneIdentifiersEqual(Z, 'UTC') then Z := 'UTC'
    else if TryCanonicalizeTimeZoneIdentifierCase(Z, C) and IsValidTimeZone(C) then Z := C
    else if not IsValidTimeZone(Z) then
      Exit(ThrowError('RangeError', 'Host environment export "timeZoneIdentifier" returned an unsupported time ' +
        'zone: ' + Z));
    TimeZoneOverride := Z;
    FEnvLoaded := True;
    Committed := True;
    Result := True;
  finally
    if not Committed then
    begin
      HostClock := PrevClock;
      HostRandom := PrevRandom;
      TimeOriginMs := PrevOriginMs;
      TimeOriginMonoNs := PrevOriginMonoNs;
      for I := 0 to 3 do FEnvFns[I] := VUndefined;
    end;
  end;
end;

procedure TGocciaEngine.ReportSharedCount(var R: TGocciaRunResult);
begin
  if FInstructionBudget = nil then Exit;
  R.HasInstructionCount := True;
  R.InstructionCount := FInstructionBudget.Count;
end;

procedure TGocciaEngine.SetCapabilities(const Value: TGocciaCapabilities);
begin
  FCapabilities := Value;
  InstallReadPolicy;
end;

procedure TGocciaEngine.SetProjectRoot(const Value: string);
begin
  FProjectRoot := Value;
  InstallReadPolicy;
end;

procedure TGocciaEngine.SetResolver(Value: TModuleResolver);
begin
  FResolver := Value;
  SetHostResolver(Value);
end;

procedure TGocciaEngine.SetContentCheck(const Value: TModuleContentCheck);
begin
  FModuleContentCheck := Value;
  SetModuleContentCheck(Value);
end;

procedure TGocciaEngine.SetCacheLookup(const Value: TModuleCacheLookup);
begin
  FModuleCacheLookup := Value;
  SetModuleCache(FModuleCacheLookup, FModuleCacheStore);
end;

procedure TGocciaEngine.SetCacheStore(const Value: TModuleCacheStore);
begin
  FModuleCacheStore := Value;
  SetModuleCache(FModuleCacheLookup, FModuleCacheStore);
end;

procedure TGocciaEngine.SetProviderGraph(const Value: TProviderGraphCheck);
begin
  FProviderGraph := Value;
  SetProviderGraphCheck(Value);
end;

procedure TGocciaEngine.InstallReadPolicy;
begin
  SetReadPolicy(True, FCapabilities, FProjectRoot, AuditRead);
end;

{ what the thread's imports go through, this engine's from its creation until it is freed: an import() runs when its
  job does, which can be between two runs (ADR 0346) }
procedure TGocciaEngine.InstallImportSettings;
begin
  SetHostResolver(FResolver);
  SetModuleContentCheck(FModuleContentCheck);
  SetModuleCache(FModuleCacheLookup, FModuleCacheStore);
  SetArtifactCheck(CheckArtifact);
  SetProviderGraphCheck(FProviderGraph);
  InstallReadPolicy;
end;

{ the modules the host loads to set the engine up reach none of its import settings, from here until SetHostLoadRules
  puts back the rules this returns; one loaded from a callback of a run is a part of that run }
function TGocciaEngine.BeginSetUpLoads: TLoadRules;
begin
  Result := SetHostLoadRules(lrSetUp);
  if FEntryDepth > 0 then SetHostLoadRules(Result);
end;

procedure TGocciaEngine.BeginSetUpStep(var Step: TGocciaSetUpStep; Loads, DiscardOnError: Boolean);
begin
  Step := Default(TGocciaSetUpStep);
  Step.Loads := Loads;
  Step.DiscardOnError := DiscardOnError;
  { a step from a callback of an entry or of another step (a module provider that defines a module), or one between
    an entry and its suites, runs under the limits in force, and leaves the outer step's record of a spent limit
    alone }
  Step.Armed := (FEntryDepth = 0) and (FSetUpDepth = 0) and not FSuiteLimitsHeld;
  if Step.Armed then
  begin
    FSetupAborted := gaNone;
    FSetupAbortFile := '';
    TakeAbortedSetUpFile;
    TakeDataRefused;
    Step.WeakMark := WeakCleanupMark;
    Step.ModuleMark := ModuleEvaluationMark;
    Step.RecordMark := ModuleCount;
    Step.EvaluationMark := ModuleEvaluationStartMark;
    { the memory limit from the first step on: what a step keeps alive stays counted while the entry runs }
    if FMaxMemory > 0 then HeapCeiling := FMaxMemory else HeapCeiling := DefaultHeapCeiling;
    NurseryFitCeiling;
    LimitsArm(FTimeoutMs, FMaxInstructions, False, FInstructionBudget);
    SetMaxFrames(FMaxFrames);
    { the decisions a step's code makes reach the audit log, located where it made them, as an entry's do }
    Step.AuditHook := AuditHook;
    if Assigned(FAuditSink) then AuditHook := AuditFromScript;
  end;
  if Loads then
  begin
    Step.Rules := BeginSetUpLoads;
    Step.Sources := JSModuleSourcesEnabled;
    SetJSModuleSources(FJSModuleSources);
  end;
  Inc(FSetUpDepth);
end;

procedure TGocciaEngine.EndSetUpStep(var Step: TGocciaSetUpStep; const Path: UnicodeString; var Ok: Boolean;
  var Err: UnicodeString);
var Spent: UnicodeString;
begin
  Dec(FSetUpDepth);
  if Step.Loads then
  begin
    SetHostLoadRules(Step.Rules);
    SetJSModuleSources(Step.Sources);
  end;
  { a step under the limits in force leaves their record to the step or run that armed them: what it marked, a data
    parse the memory limit refused that its caller handled, goes with it }
  if not Step.Armed then
  begin
    TakeDataRefused;
    if LimitAbortKind = 0 then TakeAbortedSetUpFile;
    Exit;
  end;
  { the host's own parse of a data file that the memory limit refused (a --global value then falls back to its text,
    which the step does not let stand), or a refusal still waiting for a back edge or call when the step's code is
    done: no script can catch either any more, and disarming would drop the second, so the step ends as the spent
    limit does }
  if TakeDataRefused or MemoryRefusalOutstanding then EndOnMemoryRefusal;
  case LimitAbortKind of
    1: FSetupAborted := gaTimeout;
    2: FSetupAborted := gaInstructionLimit;
    3: FSetupAborted := gaMemoryLimit;
    4: FSetupAborted := gaHostAbort;
  end;
  if FSetupAborted <> gaNone then
  begin
    Ok := False;
    Err := AbortErrorMessage;
    { the file that spent it: a config's manifest, else the file the step was given }
    Spent := TakeAbortedSetUpFile;
    if Spent = '' then Spent := Path;
    { by its full path, as a module's error names it (a report shows it relative under --hide-paths) }
    if Spent <> '' then FSetupAbortFile := UnicodeString(ExpandFileName(UTF8Encode(Spent)));
  end;
  { each step runs whatever the one before it did (the discard calls the embedder's own Discard, which may raise) }
  try
    { the work a step that a limit stopped left goes with it; one that loads leaves its jobs to the entry }
    if Step.Loads and ((FSetupAborted <> gaNone) or (Step.DiscardOnError and not Ok)) then
      DiscardFailedRunWork(Step.WeakMark, Step.ModuleMark, VUndefined, Err, False);
  finally
    try
      { what the abort cut short loads again when the host sets up again, as a run's modules do (ADR 0242) }
      if FSetupAborted <> gaNone then SupersedeAbortedModules(Step.RecordMark, Step.EvaluationMark);
    finally
      AuditHook := Step.AuditHook;
      SetMaxFrames(0);
      LimitsDisarm;
    end;
  end;
end;

function TGocciaEngine.ModuleLoaded(const Path: UnicodeString): Boolean;
begin
  Result := ModuleSourcePath(Path) <> '';
end;

function TGocciaEngine.ModuleSourcePath(const Path: UnicodeString): UnicodeString;
begin
  Result := ModuleSourcePathSince(Path, FModuleMark);
end;

function TGocciaEngine.Memory: TGocciaMemoryStats;
begin
  Result.LiveBytes := HeapUsedBytes;
  Result.PeakLiveBytes := HeapPeakBytes;
  Result.AllocatedBytes := HeapAllocatedBytes;
  if FMaxMemory > 0 then Result.LimitBytes := FMaxMemory else Result.LimitBytes := DefaultHeapCeiling;
  Result.Collections := GCMinorCount + GCMajorCount - FSetUpCollections;
end;

function TGocciaEngine.Audit(Kind: TGocciaCapabilityKind; Allow: Boolean; const Subject, Reason: string): Boolean;
var Event: TGocciaCapabilityAuditEvent; Src: UnicodeString; Line, Col: Integer; Found: Boolean;
begin
  if not Assigned(FAuditSink) then Exit(True);
  Event := Default(TGocciaCapabilityAuditEvent);
  Event.Kind := Kind;
  if Allow then Event.Decision := gcdAllow else Event.Decision := gcdDeny;
  Event.Subject := Subject;
  Event.Reason := Reason;
  { a static import's declaration while its module links, else the running script's call site; the entry's file
    reads as the host named it }
  Found := AuditSiteOverride(Src, Line, Col) or ImportSiteNow(Src, Line, Col) or CallSiteNow(Src, Line, Col);
  if Found and (Src = ExpandFileName(FRunFile)) then Src := FRunFile;
  if Found then
  begin
    Event.Source.FilePath := Src;
    Event.Source.Line := Line;
    Event.Source.Column := Col;
  end
  else
    Event.Source.FilePath := FRunFile;
  try
    FAuditSink(Event);
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      { the first cause that ended the run stays its cause: a late audit while a stop's work is discarded does not
        turn the stop into an audit failure }
      if LimitAbortKind = 0 then FAuditDeliveryFailed := True;
      Exit(HostAbort('capability audit delivery failed: ' + E.Message));
    end;
  end;
  Result := True;
end;

function TGocciaEngine.AuditFromScript(Kind: TAuditKind; Allow: Boolean; const Subject, Reason: UnicodeString): Boolean;
const
  Kinds: array[TAuditKind] of TGocciaCapabilityKind = (gckFunctionConstructor, gckShadowRealm, gckEval, gckFFIOpen,
    gckNetFetch, gckNetDispatch);
begin
  Result := Audit(Kinds[Kind], Allow, Subject, Reason);
end;

function TGocciaEngine.DescribeHostError(var R: TGocciaRunResult): Boolean;
var V: TValue; LoadFailed: TModuleLoadFailure;
begin
  R := Default(TGocciaRunResult);
  V := TakeHostError;
  if V = VUndefined then Exit(False);
  PushRoot(V);
  R.ErrorMessage := ThrownText(RootAt(TempTop - 1));
  { a module that did not load, such as a globals module that does not parse, is located as a run's failed import is }
  if not DescribeThrown(RootAt(TempTop - 1), R) and DescribeLoadFailure(RootAt(TempTop - 1), LoadFailed) then
    LocateLoadFailure(LoadFailed, '', '', R);
  PopRoots(1);
  Pending := VUndefined;
  Result := True;
end;

procedure TGocciaEngine.BeginGuestLoads;
begin
  SetGuestLoads(True);
end;

procedure TGocciaEngine.GuestScope(const Dir: string);
begin
  SetGuestScope(Dir);
end;

procedure TGocciaEngine.EndGuestLoads;
begin
  SetGuestScope('');
  SetGuestLoads(False);
end;

function TGocciaEngine.GuestReadAllowed(const Path: UnicodeString; var Err: UnicodeString): Boolean;
begin
  Result := Goccia.HostAPI.GuestReadAllowed(Path, Err);
end;

function TGocciaEngine.AuditRead(Allow: Boolean; const Subject, Reason: string): Boolean;
begin
  Result := Audit(gckReadFile, Allow, Subject, Reason);
end;

procedure TGocciaEngine.SetOnModuleWarning(const Value: TGocciaModuleWarningEvent);
begin
  FOnModuleWarning := Value;
  ModuleWarningHook := Value;
end;

procedure TGocciaEngine.SetNativeStackReserve(Value: PtrUInt);
begin
  FNativeStackReserve := Value;
  Goccia.VM.SetNativeStackReserve(Value);
end;

{ the thread's engine and the host's state around it freed (Destroy's, and an engine image's capture teardown) }
procedure HostEngineDone;
begin
  ModuleWarningHook := nil;
  SetModuleCache(nil, nil);
  SetModuleContentCheck(nil);
  SetArtifactCheck(nil);
  SetProviderGraphCheck(nil);
  SetReadPolicy(False, TGocciaCapabilities.None, '', nil);
  SetModuleLoadingUnsupported(False);
  CompileCoverage := False;
  CoverageOn := False;
  AuditHook := nil;
  HostRandom := nil;
  HostClock := nil;
  TimeZoneOverride := '';
  { a clock the script mocked (fake timers, a set system time) is not the thread's next engine's }
  SetClockOverride(NaN, NaN);
  LimitsDisarm;
  SetMaxFrames(0);
  HostModulesDone;
  FetchDone;
  FFIDone;
  SnapshotDone;
  HeapObserving := False;
  EngineDone;
end;

destructor TGocciaEngine.Destroy;
begin
  {$IFDEF GOCCIA_FAULT_INJECTION}
  InjectFaultAt('engine-free');
  {$ENDIF}
  HostEngineDone;
  { the reserve is this engine's: what else the thread runs, such as a parser, has the stack to itself again }
  if FNativeStackReserve <> 0 then NativeStackReserve := 0;
  inherited Destroy;
end;

{ an entry's module key: a host file's absolute path, or a sandbox path as it is (the sandbox's paths are its own,
  rooted at /: ExpandFileName would make /entry.mjs C:\entry.mjs on Windows, and its imports would resolve there) }
function EntryKeyOf(const FileName: string): UnicodeString;
begin
  if SandboxActive then Result := UnicodeString(FileName)
  else Result := UnicodeString(ExpandFileName(FileName));
end;

function DiscoverProjectRoot(const EntryFileName: string): string;
const
  NAMES: array[0..2] of string = ('goccia.json', 'goccia.json5', 'goccia.toml');
var EntryDirectory, Directory, Parent: string; I: Integer;
begin
  EntryDirectory := ExcludeTrailingPathDelimiter(ExtractFilePath(ExpandFileName(EntryFileName)));
  if EntryDirectory = '' then EntryDirectory := HostCurrentDirectory;
  Directory := EntryDirectory;
  while Directory <> '' do
  begin
    for I := Low(NAMES) to High(NAMES) do
      if FileExists(IncludeTrailingPathDelimiter(Directory) + NAMES[I]) then
        Exit(CanonicalCapabilityPath(Directory));
    Parent := ExtractFileDir(Directory);
    if (Parent = '') or (Parent = Directory) then Break;
    Directory := Parent;
  end;
  Result := CanonicalCapabilityPath(EntryDirectory);
end;

function TGocciaEngine.ForkRandom: IGocciaHostRandom;
begin
  if Length(FRandoms) = 0 then Exit(nil);
  Inc(FRandomForks);
  Result := FRandoms[0].Fork(FRandomForks);
end;

{ the host's globals for these settings (InstallHost's, and an engine image's capture) }
function InstallHostFor(const S: TGocciaHostSettings; var Err: UnicodeString): Boolean;
begin
  SetModuleLoadingUnsupported(S.Bare);
  Result := InstallHostGlobals(S.Profile.ShadowRealm, S.TestMode, S.ConfigJson, Err, S.ExposeTimers, S.Bare,
    not S.Profile.Restricted or S.Profile.AnnexB);
end;

{ what follows the host's globals: the built-in JSON.stringify taken, the set-up's leftovers cleared, and what it
  made old }
procedure FinishHostInstall;
var J: TValue;
begin
  if FirstInEngine(StringifyRootedGen) then AddRoot(@StringifyFn);
  StringifyFn := VUndefined;
  if GetV(GlobalObj, AtomOf('JSON'), J) and IsObject(J) and GetV(J, AtomOf('stringify'), J) and IsCallable(J) then
    StringifyFn := J;
  Pending := VUndefined;
  { RegExp.$1, input and the others as before any match: the preludes' own matches are not the script's }
  RegExpLegacyReset;
  { the host's globals and preludes (URL, fetch, the <goccia:test> captures) old before the script runs, as
    InitIntrinsics leaves the engine's intrinsics; the testing API a runner installs after this is young }
  CollectMinor;
end;

{ the engine's own share of the install: Math.random's seed or the deterministic profile's stream, fetch's policy,
  the inspect depth and the stack path root; the clocks too unless they are in place (a clone's image has them) }
procedure TGocciaEngine.ApplyEngineSettings(Clocks: Boolean);
begin
  if FDeterministic then
  begin
    { before the host's globals: performance.timeOrigin is the clock when they install }
    if Clocks then UseDeterministicClocks;
    SetLength(FRandoms, 1);
    if FRandomRoot <> nil then FRandoms[0] := FRandomRoot
    else FRandoms[0] := TGocciaSeededHostRandom.Create(TGocciaHostEnvironment.DeterministicSeed);
    FRandomForks := 0;
    HostRandom := NextRandom;
  end
  else
    { the count of the seeds this process made keeps two engines seeded in the same nanosecond apart }
    SeedMathRandom(FreshRandomSeed(QWord(PtrUInt(Self)), QWord(LongWord(InterLockedIncrement(MathRandomSeedCount)))));
  { fetch() judges destinations by the capability set (none without one) }
  SetFetchPolicy(FCapabilities, FFetchMaxResponseBytes, FFetchTransport);
  SetInspectDepth(FInspectDepth);
  SetStackPathRoot(FDiagnosticPathRoot);
  SetModuleLoadingUnsupported(FBare);
end;

function TGocciaEngine.HostSettings: TGocciaHostSettings;
begin
  Result.Profile := FProfile;
  Result.ConfigJson := FConfigJson;
  Result.ExposeTimers := FExposeTimers;
  Result.TestMode := FTestMode;
  Result.Bare := FBare;
  Result.Deterministic := FDeterministic;
  Result.Sandbox := SandboxActive;
end;

function TGocciaEngine.InstallHost(var Err: UnicodeString): Boolean;
begin
  ApplyEngineSettings(True);
  Result := InstallHostFor(HostSettings, Err);
  if Result and FCapabilities.Grants(gcFFI) then Result := InstallFFI(FCapabilities, Err);
  FHostReady := Result;
  if not Result then Exit;
  FinishHostInstall;
  Inc(FSetUpCollections);
end;

function TGocciaEngine.FinishClonedHost(var Err: UnicodeString): Boolean;
begin
  FClonePending := False;
  if not SameHostSettings(HostSettings, FTemplate.Settings) then
  begin
    { a setting the template fixes changed after NewEngine: the engine is built with the engine's own instead. A
      deterministic template's clocks go with its engine (EngineInit) and its time zone here, as its host's teardown
      takes them (HostEngineDone); the engine's own settings set them again when they ask for them. The rest of that
      teardown would take what the caller has set up since NewEngine (its modules, providers and hooks), so it stays }
    if FTemplate.Settings.Deterministic then TimeZoneOverride := '';
    EngineDone;
    EngineInit;
    if FNativeStackReserve <> 0 then NativeStackReserve := FNativeStackReserve;
    InstallImportSettings;
    FCloned := False;
    FHostReady := False;
    FSetUpCollections := GCMinorCount + GCMajorCount;
    Exit(InstallHost(Err));
  end;
  ApplyEngineSettings(False);
  Result := True;
  if FCapabilities.Grants(gcFFI) then Result := InstallFFI(FCapabilities, Err);
  FHostReady := Result;
end;

{ the host prepared for a load of its own before the run, under the script's language profile (a module it evaluates
  is compiled as the script's code is, its errors with stacks) }
function TGocciaEngine.HostReady(var Err: UnicodeString): Boolean;
begin
  Result := PrepareHost(Err);
  if Result then
  begin
    SetActiveProfile(FProfile);
    SetStackPathRoot(FDiagnosticPathRoot);
  end;
end;

function TGocciaEngine.PrepareHost(var Err: UnicodeString): Boolean;
var WasBlocked: Boolean;
begin
  if FHostReady and not FClonePending then Exit(True);
  WasBlocked := BeginJitSetup;
  try
    if FClonePending then Exit(FinishClonedHost(Err));
    Result := InstallHost(Err);
  finally
    EndJitSetup(WasBlocked);
  end;
end;

function TGocciaEngine.ImportsWaiting: Boolean;
begin
  Result := FHostReady and Goccia.Modules.ImportsWaiting;
end;

procedure TGocciaEngine.ResumeImports;
begin
  if FHostReady then ResumeWaitingImports;
end;

function TGocciaEngine.PreloadModule(const Specifier: UnicodeString): TValue;
begin
  if not FHostReady then Exit(VUndefined);
  Result := Goccia.Modules.PreloadModule(Specifier);
end;

procedure TGocciaEngine.SetHostWork(Work: TGocciaEmbedderWork);
begin
  SetEmbedderWork(Work);
end;

function TGocciaEngine.InjectDataGlobals(const Text, Ext, Path: UnicodeString; var Err: UnicodeString): Boolean;
var Step: TGocciaSetUpStep;
begin
  TakeHostError;
  if not HostReady(Err) then Exit(False);
  Result := False;
  BeginSetUpStep(Step, False, False);
  try
    Result := Goccia.HostAPI.InjectDataGlobals(Text, Ext, Path, Err);
  finally
    EndSetUpStep(Step, Path, Result, Err);
  end;
end;

function TGocciaEngine.InjectInlineGlobal(const Name, ValueText: UnicodeString; var Err: UnicodeString): Boolean;
var Step: TGocciaSetUpStep;
begin
  TakeHostError;
  if not HostReady(Err) then Exit(False);
  Result := False;
  BeginSetUpStep(Step, False, False);
  try
    Result := Goccia.HostAPI.InjectInlineGlobal(Name, ValueText, Err);
  finally
    EndSetUpStep(Step, '', Result, Err);
  end;
end;

function TGocciaEngine.DefineConfigVirtualModules(const ConfigPath: UnicodeString; var Err: UnicodeString): Boolean;
begin
  Result := DefineConfigVirtualModulesFrom(ConfigPath, False, '', Err);
end;

function TGocciaEngine.DefineConfigVirtualModulesFromBytes(const ConfigPath: UnicodeString;
  const Bytes: RawByteString; var Err: UnicodeString): Boolean;
begin
  Result := DefineConfigVirtualModulesFrom(ConfigPath, True, Bytes, Err);
end;

function TGocciaEngine.DefineConfigVirtualModulesFrom(const ConfigPath: UnicodeString; Held: Boolean;
  const Bytes: RawByteString; var Err: UnicodeString): Boolean;
var Step: TGocciaSetUpStep;
begin
  TakeHostError;
  if not HostReady(Err) then Exit(False);
  Result := False;
  BeginSetUpStep(Step, True, False);
  try
    if Held then
      Result := Goccia.HostAPI.DefineConfigVirtualModulesFromBytes(ConfigPath, Bytes, Err)
    else
      Result := Goccia.HostAPI.DefineConfigVirtualModules(ConfigPath, Err);
  finally
    EndSetUpStep(Step, ConfigPath, Result, Err);
  end;
end;

function TGocciaEngine.DefineManifestVirtualModules(const ManifestPath: UnicodeString; var Err: UnicodeString): Boolean;
var Step: TGocciaSetUpStep;
begin
  TakeHostError;
  if not HostReady(Err) then Exit(False);
  Result := False;
  BeginSetUpStep(Step, False, False);
  try
    Result := Goccia.HostAPI.DefineManifestVirtualModules(ManifestPath, Err);
  finally
    EndSetUpStep(Step, ManifestPath, Result, Err);
  end;
end;

function TGocciaEngine.DefineInlineVirtualModule(const Definition, Base: UnicodeString; var Err: UnicodeString): Boolean;
var Step: TGocciaSetUpStep;
begin
  TakeHostError;
  if not HostReady(Err) then Exit(False);
  Result := False;
  BeginSetUpStep(Step, False, False);
  try
    Result := Goccia.HostAPI.DefineInlineVirtualModule(Definition, Base, Err);
  finally
    EndSetUpStep(Step, '', Result, Err);
  end;
end;

{ an entry asked for while the engine runs one (from a host callback: a native function, a module provider): the
  run's frames, limits and per-run state are the outer entry's and cannot be shared, so it is refused before anything
  changes }
function EntryRefused(const Name: UnicodeString): UnicodeString;
begin
  Result := Name + ' cannot be called while the engine runs an entry';
end;

procedure ReportEntryRefused(var R: TGocciaRunResult; const Name: UnicodeString);
begin
  R := Default(TGocciaRunResult);
  R.ErrorMessage := EntryRefused(Name);
end;

function TGocciaEngine.InjectModuleGlobals(const Path: UnicodeString; var Err: UnicodeString): Boolean;
var Step: TGocciaSetUpStep;
begin
  TakeHostError;
  { setup arms the engine's limits for the globals module and disarms them after: inside an entry (a host callback,
    such as a module provider) that would take the entry's own limits away, so it is refused before anything changes }
  if FEntryDepth > 0 then
  begin
    Err := EntryRefused('InjectModuleGlobals');
    Exit(False);
  end;
  if not HostReady(Err) then Exit(False);
  Result := False;
  { a globals module's code runs under the run's limits, as the entry's does; the work one that failed left goes
    with it }
  BeginSetUpStep(Step, True, True);
  try
    Result := Goccia.HostAPI.InjectModuleGlobals(Path, Err);
  finally
    EndSetUpStep(Step, Path, Result, Err);
  end;
end;

function TGocciaEngine.DefineModuleManifestVirtualModules(const Path: UnicodeString; var Err: UnicodeString): Boolean;
var Step: TGocciaSetUpStep;
begin
  TakeHostError;
  if not HostReady(Err) then Exit(False);
  Result := False;
  BeginSetUpStep(Step, True, False);
  try
    Result := Goccia.HostAPI.DefineModuleManifestVirtualModules(Path, Err);
  finally
    EndSetUpStep(Step, Path, Result, Err);
  end;
end;

function TGocciaEngine.CompileArtifact(const FileName: string; const Source: UnicodeString; out Bytes: TBytes;
  var R: TGocciaRunResult): Boolean;
var Kind: Integer; T: PFuncTemplate; IsModule, Unr: Boolean; Err, ErrName: UnicodeString; A: TGocciaArtifact;
begin
  Result := False;
  Bytes := nil;
  R := Default(TGocciaRunResult);
  {$IFDEF GOCCIA_FAULT_INJECTION}
  InjectFaultAt('compile');
  {$ENDIF}
  SetActiveProfile(FProfile);
  SetStackPathRoot(FDiagnosticPathRoot);
  Kind := EntryGoal(FSourceKind, FileName);
  A := Default(TGocciaArtifact);
  T := nil;
  Err := '';
  SetEagerCompile(True);
  SetArtifactCompile(True);
  try
    { a Script or Module keeps its completion value, so a runner can report it whatever its options }
    if not HostCompileEntryArtifact(Source, UnicodeString(FileName), Kind, T, A.Info, IsModule, Err, ErrName) then
    begin
      R.ErrorName := ErrName;
      R.ErrorLine := ParseErrorLine;
      R.ErrorColumn := ParseErrorColumn;
      R.ErrorSuggestion := ParseErrorSuggestion;
      R.ErrorText := Err;
      R.ErrorMessage := Err;
      R.ErrorIsError := True;
      R.ErrorFile := UnicodeString(FileName);
      Exit;
    end;
    if not IsModule then A.ScriptImports := ScriptImportSource;
    R.Compiled := True;
    R.IsModule := IsModule;
    A.SourcePath := UnicodeString(FileName);
    A.Profile := CurrentArtifactProfile(IsModule, FJSModuleSources, Unr);
    A.Unrestricted := Unr;
    A.Top := T;
    try
      Bytes := SaveArtifact(A);
      Result := True;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        R.ErrorName := 'Error';
        R.ErrorText := UnicodeString(E.Message);
        R.ErrorMessage := R.ErrorText;
        R.ErrorIsError := True;
        R.ErrorFile := UnicodeString(FileName);
      end;
    end;
  finally
    SetEagerCompile(False);
    SetArtifactCompile(False);
    A.Info.Free;
  end;
end;

function TGocciaEngine.CheckArtifact(const A: TGocciaArtifact; var Err: UnicodeString): Boolean;
var P: TGocciaCompileProfile; Unr: Boolean;
begin
  SetActiveProfile(FProfile);
  SetStackPathRoot(FDiagnosticPathRoot);
  P := CurrentArtifactProfile(A.Profile.SourceType = bstModule, FJSModuleSources, Unr);
  Result := P.Matches(A.Profile) and (Unr = A.Unrestricted);
  if not Result then Err := 'Bytecode compile profile does not match the engine';
end;

function TGocciaEngine.LoadEntryArtifact(const FileName: string; var T: PFuncTemplate; var EntryKey: UnicodeString;
  var R: TGocciaRunResult): Boolean;
var Src, Err: UnicodeString; A: TGocciaArtifact;
  procedure Failed(const Msg: UnicodeString);
  begin
    R.ErrorName := 'Error';
    R.ErrorText := Msg;
    R.ErrorMessage := Msg;
    R.ErrorIsError := True;
    R.ErrorFile := UnicodeString(FileName);
  end;
begin
  Result := False;
  Err := '';
  if not ArtifactSourcePath(PByte(FArtifactBytes), Length(FArtifactBytes), Src, Err) then
  begin
    Failed(Err);
    Exit;
  end;
  EntryKey := ArtifactModulePath(EntryKeyOf(FileName), Src);
  { the goal: the recorded one, unless the host names one }
  if PByte(FArtifactBytes) = nil then Exit;
  if not LoadArtifact(PByte(FArtifactBytes), Length(FArtifactBytes), EntryKey, 0, A, Err) then
  begin
    Failed(Err);
    Exit;
  end;
  if ((FSourceKind = gskScript) and (A.Profile.SourceType <> bstScript)) or
     ((FSourceKind = gskModule) and (A.Profile.SourceType <> bstModule)) then
  begin
    A.Info.Free;
    Failed('Bytecode compile profile does not match the requested source type');
    Exit;
  end;
  if not CheckArtifact(A, Err) then
  begin
    A.Info.Free;
    Failed(Err);
    Exit;
  end;
  R.IsModule := A.Info <> nil;
  if R.IsModule then
  begin
    { the module loads again under its record (Goccia.Modules LoadArtifactRecord, with its own module id); this
      read only settled the goal and the checks }
    A.Info.Free;
    SetProvidedArtifact(EntryKey, EntryKeyOf(FileName), FArtifactBytes);
  end
  else
  begin
    T := A.Top;
    ScriptImportSource := A.ScriptImports;
  end;
  Result := True;
end;

function TGocciaEngine.RunArtifact(const FileName: string; const Bytes: RawByteString): TGocciaRunResult;
begin
  { refused before the artifact fields change: they are the outer entry's }
  if FEntryDepth > 0 then
  begin
    ReportEntryRefused(Result, 'RunArtifact');
    Exit;
  end;
  FArtifactEntry := True;
  FArtifactBytes := Bytes;
  try
    Result := Run(FileName, '');
  finally
    FArtifactEntry := False;
    FArtifactBytes := '';
    SetProvidedArtifact('', '', '');
  end;
end;

function TGocciaEngine.CaptureAbortHandle: IGocciaAbortHandle;
begin
  FNextRunAbort := NewRunAbortSignal;
  Result := FNextRunAbort;
end;

{ a run the host cancelled through its abort handle, reported the same whenever the request was observed }
procedure ReportHostCancellation(var R: TGocciaRunResult);
begin
  R.Ok := False;
  R.Aborted := gaHostAbort;
  R.ErrorIsError := True;
  R.ErrorName := 'Error';
  R.ErrorText := SHostRunCancelled;
  R.ErrorMessage := R.ErrorText;
  R.ErrorFile := '';
  R.ErrorLine := 0;
  R.ErrorColumn := 0;
  R.ErrorSuggestion := '';
  R.ErrorResolvedPath := '';
  R.HasResult := False;
  R.ResultText := '';
end;

function TGocciaEngine.Run(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
begin
  if FEntryDepth > 0 then
  begin
    ReportEntryRefused(Result, 'Run');
    Exit;
  end;
  Inc(FEntryDepth);
  try
    Result := RunEntered(FileName, Source);
  finally
    Dec(FEntryDepth);
  end;
end;

function TGocciaEngine.RunTests(var Json, Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
begin
  FLateError := '';
  if FEntryDepth > 0 then
  begin
    Json := '';
    Aborted := gaNone;
    Err := EntryRefused('RunTests');
    Exit(False);
  end;
  Inc(FEntryDepth);
  try
    Result := RunTestsEntered(Json, Err, Aborted);
  finally
    Dec(FEntryDepth);
  end;
end;

function TGocciaEngine.RunBenchmarks(Deterministic: Boolean; out Entries: TGocciaBenchEntries; out Total: Integer;
  out DurationNanoseconds: Int64; var Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
begin
  if FEntryDepth > 0 then
  begin
    Entries := nil;
    Total := 0;
    DurationNanoseconds := 0;
    Aborted := gaNone;
    Err := EntryRefused('RunBenchmarks');
    Exit(False);
  end;
  Inc(FEntryDepth);
  try
    Result := RunBenchmarksEntered(Deterministic, Entries, Total, DurationNanoseconds, Err, Aborted);
  finally
    Dec(FEntryDepth);
  end;
end;

function TGocciaEngine.RunEntered(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
var Signal: IRunAbortSignal; Requested, Started: Boolean; Err: UnicodeString; WeakMark: Int64;
begin
  { a run that never starts (a request before it, a host that cannot be set up) has had no audit failure either }
  FAuditDeliveryFailed := False;
  Signal := FNextRunAbort;
  if Signal = nil then
  begin
    Result := RunEntry(FileName, Source);
    { an audit that failed while a script error's work was discarded did not end the run }
    if Result.Aborted <> gaHostAbort then FAuditDeliveryFailed := False;
    Exit;
  end;
  FNextRunAbort := nil;
  { the engine's own setup runs before the handle binds: a request cannot leave the host half installed, and takes
    effect when the run starts (RunEntry reports a setup that failed) }
  Err := '';
  if not PrepareHost(Err) then
  begin
    { a setup that failed is the run's failure, reported as RunEntry reports it, with the handle never bound }
    Result := Default(TGocciaRunResult);
    Result.ErrorMessage := Err;
    DiscardEmbedderWork;
    ReportSharedCount(Result);
    Exit;
  end;
  WeakMark := WeakCleanupMark;
  Started := False;
  BeginRunAbort(Signal);
  try
    if not RunAbortRequested then
    begin
      Started := True;
      Result := RunEntry(FileName, Source);
    end
    else
    begin
      { a run cancelled before it started: nothing ran, and a shared budget's count is the job's so far }
      Result := Default(TGocciaRunResult);
      ReportSharedCount(Result);
    end;
  finally
    Requested := EndRunAbort;
  end;
  if Requested and (Result.Aborted = gaNone) then
  begin
    { a request that came after the run's own last check: the run is reported cancelled, so what it left (a job a
      throwing entry queued, a timer) is discarded as after any abort, not run by the next entry, and the module
      evaluations it left unfinished load again, as a cancellation's do. A run cancelled before it started made
      nothing, and what earlier runs left stays. }
    if Started then
    begin
      { under the cancellation, as an abort the run observed is discarded: an audit or a ceiling the discard reports
        does not replace it }
      HoldHostCancellation;
      try
        DiscardFailedRunWork(WeakMark, FModuleEvaluationMark, VUndefined, SHostRunCancelled, False);
        SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
      finally
        LimitsDisarm;
      end;
    end;
    ReportHostCancellation(Result);
  end;
  { an audit that failed while a script error's work was discarded did not end the run }
  if Result.Aborted <> gaHostAbort then FAuditDeliveryFailed := False;
end;

function TGocciaEngine.RunEntry(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
var Kind, Phase, I, ScriptId: Integer; T: PFuncTemplate;
  Err, EntryKey: UnicodeString; LoadFailed: TModuleLoadFailure;
  S, Thrown, Completion, Imports: TValue; Start: Int64;
  Compiled, HasErrorLocation, FailedToLoad, Finished, Rooted: Boolean; EnvAbort, EnvMark: Integer;
  EnvEvaluationMark: Int64; EnvRules: TLoadRules;
  EnvAbortName, EnvAbortMessage: UnicodeString;
begin
  Result := Default(TGocciaRunResult);
  EntryKey := EntryKeyOf(FileName);
  Err := '';
  if not PrepareHost(Err) then
  begin
    Result.ErrorMessage := Err;
    { work the host source holds from before does not outlive the failed run }
    DiscardEmbedderWork;
    ReportSharedCount(Result);
    Exit;
  end;
  FWeakCleanupMark := WeakCleanupMark;
  FRunModuleMark := ModuleCount;
  FRunEvaluationStartMark := ModuleEvaluationStartMark;
  FModuleEvaluationMark := ModuleEvaluationMark;
  if FMaxMemory > 0 then HeapCeiling := FMaxMemory else HeapCeiling := DefaultHeapCeiling;
  NurseryFitCeiling;
  SetActiveProfile(FProfile);
  SetStackPathRoot(FDiagnosticPathRoot);
  SetConsoleSink(FOnConsole);
  SetJSModuleSources(FJSModuleSources);
  { the root's real path as it is now }
  InstallReadPolicy;
  { coverage: the run's code compiled with a line for every source line, and run through the coverage hook }
  CompileCoverage := FCoverage;
  CoverageOn := FCoverage;
  FRunFile := FileName;
  if Assigned(FAuditSink) then AuditHook := AuditFromScript else AuditHook := nil;
  FSuiteLimitsHeld := False;
  TakeResolveCandidate;
  { the JavaScript host environment, before the entry: a provider that does not load fails the run with its error. The
    read policy judges a config's as the script's reads, not the command line's }
  if FHostEnvironmentGuest then SetGuestLoads(True);
  try
    EnvAbort := 0;
    if (FHostEnvironment <> '') and not FEnvLoaded then
    begin
      { the provider module's code runs under the run's limits, as the entry's does, its frame bound included }
      LimitsArm(FTimeoutMs, FMaxInstructions, False, FInstructionBudget);
      SetMaxFrames(FMaxFrames);
      EnvMark := ModuleCount;
      EnvEvaluationMark := ModuleEvaluationStartMark;
      Compiled := False;
      EnvRules := SetHostLoadRules(lrHostEnvironment);
      try
        Compiled := LoadHostEnvironment;
      finally
        SetHostLoadRules(EnvRules);
        { a refusal still waiting when the provider's code is done: disarming would drop it (EndSetUpStep) }
        if MemoryRefusalOutstanding then EndOnMemoryRefusal;
        EnvAbort := AbortKind;
        { the abort's error, read while the limits are still in force }
        if EnvAbort <> 0 then
        begin
          EnvAbortName := AbortErrorName;
          EnvAbortMessage := AbortErrorMessage;
        end;
        { each step runs whatever the one before it did (the discard calls the embedder's own Discard, which may
          raise) }
        try
          if (EnvAbort <> 0) or not Compiled then
            DiscardFailedRunWork(FWeakCleanupMark, FModuleEvaluationMark, Pending);
        finally
          try
            { an abort is not the provider's own failure, and the provider is the host's setup, not the run's code:
              what the abort cut short loads again on the next run }
            if EnvAbort <> 0 then SupersedeAbortedModules(EnvMark, EnvEvaluationMark);
          finally
            SetMaxFrames(0);
            LimitsDisarm;
          end;
        end;
      end;
    end
    else Compiled := True;
  finally
    SetGuestLoads(False);
  end;
  if not Compiled or (EnvAbort <> 0) then
  begin
    PushRoot(Pending);
    Pending := VUndefined;
    case EnvAbort of
      1: Result.Aborted := gaTimeout;
      2: Result.Aborted := gaInstructionLimit;
      3: Result.Aborted := gaMemoryLimit;
      4: Result.Aborted := gaHostAbort;
    end;
    ReportSharedCount(Result);
    { an abort reports its own error, as the entry's does }
    if EnvAbort <> 0 then
    begin
      Result.ErrorMessage := EnvAbortName + ': ' + EnvAbortMessage;
      Result.ErrorName := EnvAbortName;
      Result.ErrorText := EnvAbortMessage;
      { the provider spent it, not the entry: a report names its file (Goccia.CLI.FileEngine SetupAbortOf) }
      Result.ErrorFile := UnicodeString(ExpandFileName(UTF8Encode(FHostEnvironment)));
    end
    else
    begin
      Result.ErrorMessage := ThrownText(RootAt(TempTop - 1));
      if Result.ErrorMessage = '' then Result.ErrorMessage := 'uncaught exception';
      Pending := VUndefined;
      if not DescribeThrown(RootAt(TempTop - 1), Result) and DescribeLoadFailure(RootAt(TempTop - 1), LoadFailed) then
        LocateLoadFailure(LoadFailed, '', '', Result);
    end;
    { a host environment the abort handle cancelled reads as any cancelled run }
    if (EnvAbort = 4) and (HostAbortMessage = SHostRunCancelled) then ReportHostCancellation(Result);
    PopRoots(1);
    Pending := VUndefined;
    Exit;
  end;
  FModuleMark := ModuleCount;
  SetEntryModuleMark(FModuleMark);
  Kind := EntryGoal(FSourceKind, FileName);
  T := nil;
  { the built-ins a heap snapshot names, as the engine has them before the entry's code }
  if FHeapSnapshots then SnapshotNameBuiltins;
  { the limits count from the moment the entry is handed to the engine: the test runner's mock hoisting, the entry's
    parse and compile, or its bytecode file's load, run under the deadline as its code does, and the parser and the
    compiler look at it as they go (Goccia.NativeLimits CheckCompileLimits). A deadline that passes once the compile
    is done is taken at the first frame the run pushes. One finalization, the finally below, ends the whole armed
    interval however it ends: a compile the limits stopped, an entry that did not compile, a host callback that
    raised, a run that failed or finished. The limits and the root are taken inside it, so whatever raises once
    they are armed still ends there }
  Finished := False;
  Rooted := False;
  try
    LimitsArm(FTimeoutMs, FMaxInstructions, FMeasureInstructions, FInstructionBudget);
    StartRunTimers;
    { the completion value, rooted through the event loop; the value a failed run threw, kept there for the
      discard }
    PushRoot(VUndefined);
    Rooted := True;
    Start := GetNanoseconds;
    { an opcode or compile profile compiles the entry as it would be compiled to keep its value, whatever the
      report's form, so the code it counts does not depend on --output or --print }
    if FArtifactEntry then
    begin
      ScriptImportSource := '';
      Compiled := LoadEntryArtifact(FileName, T, EntryKey, Result);
    end
    else
      Compiled := RunHoistedMocks(FileName) and HostCompileEntry(Source, UnicodeString(FileName), Kind, T,
        Result.IsModule, Err, (FResultForm <> grfNone) or FProfileOpcodes or (TGocciaCompileProfiler.Instance <> nil),
        ProvidedEntryName(EntryKey, UnicodeString(FileName)));
    Result.CompileNanoseconds := GetNanoseconds - Start;
    if not Compiled then
    begin
      if AbortKind <> 0 then
      begin
        { the run's limits stopped the compile: the run reports the abort as one met while running does, and
          nothing of the entry ran }
        Result.ErrorMessage := AbortErrorName + ': ' + AbortErrorMessage;
        Result.ErrorName := AbortErrorName;
        Result.ErrorText := AbortErrorMessage;
        case AbortKind of
          1: Result.Aborted := gaTimeout;
          2: Result.Aborted := gaInstructionLimit;
          3: Result.Aborted := gaMemoryLimit;
          4: Result.Aborted := gaHostAbort;
        end;
        Result.HasInstructionCount := ReadInstructionCount(Result.InstructionCount);
        if (AbortKind = 4) and (HostAbortMessage = SHostRunCancelled) then ReportHostCancellation(Result);
      end
      else if not FArtifactEntry then
      begin
        Result.ErrorMessage := Err;
        Result.ErrorIsError := True;
        Result.ErrorName := ParseErrorName;
        Result.ErrorText := Err;
        Result.ErrorFile := UnicodeString(FileName);
        Result.ErrorLine := ParseErrorLine;
        Result.ErrorColumn := ParseErrorColumn;
        Result.ErrorSuggestion := ParseErrorSuggestion;
      end;
      { a bytecode file that did not load reports what LoadEntryArtifact wrote }
      ReportSharedCount(Result);
      Exit;
    end;
    Result.Compiled := True;
    { a Script's code resolves its imports from its real file, a bytecode file's as a bytecode module would }
    ScriptId := 0;
    if not Result.IsModule then
    begin
      if FArtifactEntry then ScriptId := NewScriptReferrer(EntryKey, EntryKeyOf(FileName))
      else ScriptId := NewScriptReferrer(EntryKey, '');
      MarkScriptTemplates(T, ScriptId);
    end;
    if FHeapSnapshots then
      if Result.IsModule then SnapshotSetEntry(UnicodeString(FileName), Source, Kind)
      else SnapshotNoteEntry(T, UnicodeString(FileName), Source, Kind);
    if Assigned(FOnWarning) then
      for I := 0 to EntryWarningCount - 1 do
        FOnWarning(EntryWarningMessages[I], EntryWarningSuggestions[I], EntryWarningLines[I], EntryWarningColumns[I]);
    SetMaxFrames(FMaxFrames);
    if FProfileOpcodes or FProfileFunctions then ProfileStart(FProfileOpcodes, FProfileFunctions);
    Start := GetNanoseconds;
    if Result.IsModule then
    begin
      Phase := 0;
      { the entry's source as given (stdin has no file to read), compiled to keep its last value when reported }
      if not FArtifactEntry then SetProvidedSource(EntryKey, Source, UnicodeString(FileName))
      else SetProvidedSource(EntryKey, '');
      SetEntryCompletionWanted((FResultForm <> grfNone) or FProfileOpcodes or (TGocciaCompileProfiler.Instance <> nil));
      { the path the entry module compiles under, whose warnings HostCompileEntry already reported }
      if not FArtifactEntry then ModuleWarningEntry := ProvidedEntryName(EntryKey, UnicodeString(FileName))
      else ModuleWarningEntry := EntryKey;
      try
        Result.Ok := RunModuleFile(EntryKey, Phase) and RunEventLoop;
      finally
        ModuleWarningEntry := '';
      end;
      Completion := EntryCompletion;
      PopRoots(1);
      PushRoot(Completion);
      SetEntryCompletionWanted(False);
    end
    else
    begin
      Completion := VUndefined;
      Result.Ok := True;
      { an explicit Script's imports: their graph linked and evaluated first, then bound as its globals }
      if ScriptImportSource <> '' then
      begin
        Result.Ok := StartScriptImports(EntryKey, ScriptId, ScriptImportSource, Imports);
        if Result.Ok then
        begin
          PushRoot(Imports);
          if PromiseStatus(Imports, Completion) = 0 then Result.Ok := RunEventLoop;
          Result.Ok := Result.Ok and FinishScriptImports(EntryKey, RootAt(TempTop - 1));
          PopRoots(1);
        end;
        Completion := VUndefined;
      end;
      if Result.Ok then Result.Ok := RunScriptRes(T, Completion);
      { nothing allocates between the run's return and the push }
      PopRoots(1);
      PushRoot(Completion);
      Result.Ok := Result.Ok and RunEventLoop;
    end;
    if Result.Ok and FFailOnUnhandledRejection and TakeUnhandledRejection(Thrown) then
    begin
      Pending := Thrown;
      Result.Ok := False;
    end;
    { what a run left rejected goes with it, reported or not: a later run on this engine (a REPL's next input) is
      not blamed for it }
    if FFailOnUnhandledRejection then DiscardRejections;
    { an entry module still waiting once nothing is left to settle it failed (GocciaScript's await of a promise
      that never settles); a rejection nothing handled comes first }
    if Result.Ok and Result.IsModule and EntryEvaluationPending then
    begin
      Pending := MakeError(TypeErrorProto, 'await: Promise did not settle');
      Result.Ok := False;
    end;
    if Result.Ok and (FResultForm <> grfNone) then
    begin
      Result.Ok := ResultText(FResultForm, Result.ResultText);
      Result.HasResult := Result.Ok;
    end;
    Result.ExecuteNanoseconds := GetNanoseconds - Start;
    if (AbortKind = 0) and RunAbortRequested then AbortInterrupted;
    { a cancelled run has no completion value, whenever the request came }
    if AbortKind = 4 then
    begin
      Result.HasResult := False;
      Result.ResultText := '';
    end;
    if not Result.Ok or (AbortKind <> 0) then
    begin
      Result.Ok := False;
      Thrown := Pending;
      PushRoot(Thrown);
      { an abort reports its own error: a job that met the limit may have taken the one it threw (its reaction
        rejects with it), leaving nothing pending }
      if AbortKind <> 0 then Result.ErrorMessage := AbortErrorName + ': ' + AbortErrorMessage
      else Result.ErrorMessage := ThrownText(RootAt(TempTop - 1));
      if Result.ErrorMessage = '' then Result.ErrorMessage := 'uncaught exception';
      Pending := VUndefined;
      { the limits stay armed until the finally: a spent one refuses every call, so its error is not inspected }
      HasErrorLocation := (AbortKind = 0) and DescribeThrown(RootAt(TempTop - 1), Result);
      { a module load failure's error carries its record, so another error is never located at it }
      FailedToLoad := DescribeLoadFailure(RootAt(TempTop - 1), LoadFailed);
      { the value the run failed with, kept in the completion's root for the finally's discard }
      TempRoots[TempTop - 2] := RootAt(TempTop - 1);
      PopRoots(1);
      Pending := VUndefined;
      if not HasErrorLocation and FailedToLoad then
        LocateLoadFailure(LoadFailed, EntryKey, UnicodeString(FileName), Result);
    end;
    Result.HasInstructionCount := ReadInstructionCount(Result.InstructionCount);
    case AbortKind of
      1: Result.Aborted := gaTimeout;
      2: Result.Aborted := gaInstructionLimit;
      3: Result.Aborted := gaMemoryLimit;
      4: Result.Aborted := gaHostAbort;
    end;
    if AbortKind <> 0 then
    begin
      Result.ErrorName := AbortErrorName;
      Result.ErrorText := AbortErrorMessage;
      { the abort handle's cancellation reads the same however it was observed; a capability audit's keeps its
        own message (the abort records which came first) }
      if (AbortKind = 4) and (HostAbortMessage = SHostRunCancelled) then ReportHostCancellation(Result);
    end;
    Finished := True;
  finally
    { each step runs whatever the one before it did: the discard calls the embedder's own HasPending and Discard,
      which may raise, and the steps after it (the abort's modules, the hooks, the root, the limits) still run; the
      exception goes on to the embedder once they have }
    try
      { a run that failed or aborted takes the work it left pending with it, work the host queued before it and work
        its host environment started included: the engine's next run is not blamed for it, and an aborted script
        never runs again. So does an entry that did not compile, or that the limits stopped while it compiled }
      if (AbortKind <> 0) or not Result.Ok then
        if Rooted then DiscardFailedRunWork(FWeakCleanupMark, FModuleEvaluationMark, RootAt(TempTop - 1))
        else DiscardFailedRunWork(FWeakCleanupMark, FModuleEvaluationMark, VUndefined);
    finally
      try
        { the module evaluations an abort of any kind cut short load again on a later run (ADR 0242), finished ones
          stay; a run that failed on its own throw leaves its error in them (DiscardFailedRunWork), as ECMA-262 does.
          It reads the abort, which LimitsDisarm clears }
        if AbortKind <> 0 then SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
      finally
        ProfileStop;
        SetProvidedSource('', '');
        ClearParsedEntryModule;
        if Rooted then PopRoots(1);
        { a test or benchmark file whose entry ran to its end keeps its limits for its suites (RunTests and
          RunBenchmarks disarm them); every other end disarms them here, an exception a host callback raised
          included }
        FSuiteLimitsHeld := Finished and (AbortKind = 0) and (FTestMode or FBenchMode);
        if not FSuiteLimitsHeld then LimitsDisarm
        else StopInstructionMeasurement;
      end;
    end;
  end;
end;

function TGocciaEngine.RunTestsEntered(var Json, Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
begin
  TakeHostError;
  Aborted := gaNone;
  Json := '';
  Err := '';
  FLateError := '';
  Result := False;
  try
    Result := RunTestSuites(Json, Err, FLateError);
    case AbortKind of
      1: Aborted := gaTimeout;
      2: Aborted := gaInstructionLimit;
      3: Aborted := gaMemoryLimit;
      4: Aborted := gaHostAbort;
    end;
    { an abort's own error: a job that met the limit may have taken the one it threw }
    if Aborted <> gaNone then
    begin
      Err := AbortErrorMessage;
      Result := False;
    end
    else if not Result and (Err = '') then Err := 'the test suites did not finish';
  finally
    try
      { suites that did not finish, or work that threw after their report, take their pending work with them, as a
        failed run does }
      if (AbortKind <> 0) or not Result or (FLateError <> '') then
        { a late error was taken with TakePendingString, which holds its value (HostErrorV): an unfinished module
          records that value, not Err }
        DiscardFailedRunWork(FWeakCleanupMark, FModuleEvaluationMark, VUndefined, Err, False);
      { the module evaluations the abort cut short load again on a later run, as an entry's do }
      if AbortKind <> 0 then SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
    finally
      FSuiteLimitsHeld := False;
      LimitsDisarm;
    end;
  end;
end;

procedure TGocciaEngine.EndTests;
begin
  if AbortKind <> 0 then
  begin
    DiscardFailedRunWork(FWeakCleanupMark, FModuleEvaluationMark, VUndefined);
    SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
  end;
  FSuiteLimitsHeld := False;
  LimitsDisarm;
end;

{ Goccia.HostAPI BenchDescribeThrown: what a benchmark threw, as an uncaught value of a run is described }
procedure DescribeBenchThrown(V: TValue; var E: TGocciaBenchEntry);
var R: TGocciaRunResult;
begin
  R := Default(TGocciaRunResult);
  R.ErrorMessage := ThrownText(V);
  DescribeThrown(V, R);
  E.Error := R.ErrorMessage;
  E.ErrorIsError := R.ErrorIsError;
  E.ErrorName := R.ErrorName;
  E.ErrorText := R.ErrorText;
  E.ErrorFile := R.ErrorFile;
  E.ErrorSuggestion := R.ErrorSuggestion;
  E.ErrorLine := R.ErrorLine;
  E.ErrorColumn := R.ErrorColumn;
end;

function TGocciaEngine.RunBenchmarksEntered(Deterministic: Boolean; out Entries: TGocciaBenchEntries;
  out Total: Integer; out DurationNanoseconds: Int64; var Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
begin
  TakeHostError;
  BenchDescribeThrown := @DescribeBenchThrown;
  Aborted := gaNone;
  Err := '';
  if FProfileOpcodes or FProfileFunctions then ProfileStart(FProfileOpcodes, FProfileFunctions);
  Result := False;
  try
    Result := RunBenchmarkSuites(Deterministic, Entries, Total, DurationNanoseconds, Err);
    case AbortKind of
      1: Aborted := gaTimeout;
      2: Aborted := gaInstructionLimit;
      3: Aborted := gaMemoryLimit;
      4: Aborted := gaHostAbort;
    end;
    { an abort's own error: a job that met the limit may have taken the one it threw }
    if Aborted <> gaNone then
    begin
      Err := AbortErrorMessage;
      Result := False;
    end;
  finally
    try
      if (AbortKind <> 0) or not Result then
        DiscardFailedRunWork(FWeakCleanupMark, FModuleEvaluationMark, VUndefined, Err, False);
      if AbortKind <> 0 then SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
      ProfileStop;
    finally
      FSuiteLimitsHeld := False;
      LimitsDisarm;
    end;
  end;
end;

procedure TGocciaEngine.SetHeapSnapshots(V: Boolean);
begin
  FHeapSnapshots := V;
  HeapObserving := V;
end;

function TGocciaEngine.HeapSnapshotObserved(out Observations: Integer): TArray<TGocciaHeapRoot>;
var I, N: Integer; V: TValue;
begin
  Observations := SnapshotObservations;
  N := SnapshotObservedCount;
  SetLength(Result, N);
  for I := 0 to N - 1 do
  begin
    V := SnapshotObservedAt(I);
    if SnapshotWrite(V, Result[I].Data, Result[I].Refusal) then
      { after writing: describing reads properties, and reading a function's prototype makes it }
      Result[I].Description := SnapshotDescribe(SnapshotObservedAt(I));
  end;
end;

function TGocciaEngine.HeapSnapshotVerify(const Root: TGocciaHeapRoot; const FileName: string; const Source: UnicodeString;
  out Detail: UnicodeString): TGocciaHeapVerdict;
var Err, Refusal: UnicodeString; Kind, Base: Integer; V: TValue; Again: TBytes;
begin
  Detail := '';
  Err := '';
  if not PrepareHost(Err) then
  begin
    Detail := 'the destination engine could not be set up: ' + Err;
    Exit(ghvFailed);
  end;
  if FMaxMemory > 0 then HeapCeiling := FMaxMemory else HeapCeiling := DefaultHeapCeiling;
  NurseryFitCeiling;
  SetActiveProfile(FProfile);
  SetStackPathRoot(FDiagnosticPathRoot);
  SetJSModuleSources(FJSModuleSources);
  InstallReadPolicy;
  Base := TempTop;
  try
    Kind := EntryGoal(FSourceKind, FileName);
    SnapshotNameBuiltins;
    SnapshotSetEntry(UnicodeString(FileName), Source, Kind);
    if not SnapshotRestore(Root.Data, V, Refusal) then
    begin
      Detail := Refusal;
      Exit(ghvRefused);
    end;
    PushRoot(V);
    if not SnapshotWrite(RootAt(TempTop - 1), Again, Refusal) then
    begin
      Detail := 'the restored object refused a snapshot: ' + Refusal;
      Exit(ghvFailed);
    end;
    if (Length(Again) <> Length(Root.Data)) or
       ((Length(Again) > 0) and not CompareMem(@Again[0], @Root.Data[0], Length(Again))) then
    begin
      Detail := 're-snapshot bytes differ';
      Exit(ghvFailed);
    end;
    if SnapshotDescribe(RootAt(TempTop - 1)) <> Root.Description then
    begin
      Detail := 'canonical descriptions differ';
      Exit(ghvFailed);
    end;
    Result := ghvPassed;
  finally
    PopRoots(TempTop - Base);
    Pending := VUndefined;
  end;
end;

function TGocciaEngine.LateError: UnicodeString;
begin
  Result := FLateError;
end;

function TGocciaEngine.LateRejection: UnicodeString;
var Reason: TValue;
begin
  Result := '';
  Reason := VUndefined;
  if not TakeUnhandledRejection(Reason) then Exit;
  PushRoot(Reason);
  Result := ThrownText(RootAt(TempTop - 1));
  PopRoots(1);
  { a reason whose text is empty (Promise.reject("")) still fails the file }
  if Result = '' then Result := 'unhandled promise rejection';
end;


{ ---- engine templates (ADR 0274) ---- }

{ an engine image's build: the engine with the template's settings and its host installed, as InstallHost installs it
  for an engine with no capabilities, limits or callbacks; each input copied first, so the engine keeps nothing that
  is not its own }
function BuildHostImage(Data: Pointer; var Err: UnicodeString): Boolean;
var S: TGocciaHostSettings; T: TGocciaEngineTemplate; K: LongInt;
begin
  T := TGocciaEngineTemplate(Data);
  S := T.FSettings;
  SetString(S.ConfigJson, PWideChar(T.FSettings.ConfigJson), Length(T.FSettings.ConfigJson));
  if S.Sandbox then
  begin
    K := InterLockedIncrement(T.FCaptureBox) - 1;
    if (K < 0) or (K > High(T.FCaptureBoxes)) then
    begin
      Err := 'engine template: more builds than sandboxes';
      Exit(False);
    end;
    SetSandbox(TGocciaSandboxContext(T.FCaptureBoxes[K]));
  end;
  EngineInit;
  if S.Deterministic then UseDeterministicClocks
  else SeedMathRandom(1);   { each clone takes a fresh seed (ApplyEngineSettings) }
  SetFetchPolicy(TGocciaCapabilities.None, 0, nil);
  SetInspectDepth(0);
  SetStackPathRoot('');
  Result := InstallHostFor(S, Err);
  if Result then FinishHostInstall;
end;

procedure TeardownHostImage(Data: Pointer);
begin
  HostEngineDone;
  if TGocciaEngineTemplate(Data).FSettings.Sandbox then SetSandbox(nil);
end;

constructor TGocciaEngineTemplate.Create(const Settings: TGocciaHostSettings);
var K: Integer;
begin
  inherited Create;
  FSettings := Settings;
  if FSettings.Sandbox then
    for K := 0 to High(FCaptureBoxes) do FCaptureBoxes[K] := TGocciaSandboxContext.Create;
  try
    FImage := TEngineImage.Create(@BuildHostImage, @TeardownHostImage, Self);
  finally
    for K := 0 to High(FCaptureBoxes) do FreeAndNil(FCaptureBoxes[K]);
  end;
end;

destructor TGocciaEngineTemplate.Destroy;
begin
  FImage.Free;
  inherited Destroy;
end;

function TGocciaEngineTemplate.GetAvailable: Boolean;
begin
  Result := (FImage <> nil) and FImage.Available;
end;

function TGocciaEngineTemplate.GetReason: UnicodeString;
begin
  if FImage = nil then Result := 'no image' else Result := FImage.Reason;
end;

function TGocciaEngineTemplate.NewEngine: TGocciaEngine;
begin
  Result := TGocciaEngine.CreateFrom(Self);
end;

initialization
  InitCriticalSection(BareImageLock);
  {$I Goccia.Embed.ThreadState.inc}


finalization
  { the test mode says how many engines were clones, so a suite run under it shows it ran on them }
  if BareImageMode = 1 then
  begin
    WriteLn(StdErr, Format('GOCCIA_CLONE: %d engine(s) cloned', [EngineClonesMade]));
    Flush(StdErr);
    BareImage.Free;
  end;
  DoneCriticalSection(BareImageLock);
end.
