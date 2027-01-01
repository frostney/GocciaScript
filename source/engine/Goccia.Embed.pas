unit Goccia.Embed;
{ The engine as a host embeds it: a TGocciaEngine on the thread that made it, which can have several (Goccia.EngineSwitch).
  Create builds the engine; the settings (language profile, source kind, host config, limits) apply to the run
  that follows; Run compiles and runs one entry file as a script or a module, then its jobs and timers (the
  event loop), and reports how it ended. The command-line hosts (goccia.dpr, and the apps through the host engine)
  build on this instead of on the engine's units. A host with a loop of its own runs the engine in steps instead
  (ADR 0359): Start and Call run an entry or a function and the promise callbacks that are ready, and RunPending the rest,
  a turn at a time, with timers in real time. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

uses
  SysUtils, Goccia.Capabilities, Goccia.CapabilityAudit, Goccia.FetchTransport, Goccia.HostEnvironment, Goccia.ModuleResolver, Goccia.Core, Goccia.HostAPI, Goccia.Modules, Goccia.VM,
  Goccia.Handles, Goccia.Instructions, Goccia.InstructionBudget, Goccia.Artifact, Goccia.Clone, Goccia.FloatingPoint,
  Goccia.EngineSwitch, Goccia.Sandbox.Context;

type
  { a console line and the method that wrote it (Goccia.HostAPI TConsoleSink) }
  TGocciaConsoleEvent = TConsoleSink;
  TGocciaNativeModuleFactory = TNativeModuleFactory;
  { a module an embedder supplies when it is first imported: its source text or a bytecode file (DefineModuleProvider,
    ModuleFallback) }
  TGocciaModuleProvider = TModuleProvider;
  TGocciaModuleFallback = TModuleFallback;
  TGocciaModuleProviderAnswer = TModuleProviderAnswer;
  TGocciaEmbedderWork = TEmbedderWork;
  IGocciaAbortHandle = Goccia.VM.IGocciaAbortHandle;
  IGocciaWakeHandle = Goccia.HostAPI.IGocciaWakeHandle;
  { the values of an engine as a host holds them (Goccia.Handles) }
  IGocciaValues = Goccia.Handles.IGocciaValues;
  TGocciaHandle = Goccia.Handles.TGocciaHandle;
  TGocciaHandleScope = Goccia.Handles.TGocciaHandleScope;
  TGocciaHostFunction = Goccia.Handles.TGocciaHostFunction;
  TGocciaCleanUp = Goccia.Handles.TGocciaCleanUp;
  TGocciaValueType = Goccia.Handles.TGocciaValueType;
  TGocciaValueStatus = Goccia.Handles.TGocciaValueStatus;
  TGocciaPromiseState = Goccia.Handles.TGocciaPromiseState;
  EGocciaValueError = Goccia.Handles.EGocciaValueError;
  { a promise was rejected with AReason, which the engine holds until the event returns }
  TGocciaRejectionEvent = procedure(const AReason: TGocciaHandle) of object;
  { raised by an audit sink: it leaves through the call that ran the script, as an exception of a host's function does,
    where any other exception of a sink ends the run with gaHostAbort }
  EGocciaHostStop = class(Exception);
  TGocciaEngine = class;
  { a module whose exports are the properties of an object of the host's (TGocciaEngine.DefineModule) }
  TObjectModule = class
  private
    FEngine: TGocciaEngine;
    FIndex: Integer;
  public
    constructor Create(AEngine: TGocciaEngine; AIndex: Integer);
    { a TNativeModuleFactory }
    function MakeExports(var AList: TValue): Boolean;
  end;
  { how the entry's completion value is reported: not at all, as String(value) (--print), or as JSON (a CLI's JSON
    report: JSON.stringify's text, with undefined as null and a function or what JSON leaves out as its quoted
    String form), or as handles (Value, Thrown) }
  TGocciaResultForm = (grfNone, grfString, grfJSON, grfSandbox, grfREPL, grfREPLColor, grfValue);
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
    { gaHostAbort at a limit of the sandbox's: the nesting of runScript, a quota that leaves an isolated run nothing, what
      the shell takes on, or an embedder's own (Goccia.Sandbox's SandboxCeiling) }
    SandboxLimit: Boolean;
    { the entry was compiled: False for a syntax error, whose message is in ErrorMessage }
    Compiled: Boolean;
    IsModule: Boolean;
    { the uncaught error (ToString), or the limit's message when Aborted }
    ErrorMessage: UnicodeString;
    { the error in parts, for a host's diagnostic: its name and message (ErrorIsError: the thrown value was an
      object with a string name or message, or a syntax error; otherwise ErrorMessage is the thrown value as a
      string), where it was made (the link declaration, first engine-recorded stack frame, or where the source
      was rejected; ErrorLine 0 when unknown), the parser's suggestion, and, for a construct that is off by default,
      ErrorFeature: the name of the language switch that turns it on, as goccia.json has it ('' otherwise) }
    ErrorIsError: Boolean;
    ErrorName, ErrorText, ErrorFile, ErrorSuggestion, ErrorFeature: UnicodeString;
    ErrorLine, ErrorColumn: Integer;
    { the stack the error was made with, '' without one }
    ErrorStack: UnicodeString;
    { a static import that failed to load: the path its resolution tried, or the address for a relative import in a
      virtual module, for the host's "Resolved to" line }
    ErrorResolvedPath: UnicodeString;
    { nanoseconds spent parsing and compiling the entry (lexing included), and running it with its event loop }
    CompileNanoseconds, ExecuteNanoseconds: Int64;
    { Dispatch and native work charged while running this entry and its event loop; with a shared
      InstructionBudget attached, the job's count so far instead (do not add those up across engines), and for an
      engine that has LimitWithin's allowance, what is charged to that so far }
    HasInstructionCount: Boolean;
    InstructionCount: QWord;
    { ResultForm: the entry's completion value as String(value) or JSON (a module's too: the value of its last
      expression statement), converted after the event loop under the run's limits; a conversion that throws fails
      the run }
    HasResult: Boolean;
    ResultText: UnicodeString;
    { ResultForm grfValue, and Call with handles: the completion value or the call's result when HasResult is set, and what
      was thrown when the entry failed on an exception. Each is a handle taken as IGocciaValues' own are; the other
      one, and both after a syntax error, a limit or a stop request, is not set }
    Value, Thrown: TGocciaHandle;
    { after Start, StartArtifact, Call and RunPending (the other entries leave them unset): whether work is left for
      RunPending; the milliseconds until something is due by the clock, 0 when it is ready now and -1 when nothing is
      timed (a fetch's answer, a notified Atomics.waitAsync wait and the host's own work source end RunPending's wait
      whenever they come); and whether an entry has not finished: a module, or an explicit Script's imports, waits for a
      static import that comes later (SupplyModule), or at a top-level await on work that is left or on something only
      the host can settle }
    HasPending: Boolean;
    NextDueMs: Int64;
    Waiting: Boolean;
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

  { an entry of a step whose modules wait for a static import or at a top-level await: a Script (Template) runs once its
    Imports are evaluated }
  TWaitingEntry = record
    Key: UnicodeString;
    FileName: string;
    Template: PFuncTemplate;
    Imports: TObject;
  end;

  { what TGocciaEngine.Enter runs: a source or bytecode file (ekRun, ekStart), the function at the root Base + 1 with the
    this value and the arguments that follow it, its result in Base (ekCall), or a turn (ekPending) }
  TEntryKind = (ekRun, ekStart, ekCall, ekPending);
  TEntry = record
    Kind: TEntryKind;
    FileName: string;
    Source: UnicodeString;
    Base, ArgCount: Integer;
    { ekCall: the result as handles, whatever the ResultForm }
    Handles: Boolean;
    TimeoutMs: Int64;
    { why it is refused, '' when it is not (CallRefusal) }
    Refusal: UnicodeString;
  end;

  { the stop requests that reach an entry, a use of Values or a set-up step while it runs (BindStop): Signal is its own,
    nil when nobody can request one. Under FollowStop, Outer and Handle (the captured one, or nil) pass theirs to it,
    and what they passed them to before is put back: a request for the one never marks the other }
  TStopLink = record
    Signal, Outer, OuterInner, Handle, HandleInner: IRunAbortSignal;
  end;

  { what an entry changes for its time and CloseScope puts back. Returned: it ended without an exception of the host's }
  TEntryScope = record
    Use: TEngineUse;
    Activation: TActivation;
    FloatingPoint: TGocciaFloatingPointState;
    Returned: Boolean;
  end;

  { BeginSetUp's, for EndSetUp }
  TSetUpScope = record
    { under the engine's limits, and in an entry scope of its own: one that code of an entry's asks for is the entry's,
      and one between a test or benchmark file's entry and its suites runs under the limits that entry left them }
    Limited, Scoped: Boolean;
    { Loads: the step loads modules (BeginSetUpLoads); DiscardOnError: a failure discards its work as a spent limit
      does }
    Loads, DiscardOnError: Boolean;
    Rules: TLoadRules;
    Sources: Boolean;
    Entry: TEntryScope;
    { the audit hook in place when it began (one an entry left between entries), which it puts back }
    AuditHook: TAuditHook;
    { the module evaluations started when it began (SupersedeStoppedModules) }
    EvaluationMark: Int64;
    Stop: TStopLink;
  end;

  { TGocciaEngine.FResultFrom }
  TResultFrom = (rfNone, rfRoot, rfThrown, rfModule);

  TGocciaEngineAction = procedure of object;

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
    { LimitWithin's }
    FEndsBy: QWord;
    FHeapShare: THeapShare;
    { the engine's set-up fitted in it }
    FFitsShare: Boolean;
    FAllowance: IGocciaInstructionBudget;
    FSetupAborted: TGocciaAbort;
    FSetupAbortFile: UnicodeString;
    FNextRunAbort: IRunAbortSignal;
    FOuterStop: IRunAbortSignal;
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
    FVirtualTimers: Boolean;
    { StartClockAhead's }
    FClockStart: Int64;
    FBare: Boolean;
    FResultForm: TGocciaResultForm;
    FOnConsole: TGocciaConsoleEvent;
    FResolver: TModuleResolver;
    FModuleFallback: TModuleFallback;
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
    FDeterministicSeed: Int64;
    FProfileOpcodes, FProfileFunctions: Boolean;
    FJSModuleSources: Boolean;
    { the engine's place on its thread, which counts the entries under way (a host callback such as a module provider
      runs inside one); nil when the thread could not take the engine. FMaking lasts while the engine is made }
    FState: TEngineState;
    FMaking: TEngineUse;
    FMade: Boolean;
    FSandbox: TGocciaSandboxContext;
    { the engine's thread }
    FThread: TThreadID;
    { the host is asked what work it has, or told to drop it, with no limits in force: its answer may run no script }
    FNoScript: Boolean;
    { Destroy is under way }
    FEnding: Boolean;
    { a test or benchmark file's entry left its limits in force for its suites }
    FSuiteLimits: Boolean;
    FValues: IGocciaValues;
    FTable: TGocciaValues;
    { the entry a use of a handle opened (OpenValues), and the stop requests bound for it }
    FValuesScope: TEntryScope;
    FValuesStop: TStopLink;
    { the handle in the entry's result that the host has not got yet }
    FGiven: TGocciaHandle;
    { the entry under way, or the last one, is a step }
    FStepping: Boolean;
    { the timers follow the monotonic clock (SetStepping) }
    FPaced: Boolean;
    { a step left work or a waiting module: the marks above are from before the first of those steps (TakeMarks) }
    FStepsLeft: Boolean;
    { the entries whose module evaluation still waits, or ended without RunPending having seen it, and their promises, a
      root of the engine }
    FWaiting: array of TWaitingEntry;
    { those of them in use, from the first on }
    FWaitingCount: Integer;
    FWaitingPromises: TValue;
    FWaitingRooted: Boolean;
    { when the step under way began, its wait left out }
    FStepStart: Int64;
    { the step under way has its result (EndStep): only an exception of the host's leaves it without one }
    FStepReported: Boolean;
    { the module evaluations started when it began (SupersedeStoppedModules) }
    FStepEvaluationMark: Int64;
    { an abort may have stopped a timer's callback (RecoverTimers) }
    FTimersStopped: Boolean;
    FOnUnhandledRejection: TGocciaRejectionEvent;
    FResultIgnored: Boolean;
    { what the entry under way gives the host once it ends, which holds a promise before there is a handle for it
      (HoldsPromise): nothing, the value in the root FResultRoot, the one in it that was thrown, or the completion value
      of an entry module, whose evaluation promise that root has in a step }
    FResultFrom: TResultFrom;
    FResultRoot: Integer;
    { JobErrorIs's AFrom }
    FJobErrorAt: Integer;
    { roots of the engine once FHostValuesRooted: the function of SetModuleLoader, and the objects of DefineModule }
    FModuleLoader, FModuleObjects: TValue;
    FHostValuesRooted: Boolean;
    FObjectModules: array of TObjectModule;
    FWakeSignal: TWakeSignal;
    FWake: IGocciaWakeHandle;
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
    { Goccia.HostAPI's rejection sink }
    function TellRejection(AReason: TValue; AFound: Boolean): Boolean;
    function TellFoundRejection(AReason: TValue): Boolean;
    { its THostHolds: a handle holds P, or P is the result of the entry under way }
    function HoldsPromise(P: TValue; var APlace: Int32): Boolean;
    { whether RunPending will return P to the host, as what a callback threw or a waiting entry failed with }
    function FailsWith(P: TValue): Boolean;
    procedure SetResultIgnored(AIgnored: Boolean);
    { the entry's result is the value in the root on top }
    procedure ResultInRoot;
    { a run that failed gives an error, and not the result in the root on top: the host is told of its rejection }
    procedure TellOfResult;
    procedure RootHostValues;
    { the value of a handle that a set-up of the host's gives the engine, made current by AUse; raises gvsRefused }
    function BeginHostValue(out AUse: TEngineUse; const AHandle: TGocciaHandle): TValue;
    { ModuleFallback for SetModuleLoader }
    function LoadThroughFunction(const ASpecifier, AImporter: UnicodeString;
      var AAnswer: TGocciaModuleProviderAnswer): Boolean;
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
    procedure SetDeterministicSeed(const Value: Int64);
    procedure SetResolver(Value: TModuleResolver);
    procedure SetFallback(const Value: TModuleFallback);
    procedure SetContentCheck(const Value: TModuleContentCheck);
    procedure SetCacheLookup(const Value: TModuleCacheLookup);
    procedure SetCacheStore(const Value: TModuleCacheStore);
    procedure SetProviderGraph(const Value: TProviderGraphCheck);
    procedure InstallReadPolicy;
    procedure InstallImportSettings;
    function BeginSetUpLoads: TLoadRules;
    { a set-up step: what the host reads or evaluates for the engine between entries (a globals module or data file, a
      --global value, a manifest, a config's virtual modules, a --module definition) runs under the engine's four
      limits as an entry does: the memory limit, a timeout and an instruction budget of its own (a shared
      InstructionBudget, when one is attached, is charged instead, as for an entry), and the frame bound. The caller
      arms the time and instructions inside its try when S.Limited. EndSetUp sets SetupAborted, and SetupAbortFile from
      Path, when a limit stopped it }
    procedure BeginSetUp(out S: TSetUpScope; Loads, DiscardOnError: Boolean);
    procedure EndSetUp(var S: TSetUpScope; const Path: UnicodeString; var Ok: Boolean; var Err: UnicodeString);
    procedure OpenScope(out S: TEntryScope);
    procedure CloseScope(var S: TEntryScope);
    procedure NeedThread;
    procedure NeedUsable;
    { NeedUsable, and the engine current until FState.EndUse }
    procedure BeginUse(out Use: TEngineUse);
    procedure CloseEntry(var S: TEntryScope);
    procedure SetSandboxContext(Value: TGocciaSandboxContext);
    { the engine's limits set for one entry, use or set-up step, inside what LimitWithin gave it }
    function ArmLimits(AMeasures: Boolean): Boolean;
    { whether the engine fitted its share of a memory limit (LimitWithin) as its first step began: the abort is
      recorded when it did not. From then on the limit refuses what the script allocates, as any engine's does }
    function SetUpFitsShare: Boolean;
    function BudgetInForce: IGocciaInstructionBudget;
    procedure DisarmLimits;
    procedure DropCancelled;
    function Busy: Boolean;
    procedure ObserveStop(ReadClock: Boolean);
    procedure DropFailedWork(Thrown: TValue; const FailText: UnicodeString; HasThrown: Boolean);
    { Goccia.Handles' TValuesOpen and TValuesClose }
    function OpenValues(ARunsScript: Boolean): Boolean;
    procedure BindStop(var L: TStopLink; const AHandle: IRunAbortSignal);
    procedure StopSuites;
    function UnbindStop(var L: TStopLink): Boolean;
    function BeginValues(ARunsScript: Boolean): EGocciaValueError;
    procedure LeaveValues(out ALate: Boolean);
    function CloseValues(ARunsScript, AReturned: Boolean): EGocciaValueError;
    function GetValues: IGocciaValues;
    procedure GiveHandles(var R: TGocciaRunResult);
    procedure DropHandles(var R: TGocciaRunResult);
    function ProviderRandom(Realm: Integer; out D: Double): Boolean;
    function ProviderClock(Kind: Integer; out Ns: Int64): Boolean;
    function LoadHostEnvironment: Boolean;
    { a run that ended before its entry ran: the shared budget's count, so the setup work it charged is reported }
    procedure ReportSharedCount(var R: TGocciaRunResult);
    function LoadEnvironment(var R: TGocciaRunResult): Boolean;
    procedure ApplyHostHooks;
    function InstallHost(var Err: UnicodeString): Boolean;
    procedure ApplyEngineSettings(Clocks: Boolean);
    { a clone's host (PrepareHost): the per-engine settings applied, or the engine built again when a template
      setting was changed after NewEngine }
    function FinishClonedHost(var Err: UnicodeString): Boolean;
    function HostSettings: TGocciaHostSettings;
    procedure SetHeapSnapshots(V: Boolean);
    procedure SetOnModuleWarning(const Value: TGocciaModuleWarningEvent);
    procedure SetOnUnhandledRejection(const AEvent: TGocciaRejectionEvent);
    procedure ApplyRejectionSink;
    procedure SetNativeStackReserve(Value: PtrUInt);
    { the one way in for a run, a call and a step: the calling thread's floating-point settings and abort handle, and what
      each kind arms and settles inside, put back however it ends }
    function Enter(const E: TEntry; const Name: UnicodeString): TGocciaRunResult;
    function EnterArtifact(Kind: TEntryKind; const Name: UnicodeString; const FileName: string;
      const Bytes: RawByteString): TGocciaRunResult;
    function RunEntered(const E: TEntry): TGocciaRunResult;
    function RunEntryKind(const E: TEntry): TGocciaRunResult;
    function RunEntry(const E: TEntry): TGocciaRunResult;
    function CallEntry(const E: TEntry): TGocciaRunResult;
    function PendingEntry(const E: TEntry): TGocciaRunResult;
    { the settings an entry applies to the thread's engine, apart from the import settings, which hold already }
    procedure ApplyEntrySettings;
    function MemoryInForce: Int64;
    procedure ApplyMemoryLimit;
    procedure TakeLateStop;
    procedure TakeMarks;
    procedure SetStepping(On: Boolean);
    { the work an entry that failed or aborted left, and that of the steps before it, dropped }
    procedure DiscardWork(Thrown: TValue; const FailText: UnicodeString = ''; HasThrown: Boolean = True);
    procedure ReportEntryAbort(var R: TGocciaRunResult);
    procedure ReportEntryError(var R: TGocciaRunResult; const EntryKey: UnicodeString; const FileName: string);
    { around a call or a turn }
    function BeginStep(var R: TGocciaRunResult; Stepping: Boolean = True): Boolean;
    procedure EndStep(var R: TGocciaRunResult; const EntryKey: UnicodeString; const FileName: string);
    procedure SupersedeCutStep;
    procedure LeaveStep;
    function RunReadyCallbacks(Ok: Boolean): Boolean;
    procedure AddWaiting(const Key: UnicodeString; const FileName: string; Template: PFuncTemplate; Imports: TObject;
      Evaluation: TValue);
    function RunWaiting(var Key: UnicodeString; var FileName: string): Boolean;
    procedure RemoveWaiting(Index: Integer);
    procedure DropFinished;
    function AnyWaiting(Settled: Boolean): Boolean;
    function TakeHeldError: Boolean;
    function RejectionsCount: Boolean;
    function RejectionsFail: Boolean;
    procedure ReportPending(var R: TGocciaRunResult);
    procedure NeedWakeSignal;
    function CallRefusal(ArgCount: Integer): UnicodeString;
    function RunToEnd(var Key: UnicodeString; var FileName: string): Boolean;
    procedure ReportSetUpFailure(out R: TGocciaRunResult; const Err: UnicodeString);
    function RunTestsEntered(var Json, Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
    function RunBenchmarksEntered(Deterministic: Boolean; out Entries: TGocciaBenchEntries; out Total: Integer;
      out DurationNanoseconds: Int64; var Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
  public
    { an engine on this thread, which can have several. Each call below makes its engine current and gives the thread
      back to the engine whose call it is inside of, so a host changes engines by calling them, a function that one
      engine calls included. What differs on a thread with several is in docs/several-engines.md }
    constructor Create;
    { the same from a template (TGocciaEngineTemplate.NewEngine): its settings, a clone of its image when
      the image is available and an arena free, else built as Create builds it }
    constructor CreateFrom(Template: TGocciaEngineTemplate);
    { frees the engine, in whatever order the thread's were made: values and closures from it are invalid afterwards }
    destructor Destroy; override;
    { refuses another thread, and an engine that runs an entry or a callback of the host's, before anything is freed }
    procedure BeforeDestruction; override;
    { the engine is the one that code using the engine's own routines and raw values (TValue) works on, until a call on
      another engine of the thread. Raises while another engine is inside a call, or this one is on another stack }
    procedure MakeCurrent;
    { calls AAction with the engine as the current one, as MakeCurrent makes it, inside another engine's call too: that
      engine gets the thread back as AAction ends, however it ends }
    procedure Within(const AAction: TGocciaEngineAction);
    { whether an entry of the engine is under way, on its thread }
    function Running: Boolean;
    { whether this engine compiles code that runs often to machine code (JitRunsHere, Goccia.VM) }
    function UsesJit: Boolean;
    { the sandbox the engine runs in (nil: none), whose files it then reads instead of the host's. Set before the host is
      prepared; the caller frees it after the engine. TGocciaSandboxHost.Attach sets it for an engine whose scripts may
      start others }
    property Sandbox: TGocciaSandboxContext read FSandbox write SetSandboxContext;
    { the host's globals and modules (console, timers, URL, goccia:*, ...), installed before the first run: the
      ShadowRealm switch and ConfigJson (the host config as a JSON object of strings, goccia.json's keys) are
      read then. Run installs them when the host has not. }
    function PrepareHost(var Err: UnicodeString): Boolean;
    { whether the engine is a clone of a template's image (CreateFrom) }
    property Cloned: Boolean read FCloned;
    { Call on the engine thread before an entry (Run, RunArtifact, Start, StartArtifact, Call or RunPending). The returned
      handle targets that one entry. A request of it also stops a use of Values that runs script, and a set-up step that
      loads modules, before that entry. }
    function CaptureAbortHandle: IGocciaAbortHandle;
    { for an engine whose entries, uses of Values and set-up steps run inside another engine's: AOuter is the signal of
      that entry (Goccia.VM RunAbortSignal, nil for none), and a request that stops it stops these too, beside their own
      handles. Call it between entries }
    procedure FollowStop(const AOuter: IRunAbortSignal);
    { for such an engine too: what the outer engine gives it of its own time, instructions and memory, for all that it
      runs together, its set-up steps included. AEndsBy is a tick of GetTickMilliseconds (0: no end), AAllowance a
      budget (nil: none) and AHeapShare the engine's part in the outer engine's memory limit (nil: none), which the
      caller frees after it.
      The properties below can lower these limits and not raise them. Call it once, before the first set-up step: an
      engine that has them already refuses others with an EGocciaValueError }
    procedure LimitWithin(AEndsBy: QWord; const AAllowance: IGocciaInstructionBudget; AHeapShare: THeapShare);
    { For a host whose use of Values, or set-up step that loads modules, was what it captured AHandle for: a later request
      of it stops nothing. Without effect while an entry or such a use is under way, and when AHandle is not the one captured last. }
    procedure DropAbortHandle(const AHandle: IGocciaAbortHandle);
    function Run(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
    { Run for a bytecode file (a .gbc entry, Goccia.Artifact): its recorded goal unless SourceKind names one (a
      conflicting one is an error), its profile checked against the settings before anything of it runs, a
      Module's imports linked as a source module's }
    function RunArtifact(const FileName: string; const Bytes: RawByteString): TGocciaRunResult;
    { Run and RunArtifact for a host that runs the engine in steps: the entry and the promise callbacks that are ready,
      no timer and no wait. What is left (HasPending, NextDueMs, Waiting) runs in RunPending, or in the next Run. An
      entry that throws leaves the other work in place; a limit or a stop request drops it all. ResultText is there
      when the entry ended here, which a Module or a Script's imports that wait, at a top-level await or for a module
      that comes later, do not }
    function Start(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
    function StartArtifact(const FileName: string; const Bytes: RawByteString): TGocciaRunResult;
    { F called with This and Args under the engine's limits, settings and abort handle, then the promise callbacks that
      are ready. Value is its result, or what it threw when Ok is False and Aborted gaNone; like F, This and Args it is
      a plain value, which the host roots before anything else of the engine runs. ResultText is Value in the
      ResultForm }
    function Call(F, This: TValue; const Args: array of TValue; out Value: TValue): TGocciaRunResult; overload;
    { the same with handles: R.Value is the result, R.Thrown what it threw. IGocciaValues.Call raises instead; this one
      also says what work is left }
    function Call(const F, This: TGocciaHandle; const Args: array of TGocciaHandle): TGocciaRunResult; overload;
    { the engine's values as counted handles, for a host's own code and its functions; the host is prepared first
      (PrepareHost), and EGocciaValueError says why when it cannot be }
    property Values: IGocciaValues read GetValues;
    { one turn of the work that is left: what is ready runs, and when nothing is, it waits first, at most TimeoutMs
      (0: not at all, negative: no bound), until something is, WakeHandle wakes it or the abort handle stops it. It
      returns at once when nothing is left. An uncaught error of a callback, one of Start or Call included, is this
      call's error, one for each call, and the other work stays. TimeoutMs, the engine's own limit, does not count
      the wait. A deterministic engine does not wait for its timers: its virtual clock moves by TimeoutMs, at most to
      the next timer }
    function RunPending(TimeoutMs: Int64): TGocciaRunResult;
    { what is left now, as the last entry's result said it then (HasPending, NextDueMs, Waiting): the uses of handles in
      between, which have no such result, may have added to it. Between two entries only }
    procedure ReadPending(out AHasPending: Boolean; out ANextDueMs: Int64; out AWaiting: Boolean);
    { ends RunPending's wait from any thread: the wait under way, or the next one when none is. Get it on the engine's
      thread; it may be kept and used after the engine is freed }
    function WakeHandle: IGocciaWakeHandle;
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
    { Counts ABytes more that the host holds because of the script, such as a line it keeps from OnConsole, against the
      engine's memory limit, for as long as the engine lives. Past the limit it raises EHeapExternalMemoryLimit. Let that
      leave OnConsole or a host function: the script gets the RangeError of an allocation that is refused. Call it on
      the engine's thread, before the memory is taken. }
    procedure ChargeHostMemory(ABytes: Int64);
    { a deterministic run's stream for a child engine (a sandbox's nested run), forked from realm 0's as a realm's
      is; nil when the run is not deterministic. Call it on the engine's thread. }
    function ForkRandom: IGocciaHostRandom;
    { how far the script's clocks are ahead of the host's, in nanoseconds: what its timers waited (VirtualTimers) }
    function ClockAhead: Int64;
    { for an engine that runs inside a call of another's script, as a sandbox's nested run does: its script's clocks
      start so far ahead, as the other's are then. Before the first run or PrepareHost }
    procedure StartClockAhead(Nanoseconds: Int64);
    { and for that other engine, once the call is over: the time its nested engine's timers waited passed for its
      script's clocks and timers too }
    procedure PassTime(Nanoseconds: Int64);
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
    { Whether an entry's static imports, an import() or a PreloadModule waits for a module that a provider or
      ModuleFallback answered mpaLater for. }
    function ImportsWaiting: Boolean;
    { The answer for such a module, once the host has it or knows that it cannot have it (mpaFailed, mpaUnknown): call
      it on the engine's thread, between two entries or from a callback. The imports that wait for the module go on when
      the engine's work runs next (RunPending, or the event loop of a Run). False, with nothing kept, when no import
      waits any more or the module was answered already. }
    function SupplyModule(const Specifier: UnicodeString; const Answer: TGocciaModuleProviderAnswer): Boolean;
    { ---- with values of the engine: each raises EGocciaValueError, and gvsRefused says why the engine cannot ---- }
    { The module ASpecifier, whose exports are the own enumerable properties that the object AExports has when it is
      first imported. The name follows DefineNativeModule's rules }
    procedure DefineModule(const ASpecifier: UnicodeString; const AExports: TGocciaHandle);
    { Sets ModuleFallback to the function ALoader, called with the specifier and the importer. It answers with the
      module's source text, a bytecode file's bytes, undefined when there is no such module, or a promise of one of
      them, which the imports wait for. An unset handle takes it away }
    procedure SetModuleLoader(const ALoader: TGocciaHandle);
    { The function AHandler answers the script's fetch() in place of the network and of FetchTransport
      (Goccia.FetchHandler, docs/embedding.md): set it before the first run. An unset handle takes it away }
    procedure SetFetchFunction(const AHandler: TGocciaHandle);
    { Whether Capabilities let a fetch handler that opens connections itself send AMethod to AURL, before it looks the
      name up (AAddress ''), and to the address AAddress that the name resolved to (Goccia.FetchDevice.Protocol
      FetchDeviceDestinationAllowed). Without an address, True is about the name alone }
    function NetAllows(const AURL, AMethod, AAddress: string): Boolean;
    { Asks for every module that comes later again, instead: the waiting imports try again, once the script gives way,
      and ask their providers and ModuleFallback, which answer with what has come. Call it on the engine's thread, such
      as from a work source's Pump. Between two runs, they go on in the next, as a part of it. }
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
    { a run lives in the time of its timers, for a script whose waiting is to look like waiting (ADR 0426, GocciaRunner's
      --virtual-timers): Date, Temporal.Now and performance.now() go on by what a timer waited, although no real time
      passed, and an interval that nothing clears keeps the run going, up to the timer limit. False by default: the
      clocks do not follow the timers, and a run ends once only intervals are left. What a sandbox's nested run with it
      waited passes for its caller's clocks and timers, also without it on the caller. Needs ExposeTimers for the
      script's own timers. Set it before a run }
    property VirtualTimers: Boolean read FVirtualTimers write FVirtualTimers;
    { GocciaScriptLoaderBare's engine, the core without a runtime: the global object of Goccia.HostAPI's bare host
      (print, Goccia, no console or web APIs) and no module content provider, so an import of a file it may read
      (ProjectRoot, Capabilities) fails with ERR_MODULE_LOADING_UNSUPPORTED }
    property Bare: Boolean read FBare write FBare;
    { report the entry's completion value (TGocciaRunResult.ResultText) }
    property ResultForm: TGocciaResultForm read FResultForm write FResultForm;
    { with grfValue: the host lets go of the next entry's result at once. OnUnhandledRejection is then told of a promise
      that is the result inside the entry, as of one that nothing holds. Inside an entry a write does nothing: the
      result is the outer entry's }
    property ResultIgnored: Boolean read FResultIgnored write SetResultIgnored;
    { console lines go here instead of to stdout (nil: stdout) }
    property OnConsole: TGocciaConsoleEvent read FOnConsole write FOnConsole;
    { the import settings (Resolver to ProviderGraph, Capabilities and ProjectRoot) hold from when they are set until
      they are changed or the engine is freed (set them on its thread): for every import of a script, between two runs too, and for none of the
      loads that set the engine up (globals modules, manifests; docs/embedding.md, Module Resolution).
      The resolver (an import map, aliases, node_modules) is not owned; nil for relative and absolute paths only }
    property Resolver: TModuleResolver read FResolver write SetResolver;
    { asked for each module whose name nothing else knows: no mock, native, provided or virtual module has it, and the
      resolver neither maps nor finds it (docs/late-modules.md, A Callback for Every Name). For a relative specifier in a
      module that is no file it comes before the resolver. It answers as a provider does, and is told which module imports it; never asked for a file's path or URL or a goccia: name; nil for none }
    property ModuleFallback: TModuleFallback read FModuleFallback write SetFallback;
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
      UTC, the default locale en-US, Math.random a seeded stream; set before the first run or PrepareHost }
    property Deterministic: Boolean read FDeterministic write FDeterministic;
    { the seed of a deterministic engine's Math.random (--deterministic=<seed>): 0, the default, to
      TGocciaHostEnvironment.MaximumDeterministicSeed; any other raises EArgumentOutOfRangeException. Set before the
      first run or PrepareHost. An engine template serves every seed: it is no part of its settings }
    property DeterministicSeed: Int64 read FDeterministicSeed write SetDeterministicSeed;
    { a deterministic engine's Math.random stream for realm 0 (a parent's ForkRandom), instead of the profile's
      seed }
    property RandomRoot: IGocciaHostRandom read FRandomRoot write FRandomRoot;
    { GocciaScript's JavaScript host environment (--host-environment): the module at this path, evaluated before
      the first run's entry, exports the clocks, time zone and random streams the script reads (docs/
      host-environment.md); its time zone is read once, then. Not with Deterministic }
    property HostEnvironment: UnicodeString read FHostEnvironment write FHostEnvironment;
    { the capability decisions of the run (GocciaScript's capability audit, docs/capability-audit.md): the Function
      constructor's, a ShadowRealm's, and what the host reports through Audit, each at the script's call
      site. A sink that raises ends the run past every handler (gaHostAbort); an EGocciaHostStop comes out of Run.
      Set before Run }
    property AuditSink: TGocciaCapabilityAuditSink read FAuditSink write FAuditSink;
    { told of each promise rejected with no handler that has none once the ready promise callbacks have run and no
      unhandledrejection listener of the script's has cancelled its event. The rejection is the host's from then on, so
      FailOnUnhandledRejection does not see it. Not of a promise that a handle holds, or that is the result the entry
      gives as one (grfValue): the host can still ask with PromiseResult, which handles the rejection. Once the last
      hold is gone without that, it is told of it in the next entry (ADR 0444). An exception it raises ends the run as
      one of a host's function does }
    property OnUnhandledRejection: TGocciaRejectionEvent read FOnUnhandledRejection write SetOnUnhandledRejection;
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
      no read grant. '' until the host sets it: only a read grant, or a package the resolver's NodeModulesGrant lets it
      find, lets a script import a file then (ADR 0348). DiscoverProjectRoot finds the directory the command-line programs set. A sandbox's files are its own, and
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
      uncaught error (GocciaRunner). Not one that a handle holds, as OnUnhandledRejection has it }
    property FailOnUnhandledRejection: Boolean read FFailOnUnhandledRejection write FFailOnUnhandledRejection;
    { 0 for none }
    property TimeoutMs: Int64 read FTimeoutMs write FTimeoutMs;
    { the limit or stop request that ended the last set-up step (gaNone: none): InjectModuleGlobals, InjectDataGlobals,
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
  above it, else its own directory, canonical. A directory with an embedded NUL or an unpaired surrogate in its path
  holds no file (ADR 0372): its ancestors' configs count, and with none the answer is '' (no project) }
function DiscoverProjectRoot(const EntryFileName: string): string;

implementation

uses
  Math, Goccia.Typed, Goccia.FileUtils, Goccia.ConsoleStreams, Goccia.TimingUtils, Goccia.BigInteger, Goccia.Temporal.TimeZone, Goccia.Engine, Goccia.Eval,
  Goccia.Promise, Goccia.Builtins, Goccia.BigIntV, Goccia.ObjModel, Goccia.FFI, Goccia.Fetch, Goccia.FetchDevice.Protocol, Goccia.FetchHandler, Goccia.Compiler, Goccia.Sandbox, Goccia.Profile, Goccia.Profiler.Compile, Goccia.Weak,
  Goccia.HeapSnapshot, Goccia.Thrown, Goccia.Bytecode.Profile, Goccia.EngineFault, Goccia.Error.Messages, Goccia.DiagnosticPaths, Goccia.FileExtensions, Goccia.RegExpV{$IFDEF GOCCIA_FAULT_INJECTION}, Goccia.FaultInjection{$ENDIF},
  Goccia.NativeLimits, Goccia.NumberBits, Goccia.ThreadState;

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

{ the uncaught value in parts (R.ErrorMessage already holds its text) }
function DescribeThrown(V: TValue; var R: TGocciaRunResult): Boolean;
var D: TThrownError;
begin
  D := Default(TThrownError);
  Result := Goccia.Thrown.DescribeThrown(V, D);
  R.ErrorIsError := D.IsError;
  R.ErrorName := D.Name;
  R.ErrorText := D.Text;
  R.ErrorStack := D.Stack;
  R.ErrorFile := D.FileName;
  R.ErrorLine := D.Line;
  R.ErrorColumn := D.Column;
  R.ErrorSuggestion := D.Suggestion;
  R.ErrorFeature := D.Feature;
end;

{ the report forms of the value at the top of the root stack; False with an exception pending when a conversion threw.
  Memory: the engine's limit, which a copy for another engine has in characters }
function ResultText(Form: TGocciaResultForm; Memory: Int64; var Text: UnicodeString): Boolean;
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
  if Form = grfSandbox then Exit(EncodeSandboxValue(V, Memory, Text));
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

{ Goccia.VM's AbortKind as the host reads it }
function AbortOf(Kind: Integer): TGocciaAbort;
begin
  case Kind of
    1: Result := gaTimeout;
    2: Result := gaInstructionLimit;
    3: Result := gaMemoryLimit;
    4: Result := gaHostAbort;
  else Result := gaNone;
  end;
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
    R.ErrorFeature := LoadFailed.Feature;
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
  FThread := GetCurrentThreadId;
  FState := TEngineState.Create(FMaking);
  FCapabilities := TGocciaCapabilities.None;
  FProfile := RecommendedProfile;
  FConfigJson := '{}';
  FExposeTimers := True;
  if CloneBareEngine then FCloned := True
  else EngineInit;
  InstallImportSettings;
  { the heap's counters start at zero with it, so all it has run so far is set-up's (InitIntrinsics ends with one) }
  FSetUpCollections := GCMinorCount + GCMajorCount;
  FMade := True;
  FState.EndUse(FMaking);
end;

constructor TGocciaEngine.CreateFrom(Template: TGocciaEngineTemplate);
var Err: UnicodeString;
begin
  inherited Create;
  FThread := GetCurrentThreadId;
  FState := TEngineState.Create(FMaking);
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
  FMade := True;
  FState.EndUse(FMaking);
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
    if IsNan(D) or IsInfinite(D) or not IsWhole(D) or (Abs(D) > 9007199254740991.0) then
      Exit(ThrowError('RangeError', 'Host environment export "' + Name +
        '" must return a safe integer Number or Int64-range BigInt'));
    Ns := Trunc(D);
    Exit(True);
  end;
  Result := ThrowTypeError('Host environment export "' + Name + '" must return a Number or BigInt');
end;

function TGocciaEngine.DefineNativeModule(const Specifier: UnicodeString; Factory: TGocciaNativeModuleFactory;
  var Err: UnicodeString): Boolean;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := HostReady(Err) and Goccia.HostAPI.DefineNativeModule(Specifier, Factory, Err);
  finally
    FState.EndUse(Use);
  end;
end;

{ ---- what a host sets up with values of the engine ---- }

constructor TObjectModule.Create(AEngine: TGocciaEngine; AIndex: Integer);
begin
  inherited Create;
  FEngine := AEngine;
  FIndex := AIndex;
end;

function TObjectModule.MakeExports(var AList: TValue): Boolean;
var Entries, Names, Pair: TValue; I, N: Integer;
begin
  Result := EnumerableOwn(ObjOf(FEngine.FModuleObjects)^.Elements^.Data[FIndex], ENUMERATE_ENTRIES, Entries);
  if not Result then Exit;
  PushRoot(Entries);
  N := ArrayLen(ObjOf(Entries));
  Names := MkPtr(NewArray(0, N * 2));
  for I := 0 to N - 1 do
  begin
    Pair := ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I];
    ArrayPush(ObjOf(Names), ObjOf(Pair)^.Elements^.Data[0]);
    ArrayPush(ObjOf(Names), ObjOf(Pair)^.Elements^.Data[1]);
  end;
  AList := Names;
  PopRoots(1);
end;

procedure TGocciaEngine.RootHostValues;
begin
  if FHostValuesRooted then Exit;
  FModuleLoader := VUndefined;
  FModuleObjects := VUndefined;
  AddRoot(@FModuleLoader);
  AddRoot(@FModuleObjects);
  FHostValuesRooted := True;
end;

function TGocciaEngine.BeginHostValue(out AUse: TEngineUse; const AHandle: TGocciaHandle): TValue;
begin
  { the engine's host is there once its handles are }
  GetValues;
  BeginUse(AUse);
  try
    RootHostValues;
    if AHandle.IsSet then Result := FTable.ToRaw(AHandle) else Result := VUndefined;
  except
    FState.EndUse(AUse);
    raise;
  end;
end;

procedure TGocciaEngine.DefineModule(const ASpecifier: UnicodeString; const AExports: TGocciaHandle);
var Use: TEngineUse; V: TValue; N: Integer; Err: UnicodeString;
begin
  V := BeginHostValue(Use, AExports);
  try
    if not IsObject(V) then raise ValueError(gvsRefused, 'A module''s exports are the properties of an object');
    if not IsObject(FModuleObjects) then
    begin
      PushRoot(V);
      FModuleObjects := MkPtr(NewArray(0, 4));
      V := RootAt(TempTop - 1);
      PopRoots(1);
    end;
    N := Length(FObjectModules);
    SetLength(FObjectModules, N + 1);
    FObjectModules[N] := TObjectModule.Create(Self, N);
    ArrayPush(ObjOf(FModuleObjects), V);
    Err := '';
    if Goccia.HostAPI.DefineNativeModule(ASpecifier, FObjectModules[N].MakeExports, Err) then Exit;
    ArraySetLength(ObjOf(FModuleObjects), N);
    FreeAndNil(FObjectModules[N]);
    SetLength(FObjectModules, N);
    raise ValueError(gvsRefused, Err);
  finally
    FState.EndUse(Use);
  end;
end;

{ V as a loader's answer, a promise not among them; False with a TypeError pending }
function ReadModuleAnswer(V: TValue; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var P: PByte; N: Int64;
begin
  Result := True;
  AAnswer := Default(TGocciaModuleProviderAnswer);
  if V = VUndefined then AAnswer.Kind := mpaUnknown
  else if IsString(V) then
  begin
    AAnswer.Kind := mpaSource;
    AAnswer.Source := StrToUnicode(StrOf(V));
  end
  else if IsObject(V) and (ReadBytesOf(V, P, N) = brRead) then
  begin
    AAnswer.Kind := mpaBytecode;
    SetLength(AAnswer.Bytecode, N);
    if N > 0 then Move(P^, AAnswer.Bytecode[0], N);
  end
  else
    Result := ThrowTypeError('A module loader answers with source text, bytes, undefined or a promise of one of them');
end;

{ the thrown value in the root AThrown as the reason that a module cannot be had }
procedure FailModuleAnswer(AThrown: Integer; var AAnswer: TGocciaModuleProviderAnswer);
var Thrown: TThrownError;
begin
  AAnswer := Default(TGocciaModuleProviderAnswer);
  AAnswer.Kind := mpaFailed;
  Thrown := Default(TThrownError);
  AAnswer.ErrorMessage := ThrownText(RootAt(AThrown));
  Goccia.Thrown.DescribeThrown(RootAt(AThrown), Thrown);
  if Thrown.IsError then
  begin
    AAnswer.ErrorName := Thrown.Name;
    AAnswer.ErrorMessage := Thrown.Text;
  end;
end;

{ what the loader's promise for the module SelfData came to }
function ModuleArrived(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var Answer: TGocciaModuleProviderAnswer; Name: UnicodeString;
begin
  ARes := VUndefined;
  Name := StrToUnicode(StrOf(SelfData));
  if not ReadModuleAnswer(AArgs[1], Answer) then
  begin
    if AbortKind <> 0 then Exit(False);
    PushRoot(Pending);
    Pending := VUndefined;
    FailModuleAnswer(TempTop - 1, Answer);
    PopRoots(1);
  end;
  Goccia.HostAPI.SupplyModule(Name, Answer);
  Result := True;
end;

function ModuleRefused(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var Answer: TGocciaModuleProviderAnswer; Name: UnicodeString;
begin
  ARes := VUndefined;
  Name := StrToUnicode(StrOf(SelfData));
  PushRoot(AArgs[1]);
  FailModuleAnswer(TempTop - 1, Answer);
  PopRoots(1);
  Goccia.HostAPI.SupplyModule(Name, Answer);
  Result := True;
end;

function TGocciaEngine.LoadThroughFunction(const ASpecifier, AImporter: UnicodeString;
  var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var Args: array[0..1] of TValue; V: TValue; Base: Integer;
begin
  Base := TempTop;
  try
    PushRoot(StrFromUnicode(ASpecifier));
    Args[1] := StrFromUnicode(AImporter);
    Args[0] := RootAt(Base);
    if not CallValue(FModuleLoader, VUndefined, @Args[0], 2, V) then Exit(False);
    if not IsPromiseValue(V) then Exit(ReadModuleAnswer(V, AAnswer));
    PushRoot(V);
    case PromiseStatus(RootAt(Base + 1), V) of
      1: Exit(ReadModuleAnswer(V, AAnswer));
      2:
        begin
          MarkRejectionHandled(RootAt(Base + 1));
          PromiseStatus(RootAt(Base + 1), V);
          Pending := V;
          Exit(False);
        end;
    end;
    PushRoot(NewDataNative(ModuleArrived, 1, RootAt(Base)));
    PushRoot(NewDataNative(ModuleRefused, 1, RootAt(Base)));
    PushRoot(NewPendingPromise);
    PromiseThenNative(RootAt(Base + 1), RootAt(Base + 2), RootAt(Base + 3), RootAt(Base + 4));
    AAnswer.Kind := mpaLater;
    Result := True;
  finally
    PopRoots(TempTop - Base);
  end;
end;

procedure TGocciaEngine.SetModuleLoader(const ALoader: TGocciaHandle);
var Use: TEngineUse; V: TValue;
begin
  V := BeginHostValue(Use, ALoader);
  try
    if (V <> VUndefined) and not IsCallable(V) then raise ValueError(gvsRefused, 'A module loader is a function');
    FModuleLoader := V;
    if V = VUndefined then ModuleFallback := nil else ModuleFallback := LoadThroughFunction;
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetFetchFunction(const AHandler: TGocciaHandle);
var Use: TEngineUse; V: TValue;
begin
  V := BeginHostValue(Use, AHandler);
  try
    if (V <> VUndefined) and not IsCallable(V) then raise ValueError(gvsRefused, 'A fetch handler is a function');
    SetHostFetchFunction(V);
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.NetAllows(const AURL, AMethod, AAddress: string): Boolean;
var Use: TEngineUse;
begin
  GetValues;
  BeginUse(Use);
  try
    try
      Result := FetchDeviceDestinationAllowed(FCapabilities, AURL, AMethod, AAddress);
    except
      { a limit of the call that this one is inside of }
      on ENativeWorkStopped do raise FTable.ScriptError;
    end;
  finally
    FState.EndUse(Use);
  end;
end;

{ the host's part of the end of a microtask checkpoint (Goccia.HostAPI Checkpoint) }
function TGocciaEngine.TellFoundRejection(AReason: TValue): Boolean;
begin
  Result := TellRejection(AReason, True);
end;

{ AFound: the rejection is the one that FindNextRejection found. It is taken once its reason has a handle: one that the
  system has no memory for is told in the next entry, if the host is to hear of it then }
function TGocciaEngine.TellRejection(AReason: TValue; AFound: Boolean): Boolean;
var Code: THostCode; Reason: TGocciaHandle;
begin
  Result := False;
  PushRoot(AReason);
  { its handles, which keep the event's reason }
  GetValues;
  FTable.BeginHostCode(Code);
  try
    try
      Reason := FTable.FromRaw(RootAt(TempTop - 1));
      if AFound then TakeFoundRejection;
      FOnUnhandledRejection(Reason);
      Result := True;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        CarryHostException;
      end;
    end;
  finally
    FTable.EndHostCode(Code);
    PopRoots(1);
  end;
end;

function TGocciaEngine.DefineModuleProvider(const Specifier: UnicodeString; Provider: TGocciaModuleProvider;
  var Err: UnicodeString): Boolean;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := HostReady(Err) and Goccia.HostAPI.DefineModuleProvider(Specifier, Provider, Err);
  finally
    FState.EndUse(Use);
  end;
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
  if not EvaluateModuleNamespace(ExpandHostFileName(FHostEnvironment), NS) then Exit;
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
  if FAllowance <> nil then
  begin
    { what the engine and those inside it used, its set-up steps included }
    R.HasInstructionCount := True;
    R.InstructionCount := LimitCountOf(FAllowance);
    Exit;
  end;
  if FInstructionBudget = nil then Exit;
  R.HasInstructionCount := True;
  R.InstructionCount := FInstructionBudget.Count;
end;

procedure TGocciaEngine.SetCapabilities(const Value: TGocciaCapabilities);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FCapabilities := Value;
    InstallReadPolicy;
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetProjectRoot(const Value: string);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FProjectRoot := Value;
    InstallReadPolicy;
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetResolver(Value: TModuleResolver);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FResolver := Value;
    SetHostResolver(Value);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetFallback(const Value: TModuleFallback);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FModuleFallback := Value;
    SetModuleFallback(Value);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetContentCheck(const Value: TModuleContentCheck);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FModuleContentCheck := Value;
    SetModuleContentCheck(Value);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetCacheLookup(const Value: TModuleCacheLookup);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FModuleCacheLookup := Value;
    SetModuleCache(FModuleCacheLookup, FModuleCacheStore);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetCacheStore(const Value: TModuleCacheStore);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FModuleCacheStore := Value;
    SetModuleCache(FModuleCacheLookup, FModuleCacheStore);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetProviderGraph(const Value: TProviderGraphCheck);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FProviderGraph := Value;
    SetProviderGraphCheck(Value);
  finally
    FState.EndUse(Use);
  end;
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
  SetModuleFallback(FModuleFallback);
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
  if FState.Entries > 0 then SetHostLoadRules(Result);
end;

function TGocciaEngine.ModuleLoaded(const Path: UnicodeString): Boolean;
begin
  Result := ModuleSourcePath(Path) <> '';
end;

function TGocciaEngine.ModuleSourcePath(const Path: UnicodeString): UnicodeString;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := ModuleSourcePathSince(Path, FModuleMark);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.ChargeHostMemory(ABytes: Int64);
var Use: TEngineUse; Refused: EHeapExternalMemoryLimit;
begin
  if ABytes <= 0 then Exit;
  Refused := nil;
  BeginUse(Use);
  try
    { between entries the ceiling may be an earlier MaxMemory's, or none yet }
    if FState.Entries = 0 then ApplyMemoryLimit;
    { made here, where the refusal is this engine's: another one may be current again after EndUse }
    if not HeapKeepForHost(ABytes) then Refused := EHeapExternalMemoryLimit.CreateRefused(SErrorMemoryLimitExceeded);
  finally
    FState.EndUse(Use);
  end;
  if Refused <> nil then raise Refused;
end;

function TGocciaEngine.Memory: TGocciaMemoryStats;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result.LiveBytes := HeapUsedBytes;
    Result.PeakLiveBytes := HeapPeakBytes;
    Result.AllocatedBytes := HeapAllocatedBytes;
    Result.LimitBytes := HeapLimitWithin(MemoryInForce);
    Result.Collections := GCMinorCount + GCMajorCount - FSetUpCollections;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.Audit(Kind: TGocciaCapabilityKind; Allow: Boolean; const Subject, Reason: string): Boolean;
var Event: TGocciaCapabilityAuditEvent; Src: UnicodeString; Line, Col: Integer; Found: Boolean; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    if not Assigned(FAuditSink) then Exit(True);
    Event := Default(TGocciaCapabilityAuditEvent);
    Event.Kind := Kind;
    if Allow then Event.Decision := gcdAllow else Event.Decision := gcdDeny;
    Event.Subject := Subject;
    Event.Reason := Reason;
    { a static import's declaration while its module links, else the running script's call site; the entry's file
      reads as the host named it }
    Found := AuditSiteOverride(Src, Line, Col) or ImportSiteNow(Src, Line, Col) or CallSiteNow(Src, Line, Col);
    if Found and (Src = ExpandHostFileName(FRunFile)) then Src := FRunFile;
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
        if (E is EGocciaHostStop) and (LimitAbortKind = 0) then
        begin
          CarryHostException;
          Exit(False);
        end;
        if LimitAbortKind = 0 then FAuditDeliveryFailed := True;
        Exit(HostAbort('capability audit delivery failed: ' + E.Message));
      end;
    end;
    Result := True;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.AuditFromScript(Kind: TAuditKind; Allow: Boolean; const Subject, Reason: UnicodeString): Boolean;
const
  Kinds: array[TAuditKind] of TGocciaCapabilityKind = (gckFunctionConstructor, gckShadowRealm, gckEval, gckFFIOpen,
    gckNetFetch, gckNetDispatch);
begin
  Result := Audit(Kinds[Kind], Allow, Subject, Reason);
end;

function TGocciaEngine.DescribeHostError(var R: TGocciaRunResult): Boolean;
var V: TValue; LoadFailed: TModuleLoadFailure; Use: TEngineUse;
begin
  R := Default(TGocciaRunResult);
  BeginUse(Use);
  try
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
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.BeginGuestLoads;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    SetGuestLoads(True);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.GuestScope(const Dir: string);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    SetGuestScope(Dir);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.EndGuestLoads;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    SetGuestScope('');
    SetGuestLoads(False);
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.GuestReadAllowed(const Path: UnicodeString; var Err: UnicodeString): Boolean;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := Goccia.HostAPI.GuestReadAllowed(Path, Err);
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.AuditRead(Allow: Boolean; const Subject, Reason: string): Boolean;
begin
  Result := Audit(gckReadFile, Allow, Subject, Reason);
end;

procedure TGocciaEngine.SetOnModuleWarning(const Value: TGocciaModuleWarningEvent);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FOnModuleWarning := Value;
    ModuleWarningHook := Value;
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.ApplyRejectionSink;
begin
  if Assigned(FOnUnhandledRejection) then SetRejectionSink(TellFoundRejection, HoldsPromise)
  else SetRejectionSink(nil, HoldsPromise);
end;

function TGocciaEngine.HoldsPromise(P: TValue; var APlace: Int32): Boolean;
var V: TValue;
begin
  if (FTable <> nil) and FTable.Holds(P, APlace) then Exit(True);
  Result := FailsWith(P);
  if Result then Exit;
  case FResultFrom of
    rfRoot: Result := not FResultIgnored and (TempRoots[FResultRoot] = P);
    rfThrown: Result := TempRoots[FResultRoot] = P;
    { a module that still waits gives no result }
    rfModule:
      if not FStepping then Result := not FResultIgnored and not EntryEvaluationPending and (EntryCompletion = P)
      else if IsPromiseValue(TempRoots[FResultRoot]) then
        case PromiseStatus(TempRoots[FResultRoot], V) of
          1: Result := not FResultIgnored and (EntryCompletion = P);
          2: Result := V = P;
        end;
  end;
end;

function TGocciaEngine.FailsWith(P: TValue): Boolean;
var I: Integer; V: TValue;
begin
  if FResultForm <> grfValue then Exit(False);
  if JobErrorIs(P, FJobErrorAt) then Exit(True);
  for I := 0 to FWaitingCount - 1 do
    if (PromiseStatus(ObjOf(FWaitingPromises)^.Elements^.Data[I], V) = 2) and (V = P) then Exit(True);
  Result := False;
end;

procedure TGocciaEngine.SetResultIgnored(AIgnored: Boolean);
begin
  if not Busy then FResultIgnored := AIgnored;
end;

procedure TGocciaEngine.TellOfResult;
var Reason: TValue; Place: Int32;
begin
  { the host gets the same promise as what the run failed with }
  if (RootAt(TempTop - 1) = Pending) and (FResultForm = grfValue) then Exit;
  Place := -1;
  if (FTable <> nil) and IsPromiseValue(RootAt(TempTop - 1)) and FTable.Holds(RootAt(TempTop - 1), Place) or
    not TakeRejection(RootAt(TempTop - 1), Reason) then Exit;
  { the run fails with what it failed with, unless the host's callback fails too }
  PushRoot(Pending);
  Pending := VUndefined;
  if TellRejection(Reason, False) then Pending := RootAt(TempTop - 1);
  PopRoots(1);
end;

procedure TGocciaEngine.ResultInRoot;
begin
  FResultFrom := rfRoot;
  FResultRoot := TempTop - 1;
end;

{ also for a run under way, whose own callback may take itself away }
procedure TGocciaEngine.SetOnUnhandledRejection(const AEvent: TGocciaRejectionEvent);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FOnUnhandledRejection := AEvent;
    ApplyRejectionSink;
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetNativeStackReserve(Value: PtrUInt);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FNativeStackReserve := Value;
    Goccia.VM.SetNativeStackReserve(Value);
  finally
    FState.EndUse(Use);
  end;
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
  ClockAheadNs := 0;
  ClocksFollowTimers := False;
  TimeZoneOverride := '';
  LocaleOverride := '';
  { a clock the script mocked (fake timers, a set system time) is not the thread's next engine's }
  SetClockOverride(NaN, NaN);
  LimitsDisarm;
  DropHostException;
  SetMaxFrames(0);
  try
    HostModulesDone;
  finally
    FetchDone;
    FFIDone;
    SnapshotDone;
    HeapObserving := False;
    EngineDone;
  end;
end;

procedure TGocciaEngine.BeforeDestruction;
begin
  NeedThread;
  if Busy or (FState <> nil) and FState.Used then
    raise ValueError(gvsRefused, 'The engine cannot be freed while it runs an entry or a callback of the host''s');
  inherited BeforeDestruction;
end;

destructor TGocciaEngine.Destroy;
var Use: TEngineUse; State: TEngineState; I: Integer;
begin
  {$IFDEF GOCCIA_FAULT_INJECTION}
  InjectFaultAt('engine-free');
  {$ENDIF}
  { the thread could not take the engine: there is nothing to end }
  if FState = nil then
  begin
    inherited Destroy;
    Exit;
  end;
  if FMade then FState.BeginUseAnywhere(Use) else Use := FMaking;
  FEnding := True;
  { what the host's clean-ups and its work source raise, though they must not, keeps nothing from ending. Both may still
    release handles, so the table stays until then }
  try
    if FTable <> nil then FTable.EndEngine;
  finally
    try
      HostEngineDone;
    finally
      FValues := nil;
      FTable := nil;
      for I := 0 to High(FObjectModules) do FObjectModules[I].Free;
      { the reserve is this engine's: what else the thread runs, such as a parser, has the stack to itself again }
      if FNativeStackReserve <> 0 then Goccia.VM.SetNativeStackReserve(0);
      if FSandbox <> nil then InstallSandbox(nil);
      State := FState;
      FState := nil;
      try
        State.EndEngine(Use);
      finally
        State.Free;
        inherited Destroy;
      end;
    end;
  end;
end;

procedure TGocciaEngine.MakeCurrent;
begin
  NeedUsable;
  if not FState.MakeCurrent then
    raise ValueError(gvsRefused, 'The engine cannot be made current inside a call of another engine, nor inside one ' +
      'of its own on another stack: Within works there');
end;

procedure TGocciaEngine.Within(const AAction: TGocciaEngineAction);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    AAction;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.Running: Boolean;
begin
  Result := FState.Entries > 0;
end;

procedure TGocciaEngine.SetSandboxContext(Value: TGocciaSandboxContext);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    if FHostReady and not FClonePending then
      raise ValueError(gvsRefused, 'The sandbox has to be set before the host is prepared');
    FSandbox := Value;
    InstallSandbox(Value);
  finally
    FState.EndUse(Use);
  end;
end;

{ an entry's module key: a host file's absolute path, or a sandbox path as it is (the sandbox's paths are its own,
  rooted at /: ExpandFileName would make /entry.mjs C:\entry.mjs on Windows, and its imports would resolve there) }
function EntryKeyOf(const FileName: string): UnicodeString;
begin
  if SandboxActive then Result := UnicodeString(FileName)
  else Result := UnicodeString(ExpandHostFileName(FileName));
end;

function DiscoverProjectRoot(const EntryFileName: string): string;
const
  NAMES: array[0..2] of string = ('goccia.json', 'goccia.json5', 'goccia.toml');
var EntryDirectory, Directory, Parent: string; I: Integer;
begin
  EntryDirectory := ExcludeTrailingHostPathDelimiter(ExtractFilePath(ExpandHostFileName(EntryFileName)));
  if EntryDirectory = '' then EntryDirectory := HostCurrentDirectory;
  Directory := EntryDirectory;
  while Directory <> '' do
  begin
    for I := Low(NAMES) to High(NAMES) do
      if HostFileExists(IncludeTrailingPathDelimiter(Directory) + NAMES[I]) then
        Exit(CanonicalCapabilityPath(Directory));
    Parent := ExtractFileDir(Directory);
    if (Parent = '') or (Parent = Directory) then Break;
    Directory := Parent;
  end;
  { CanonicalCapabilityPath answers a NUL with the directory named before it, which the entry does not name }
  if HostPathIsMalformed(EntryDirectory) then Result := ''
  else Result := CanonicalCapabilityPath(EntryDirectory);
end;

procedure TGocciaEngine.SetDeterministicSeed(const Value: Int64);
begin
  if (Value < 0) or (Value > TGocciaHostEnvironment.MaximumDeterministicSeed) then
    raise EArgumentOutOfRangeException.CreateFmt('DeterministicSeed is %d, not a whole number from 0 to %d',
      [Value, TGocciaHostEnvironment.MaximumDeterministicSeed]);
  FDeterministicSeed := Value;
end;

function TGocciaEngine.ForkRandom: IGocciaHostRandom;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    if Length(FRandoms) = 0 then Exit(nil);
    Inc(FRandomForks);
    Result := FRandoms[0].Fork(FRandomForks);
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.ClockAhead: Int64;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := ClockAheadNs;
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.StartClockAhead(Nanoseconds: Int64);
begin
  FClockStart := Nanoseconds;
end;

procedure TGocciaEngine.PassTime(Nanoseconds: Int64);
var Use: TEngineUse;
begin
  if Nanoseconds <= 0 then Exit;
  BeginUse(Use);
  try
    ClockAheadNs := AheadOf(Nanoseconds);
    TimersPassed(Nanoseconds / 1000000);
  finally
    FState.EndUse(Use);
  end;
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
  RootInEngine(StringifyRootedGen, [@StringifyFn]);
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
  ClockAheadNs := FClockStart;
  if FClockStart <> 0 then TimeOriginInit;
  if FDeterministic then
  begin
    { before the host's globals: performance.timeOrigin is the clock when they install }
    if Clocks then UseDeterministicClocks;
    SetLength(FRandoms, 1);
    if FRandomRoot <> nil then FRandoms[0] := FRandomRoot
    else FRandoms[0] := TGocciaSeededHostRandom.Create(UInt64(FDeterministicSeed));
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
      deterministic template's clocks go with its engine (EngineInit) and its time zone and locale here, as its host's
      teardown takes them (HostEngineDone); the engine's own settings set them again when they ask for them. The rest
      of that teardown would take what the caller has set up since NewEngine (its modules, providers and hooks), so it
      stays }
    if FTemplate.Settings.Deterministic then
    begin
      TimeZoneOverride := '';
      LocaleOverride := '';
    end;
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

{ an engine never changes thread: its state is the thread's }
procedure TGocciaEngine.NeedThread;
begin
  if GetCurrentThreadId <> FThread then
    raise ValueError(gvsWrongThread, 'The engine belongs to another thread, which alone may use it');
end;

{ a clean-up of the host's has Values, to release handles, and nothing else of the engine; an engine that is being freed
  has nothing }
procedure TGocciaEngine.NeedUsable;
begin
  NeedThread;
  if FEnding then raise ValueError(gvsEngineEnded, 'The engine is being freed');
  if (FTable <> nil) and FTable.Cleaning then
    raise ValueError(gvsRefused, 'A clean-up of the host''s may only release handles');
end;

procedure TGocciaEngine.BeginUse(out Use: TEngineUse);
begin
  NeedUsable;
  FState.BeginUse(Use);
end;

{ whether an entry is refused, and freeing the engine: an entry is under way, or a function's clean-up, or the host is
  asked for its work or told to drop it }
function TGocciaEngine.Busy: Boolean;
begin
  Result := FEnding or FNoScript or (FState = nil) or (FState.Entries > 0) or ((FTable <> nil) and FTable.Cleaning);
end;

{ the last look for what stops an entry, after which nothing of it runs }
procedure TGocciaEngine.ObserveStop(ReadClock: Boolean);
begin
  if (AbortKind = 0) and (RunAbortRequested or (ReadClock and LimitDeadlinePassed)) then AbortInterrupted;
end;

procedure TGocciaEngine.DisarmLimits;
begin
  LimitsDisarm;
  FSuiteLimits := False;
end;

function TGocciaEngine.PrepareHost(var Err: UnicodeString): Boolean;
var WasBlocked: Boolean; FloatingPoint: TGocciaFloatingPointState; Use: TEngineUse;
begin
  NeedUsable;
  if FHostReady and not FClonePending then Exit(True);
  FState.BeginUse(Use);
  try
    WasBlocked := BeginJitSetup;
    { the preludes are script }
    EnterGocciaFloatingPointScope(FloatingPoint);
    try
      if FClonePending then Exit(FinishClonedHost(Err));
      Result := InstallHost(Err);
    finally
      LeaveGocciaFloatingPointScope(FloatingPoint);
      EndJitSetup(WasBlocked);
    end;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.ImportsWaiting: Boolean;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := FHostReady and Goccia.Modules.ImportsWaiting;
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.ResumeImports;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    if FHostReady then Goccia.HostAPI.ResumeImports;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.SupplyModule(const Specifier: UnicodeString; const Answer: TGocciaModuleProviderAnswer): Boolean;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := FHostReady and Goccia.HostAPI.SupplyModule(Specifier, Answer);
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.PreloadModule(const Specifier: UnicodeString): TValue;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    if not FHostReady then Exit(VUndefined);
    Result := Goccia.Modules.PreloadModule(Specifier);
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.SetHostWork(Work: TGocciaEmbedderWork);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    { the handler it replaces is asked, and told to drop what it has }
    FNoScript := True;
    try
      SetEmbedderWork(Work);
    finally
      FNoScript := False;
    end;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.InjectDataGlobals(const Text, Ext, Path: UnicodeString; var Err: UnicodeString): Boolean;
var S: TSetUpScope; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    TakeHostError;
    if not HostReady(Err) then Exit(False);
    Result := False;
    BeginSetUp(S, False, False);
    try
      Result := (not S.Limited or ArmLimits(False)) and Goccia.HostAPI.InjectDataGlobals(Text, Ext, Path, Err);
      S.Entry.Returned := True;
    finally
      EndSetUp(S, Path, Result, Err);
    end;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.InjectInlineGlobal(const Name, ValueText: UnicodeString; var Err: UnicodeString): Boolean;
var S: TSetUpScope; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    TakeHostError;
    if not HostReady(Err) then Exit(False);
    Result := False;
    BeginSetUp(S, False, False);
    try
      Result := (not S.Limited or ArmLimits(False)) and Goccia.HostAPI.InjectInlineGlobal(Name, ValueText, Err);
      S.Entry.Returned := True;
    finally
      EndSetUp(S, '', Result, Err);
    end;
  finally
    FState.EndUse(Use);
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
var S: TSetUpScope; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    TakeHostError;
    if not HostReady(Err) then Exit(False);
    Result := False;
    BeginSetUp(S, True, False);
    try
      if S.Limited and not ArmLimits(False) then
        Result := False
      else if Held then
        Result := Goccia.HostAPI.DefineConfigVirtualModulesFromBytes(ConfigPath, Bytes, Err)
      else
        Result := Goccia.HostAPI.DefineConfigVirtualModules(ConfigPath, Err);
      S.Entry.Returned := True;
    finally
      EndSetUp(S, ConfigPath, Result, Err);
    end;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.DefineManifestVirtualModules(const ManifestPath: UnicodeString; var Err: UnicodeString): Boolean;
var S: TSetUpScope; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    TakeHostError;
    if not HostReady(Err) then Exit(False);
    Result := False;
    BeginSetUp(S, False, False);
    try
      Result := (not S.Limited or ArmLimits(False)) and Goccia.HostAPI.DefineManifestVirtualModules(ManifestPath, Err);
      S.Entry.Returned := True;
    finally
      EndSetUp(S, ManifestPath, Result, Err);
    end;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.DefineInlineVirtualModule(const Definition, Base: UnicodeString; var Err: UnicodeString): Boolean;
var S: TSetUpScope; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    TakeHostError;
    if not HostReady(Err) then Exit(False);
    Result := False;
    BeginSetUp(S, False, False);
    try
      Result := (not S.Limited or ArmLimits(False)) and Goccia.HostAPI.DefineInlineVirtualModule(Definition, Base, Err);
      S.Entry.Returned := True;
    finally
      EndSetUp(S, '', Result, Err);
    end;
  finally
    FState.EndUse(Use);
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

{ around everything the host asks of the engine that runs script and that no other such call is around }
procedure TGocciaEngine.OpenScope(out S: TEntryScope);
begin
  FState.BeginEntry(S.Use);
  S.Returned := False;
  S.Activation := ActivationNow;
  EnterGocciaFloatingPointScope(S.FloatingPoint);
end;

procedure TGocciaEngine.CloseScope(var S: TEntryScope);
begin
  if not S.Use.GivesBack then
  begin
    CloseEntry(S);
    Exit;
  end;
  try
    CloseEntry(S);
  finally
    FState.LeaveEntry(S.Use);
  end;
end;

procedure TGocciaEngine.CloseEntry(var S: TEntryScope);
begin
  if not S.Returned then
  begin
    { an exception of the host's (its console, a native function) went through the script that was running, whose calls,
      async context and timer callback end with it }
    UnwindActivation(S.Activation);
    if FHostReady then RestoreAsyncContext;
    FTimersStopped := True;
  end;
  LeaveGocciaFloatingPointScope(S.FloatingPoint);
  if not FState.EndEntry then Exit;
  try
    if FTable <> nil then FTable.RunDueCleanUps;
  finally
    { one that ended a part of the entry which looks at its limits alone (its host environment, a globals module) }
    RaiseHostException;
  end;
end;

{ a set-up step of the host's between entries (S.Scoped): under the engine's limits (S.Limited), or, between a test or
  benchmark file's entry and its suites, under the limits that entry left them. One asked for from inside an entry or
  from a callback of another step is that entry's or step's, runs under the limits in force and leaves the record of a
  spent limit to whoever armed them }
procedure TGocciaEngine.BeginSetUp(out S: TSetUpScope; Loads, DiscardOnError: Boolean);
begin
  S := Default(TSetUpScope);
  S.Loads := Loads;
  S.DiscardOnError := DiscardOnError;
  S.Scoped := FState.Entries = 0;
  S.Limited := S.Scoped and not FSuiteLimits;
  if S.Limited then FinishSupersede;
  if Loads then
  begin
    S.Rules := BeginSetUpLoads;
    S.Sources := JSModuleSourcesEnabled;
    SetJSModuleSources(FJSModuleSources);
  end;
  if not S.Scoped then
  begin
    S.Entry.Activation := ActivationNow;
    Exit;
  end;
  { what its code calls enters nothing beside it }
  OpenScope(S.Entry);
  { a captured handle stops a load of modules, which can wait for a request, and stays for the entry it was captured for,
    as with a use of Values }
  if Loads then BindStop(S.Stop, FNextRunAbort)
  else if S.Limited then BindStop(S.Stop, nil);
  { the suites' discard keeps the marks their entry took }
  if not S.Limited then Exit;
  S.EvaluationMark := ModuleEvaluationStartMark;
  TakeMarks;
  { its code runs under the engine's limits, as an entry's does }
  FSetupAborted := gaNone;
  FSetupAbortFile := '';
  TakeAbortedSetUpFile;
  TakeDataRefused;
  S.AuditHook := AuditHook;
  { it runs the promise callbacks that steps left }
  if FStepsLeft then ApplyHostHooks;
  { the decisions its code makes reach the audit log, located where it made them, as an entry's do }
  if Assigned(FAuditSink) then AuditHook := AuditFromScript;
  { the memory limit from the first step on: what a step keeps alive stays counted while the entry runs }
  ApplyMemoryLimit;
  SetMaxFrames(FMaxFrames);
end;

procedure TGocciaEngine.EndSetUp(var S: TSetUpScope; const Path: UnicodeString; var Ok: Boolean;
  var Err: UnicodeString);
var Aborted, Drop: Boolean; Spent: UnicodeString;
begin
  if S.Loads then
  begin
    SetHostLoadRules(S.Rules);
    SetJSModuleSources(S.Sources);
  end;
  if not S.Limited then
  begin
    { what it marked, a data parse the memory limit refused that its caller handled, goes with it }
    TakeDataRefused;
    if LimitAbortKind = 0 then TakeAbortedSetUpFile;
  end;
  if not S.Scoped then
  begin
    if not S.Entry.Returned then UnwindActivation(S.Entry.Activation);
    Exit;
  end;
  { an exception of the host's fails the set-up, whatever its code answered, and is no abort of it: CloseScope raises it }
  Drop := HostExceptionHeld;
  EndHostExceptionAbort;
  Aborted := False;
  if S.Limited then
  begin
    { the host's own parse of a data file that the memory limit refused (a --global value then falls back to its
      text, which the step does not let stand), or a refusal still waiting for a back edge or call when the step's code
      is done: no script can catch either any more, and disarming would drop the second, so the step ends as the spent
      limit does }
    if TakeDataRefused or MemoryRefusalOutstanding then EndOnMemoryRefusal;
    { the last look, as a step's entry has (CloseValues): a step whose native work ran past the deadline with nothing
      after it to look is stopped by it, not done, unless the host's exception ends it }
    if not Drop then ObserveStop(True);
    FSetupAborted := AbortOf(LimitAbortKind);
    Aborted := FSetupAborted <> gaNone;
    if Aborted then
    begin
      Ok := False;
      Err := AbortErrorMessage;
      { the file that spent it: a config's manifest, else the file the step was given }
      Spent := TakeAbortedSetUpFile;
      if Spent = '' then Spent := Path;
      { by its full path, as a module's error names it (a report shows it relative under --hide-paths) }
      if Spent <> '' then FSetupAbortFile := UnicodeString(ExpandHostFileName(Spent));
    end;
  end;
  { the work a step that a limit stopped left goes with it, as does that of a host exception or of a globals module
    that failed, unless steps have left work, which a failure leaves in place as an entry that throws does; a module
    that loads leaves its jobs to the entry }
  Drop := Aborted or ((Drop or (S.Limited and S.DiscardOnError and not Ok)) and not FStepsLeft);
  { each step runs whatever the one before it did: the discard calls the embedder's own Discard, which may raise }
  try
    if Drop then DiscardWork(VUndefined, Err, False);
  finally
    try
      { what the abort cut short loads again when the host sets up again, as a run's modules do (ADR 0242) }
      if Aborted then SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark)
      else if S.Limited and not S.Entry.Returned then SupersedeStoppedModules(S.EvaluationMark);
    finally
      if S.Limited then
      begin
        AuditHook := S.AuditHook;
        DisarmLimits;
        { a request that came after the last look is still the outer entry's, and stops what comes next }
        UnbindStop(S.Stop);
      end
      else if UnbindStop(S.Stop) then StopSuites;
      CloseScope(S.Entry);
    end;
  end;
end;

function TGocciaEngine.InjectModuleGlobals(const Path: UnicodeString; var Err: UnicodeString): Boolean;
var S: TSetUpScope; Use: TEngineUse;
begin
  NeedThread;
  FState.BeginUse(Use);
  try
    TakeHostError;
    { setup arms the engine's limits for the globals module and disarms them after: inside an entry (a host callback,
      such as a module provider) that would take the entry's own limits away, so it is refused before anything changes }
    if Busy then
    begin
      Err := EntryRefused('InjectModuleGlobals');
      Exit(False);
    end;
    if not HostReady(Err) then Exit(False);
    Result := False;
    { a globals module's code runs under the engine's limits, as an entry's does; the work one that failed left goes
      with it }
    BeginSetUp(S, True, True);
    { armed inside: a system without room for another thread refuses the deadline its timer }
    try
      Result := (not S.Limited or ArmLimits(False)) and Goccia.HostAPI.InjectModuleGlobals(Path, Err);
      S.Entry.Returned := True;
    finally
      EndSetUp(S, Path, Result, Err);
    end;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.DefineModuleManifestVirtualModules(const Path: UnicodeString; var Err: UnicodeString): Boolean;
var S: TSetUpScope; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    TakeHostError;
    if not HostReady(Err) then Exit(False);
    Result := False;
    BeginSetUp(S, True, False);
    try
      Result := (not S.Limited or ArmLimits(False)) and Goccia.HostAPI.DefineModuleManifestVirtualModules(Path, Err);
      S.Entry.Returned := True;
    finally
      EndSetUp(S, Path, Result, Err);
    end;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.CompileArtifact(const FileName: string; const Source: UnicodeString; out Bytes: TBytes;
  var R: TGocciaRunResult): Boolean;
var Kind: Integer; T: PFuncTemplate; IsModule, Unr: Boolean; Err, ErrName: UnicodeString; A: TGocciaArtifact; Use: TEngineUse;
begin
  BeginUse(Use);
  try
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
        R.ErrorFeature := ParseErrorFeature;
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
  finally
    FState.EndUse(Use);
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
  Result := EnterArtifact(ekRun, 'RunArtifact', FileName, Bytes);
end;

function TGocciaEngine.StartArtifact(const FileName: string; const Bytes: RawByteString): TGocciaRunResult;
begin
  Result := EnterArtifact(ekStart, 'StartArtifact', FileName, Bytes);
end;

function TGocciaEngine.EnterArtifact(Kind: TEntryKind; const Name: UnicodeString; const FileName: string;
  const Bytes: RawByteString): TGocciaRunResult;
var E: TEntry; Use: TEngineUse;
begin
  NeedThread;
  { refused before the artifact fields change: they are the outer entry's }
  if Busy then
  begin
    ReportEntryRefused(Result, Name);
    Exit;
  end;
  FState.BeginUse(Use);
  FArtifactEntry := True;
  FArtifactBytes := Bytes;
  E := Default(TEntry);
  E.Kind := Kind;
  E.FileName := FileName;
  try
    Result := Enter(E, Name);
  finally
    FArtifactEntry := False;
    FArtifactBytes := '';
    SetProvidedArtifact('', '', '');
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.CaptureAbortHandle: IGocciaAbortHandle;
begin
  NeedUsable;
  FNextRunAbort := NewRunAbortSignal;
  Result := FNextRunAbort;
end;

procedure TGocciaEngine.FollowStop(const AOuter: IRunAbortSignal);
begin
  FOuterStop := AOuter;
end;

procedure TGocciaEngine.LimitWithin(AEndsBy: QWord; const AAllowance: IGocciaInstructionBudget; AHeapShare: THeapShare);
var Use: TEngineUse;
begin
  if (FEndsBy > 0) or (FAllowance <> nil) or (FHeapShare <> nil) then
    raise ValueError(gvsRefused, 'The engine has the limits of the engine that it runs inside');
  FEndsBy := AEndsBy;
  FAllowance := AAllowance;
  FHeapShare := AHeapShare;
  if FHeapShare = nil then Exit;
  BeginUse(Use);
  try
    SetHeapShare(FHeapShare);
  finally
    FState.EndUse(Use);
  end;
end;

{ the engine's own budget or limit, and never without the allowance: an engine that has both is charged to both }
function TGocciaEngine.BudgetInForce: IGocciaInstructionBudget;
var Left, OwnLeft: Int64;
begin
  Result := FInstructionBudget;
  if FAllowance = nil then Exit;
  if (Result <> nil) and InstructionBudgetCharges(FAllowance, Result) then Exit(FAllowance);
  { the least that is left of a cap: a budget's limit of 0 is none, and so is a Left below 0 }
  Left := InstructionBudgetLeft(FAllowance);
  if Result <> nil then
  begin
    OwnLeft := InstructionBudgetLeft(Result);
    if (Left < 0) or ((OwnLeft >= 0) and (OwnLeft < Left)) then Left := OwnLeft;
    if Left < 0 then Left := 0 else Left := Max(1, Left);
    Exit(NewInstructionBudgetWithin(Left, [FAllowance, Result]));
  end;
  if (FMaxInstructions <= 0) or ((Left >= 0) and (FMaxInstructions >= Left)) then Exit(FAllowance);
  Result := NewInstructionBudgetWithin(FMaxInstructions, [FAllowance]);
end;

{ False when the end that the engine has (LimitWithin) has passed, or when the outer engine left it less memory than its
  set-up takes: the abort is recorded, and nothing of the step may run, a function of the host's included, which looks at
  no limit before it is called }
function TGocciaEngine.ArmLimits(AMeasures: Boolean): Boolean;
var Timeout, Left: Int64;
begin
  Timeout := FTimeoutMs;
  if FEndsBy > 0 then
  begin
    { past the end, the least that is a limit }
    Left := Max(1, Int64(FEndsBy) - Int64(GetTickMilliseconds));
    if (Timeout <= 0) or (Timeout > Left) then Timeout := Left;
  end;
  LimitsArm(Timeout, FMaxInstructions, AMeasures, BudgetInForce);
  if FEndsBy > 0 then
  begin
    LimitEndsBy(FEndsBy);
    if CompileStopDue(True) then Exit(False);
  end;
  Result := SetUpFitsShare;
end;

function TGocciaEngine.SetUpFitsShare: Boolean;
begin
  if (FHeapShare = nil) or FFitsShare then Exit(True);
  ApplyMemoryLimit;
  Result := HeapWithinCeiling;
  FFitsShare := Result;
  if not Result then EndOnMemoryRefusal;
end;

procedure TGocciaEngine.BindStop(var L: TStopLink; const AHandle: IRunAbortSignal);
begin
  L := Default(TStopLink);
  L.Signal := AHandle;
  if FOuterStop <> nil then
  begin
    L.Signal := NewRunAbortSignal;
    L.Outer := FOuterStop;
    L.Handle := AHandle;
  end;
  if L.Signal = nil then Exit;
  BeginRunAbort(L.Signal);
  if L.Handle <> nil then L.HandleInner := L.Handle.PassTo(L.Signal);
  if L.Outer <> nil then L.OuterInner := L.Outer.PassTo(L.Signal);
end;

{ whether a request came }
function TGocciaEngine.UnbindStop(var L: TStopLink): Boolean;
begin
  if L.Signal = nil then Exit(False);
  if L.Outer <> nil then L.Outer.PassTo(L.OuterInner);
  if L.Handle <> nil then L.Handle.PassTo(L.HandleInner);
  L := Default(TStopLink);
  Result := EndRunAbort;
end;

function TGocciaEngine.UsesJit: Boolean;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := JitRunsHere;
  finally
    FState.EndUse(Use);
  end;
end;

procedure TGocciaEngine.DropAbortHandle(const AHandle: IGocciaAbortHandle);
begin
  NeedThread;
  if not Busy and (AHandle = IGocciaAbortHandle(FNextRunAbort)) then FNextRunAbort := nil;
end;

{ a run the host cancelled through its abort handle, reported the same whenever the request was observed }
procedure ReportHostCancellation(var R: TGocciaRunResult);
begin
  R.Ok := False;
  R.Aborted := gaHostAbort;
  R.SandboxLimit := False;
  R.ErrorIsError := True;
  R.ErrorName := 'Error';
  R.ErrorText := SHostRunCancelled;
  R.ErrorMessage := R.ErrorText;
  R.ErrorFile := '';
  R.ErrorLine := 0;
  R.ErrorColumn := 0;
  R.ErrorSuggestion := '';
  R.ErrorFeature := '';
  R.ErrorStack := '';
  R.ErrorResolvedPath := '';
  R.HasResult := False;
  R.ResultText := '';
end;

{ ---- values as handles ---- }

function TGocciaEngine.GetValues: IGocciaValues;
var Err: UnicodeString; Use: TEngineUse;
begin
  NeedThread;
  if FValues = nil then
  begin
    BeginUse(Use);
    try
      Err := '';
      if not PrepareHost(Err) then raise ValueError(gvsRefused, Err);
      FTable := TGocciaValues.Create(FState, OpenValues, CloseValues);
      FValues := FTable;
    finally
      FState.EndUse(Use);
    end;
  end;
  Result := FValues;
end;

{ the value in the root on top, the entry's result or what it threw, to the host }
procedure TGocciaEngine.GiveHandles(var R: TGocciaRunResult);
begin
  if R.Ok then
  begin
    if R.HasResult then R.Value := Values.FromRaw(RootAt(TempTop - 1));
    if R.HasResult and not FResultIgnored then NoteGiven(RootAt(TempTop - 1));
    FGiven := R.Value;
  end
  else if R.Aborted = gaNone then
  begin
    R.Thrown := Values.FromRaw(RootAt(TempTop - 1));
    NoteGiven(RootAt(TempTop - 1));
    FGiven := R.Thrown;
  end;
end;

{ the result became a stop request's }
procedure TGocciaEngine.DropHandles(var R: TGocciaRunResult);
begin
  if FGiven.IsSet then FTable.DropGiven(FGiven);
  FGiven := Default(TGocciaHandle);
  R.Value := FGiven;
  R.Thrown := FGiven;
end;

{ the error of an entry that a limit or a stop request ended }
function AbortError(const R: TGocciaRunResult): EGocciaValueError;
begin
  case R.Aborted of
    gaTimeout: Result := LimitError(gvsTimeout, R.ErrorName, R.ErrorText, False);
    gaInstructionLimit: Result := LimitError(gvsInstructionLimit, R.ErrorName, R.ErrorText, False);
    gaMemoryLimit: Result := LimitError(gvsMemoryLimit, R.ErrorName, R.ErrorText, False);
    gaHostAbort: Result := LimitError(gvsStopped, R.ErrorName, R.ErrorText, R.SandboxLimit);
  else
    Result := ValueError(gvsRefused, R.ErrorMessage);
  end;
end;

function CancelledError: EGocciaValueError;
var R: TGocciaRunResult;
begin
  R := Default(TGocciaRunResult);
  ReportHostCancellation(R);
  Result := AbortError(R);
end;

{ a use of a handle from outside an entry, as an entry of its own. One that runs script is a call (CallEntry) but for its
  result; the others only allocate, under the memory limit. While a test or benchmark engine's limits are its suites'
  (FSuiteLimits), they are the use's too; it leaves what is ready to the suites either way }
function TGocciaEngine.OpenValues(ARunsScript: Boolean): Boolean;
var Refusal: EGocciaValueError; Late: Boolean;
begin
  if ARunsScript and FNoScript then
    raise ValueError(gvsRefused, 'No script can run while the engine asks the host for its work or drops it');
  if FState.Entries > 0 then Exit(False);
  Result := True;
  OpenScope(FValuesScope);
  Refusal := nil;
  try
    Refusal := BeginValues(ARunsScript);
    FValuesScope.Returned := True;
  finally
    if (Refusal <> nil) or not FValuesScope.Returned then
      try
        try
          LeaveValues(Late);
        finally
          CloseScope(FValuesScope);
        end;
      except
        Refusal.Free;
        raise;
      end;
  end;
  if Refusal <> nil then raise Refusal;
end;

{ why the use cannot start, nil when it has }
function TGocciaEngine.BeginValues(ARunsScript: Boolean): EGocciaValueError;
var R: TGocciaRunResult; Err: UnicodeString;
begin
  Result := nil;
  if not ARunsScript then
  begin
    ApplyMemoryLimit;
    if not FSuiteLimits then LimitsArm(0, 0);
    if not SetUpFitsShare then Exit(LimitError(gvsMemoryLimit, AbortErrorName, AbortErrorMessage, False));
    Exit;
  end;
  { a captured abort handle binds after the set-up and is looked at before anything runs, as an entry's is (RunEntered);
    it stays for the entry it was captured for }
  Err := '';
  if not PrepareHost(Err) then Exit(ValueError(gvsRefused, Err));
  BindStop(FValuesStop, FNextRunAbort);
  if RunAbortRequested then Exit(CancelledError);
  if FSuiteLimits then
  begin
    ApplyEntrySettings;
    Exit;
  end;
  if not BeginStep(R, not FTestMode and not FBenchMode) then Exit(AbortError(R));
  try
    if ArmLimits(FMeasureInstructions) then Exit;
    Result := FTable.ScriptError;
  except
    LeaveStep;
    raise;
  end;
  { its time was over before the use began }
  LeaveStep;
end;

{ a stop request that came between a test or benchmark file and its suites ends them too }
procedure TGocciaEngine.StopSuites;
begin
  HostAbort(SHostRunCancelled);
  Pending := VUndefined;
end;

{ the end of a use's limits and of its abort handle; ALate: the handle has a request. One that comes between a test or
  benchmark file and its suites ends them too, whose limits its end would disarm }
procedure TGocciaEngine.LeaveValues(out ALate: Boolean);
begin
  ALate := False;
  try
    if not FSuiteLimits then DisarmLimits;
  finally
    ALate := UnbindStop(FValuesStop);
    if ALate and FSuiteLimits then StopSuites;
  end;
end;

function TGocciaEngine.CloseValues(ARunsScript, AReturned: Boolean): EGocciaValueError;
var R: TGocciaRunResult; Late, Aborted, Stepping, Complete: Boolean; Error: EGocciaValueError;
begin
  Error := nil;
  Complete := False;
  Late := False;
  Aborted := False;
  Stepping := ARunsScript and not FTestMode and not FBenchMode;
  { set again once the work below is done: an exception of the host's can leave that too }
  FValuesScope.Returned := False;
  try
    try
      if not ARunsScript then
      begin
        { a script gets the refusal of what it made at its next call }
        if AReturned and not FSuiteLimits and (AbortKind = 0) and MemoryRefusalOutstanding then
        begin
          ThrowMemoryLimit;
          Error := FTable.ScriptError;
        end;
      end
      else
        try
          FStepReported := False;
          if AReturned then
          begin
            if Stepping then RunReadyCallbacks(True);
            RaiseHostException;
            ObserveStop(True);
            if AbortKind <> 0 then Error := FTable.ScriptError;
          end;
          FStepReported := AReturned;
        finally
          Aborted := AbortKind <> 0;
          if not FSuiteLimits then LeaveStep;
        end;
    finally
      LeaveValues(Late);
    end;
    if AReturned and ARunsScript then
    begin
      { a request that came after the last look (RunEntered) }
      if Late and not Aborted then
      begin
        FreeAndNil(Error);
        if not FSuiteLimits then DropCancelled;
        Error := CancelledError;
      end;
      { whether work is left, for the marks of the next entry (TakeMarks) }
      if Stepping then ReportPending(R);
    end;
    FValuesScope.Returned := AReturned;
    Complete := True;
  finally
    if not Complete then FreeAndNil(Error);
    CloseScope(FValuesScope);
  end;
  Result := Error;
end;

function TGocciaEngine.Enter(const E: TEntry; const Name: UnicodeString): TGocciaRunResult;
var S: TEntryScope;
begin
  NeedThread;
  if Busy then
  begin
    ReportEntryRefused(Result, Name);
    Exit;
  end;
  try
    if (E.Kind <> ekRun) and (FTestMode or FBenchMode) then
    begin
      { its limits and what its callbacks throw belong to the suites }
      Result := Default(TGocciaRunResult);
      Result.ErrorMessage := Name + ' cannot be called on a test or benchmark engine';
      { the abort handle was for this entry }
      FNextRunAbort := nil;
      Exit;
    end;
    OpenScope(S);
    try
      if E.Refusal = '' then Result := RunEntered(E)
      else
      begin
        Result := Default(TGocciaRunResult);
        Result.ErrorMessage := E.Refusal;
        FNextRunAbort := nil;
      end;
      if E.Kind <> ekRun then ReportPending(Result);
      S.Returned := True;
      FGiven := Default(TGocciaHandle);
    finally
      { an exception took the place of the result }
      if FGiven.IsSet then
      begin
        FValues.Release(FGiven);
        FGiven := Default(TGocciaHandle);
      end;
      CloseScope(S);
    end;
  finally
    { it was for this entry, however that ended }
    FResultIgnored := False;
  end;
end;

function TGocciaEngine.Run(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
var E: TEntry;
begin
  E := Default(TEntry);
  E.Kind := ekRun;
  E.FileName := FileName;
  E.Source := Source;
  Result := Enter(E, 'Run');
end;

function TGocciaEngine.Start(const FileName: string; const Source: UnicodeString): TGocciaRunResult;
var E: TEntry;
begin
  E := Default(TEntry);
  E.Kind := ekStart;
  E.FileName := FileName;
  E.Source := Source;
  Result := Enter(E, 'Start');
end;

{ why a call cannot take its values, '' when it can: more of them than the root stack has room for beside what the call
  itself needs, or values of a clone whose engine its set-up replaces (FinishClonedHost) }
function TGocciaEngine.CallRefusal(ArgCount: Integer): UnicodeString;
begin
  Result := '';
  if TempTop + ArgCount > TEMP_ROOTS_MAX div 2 then
    Result := 'Call cannot pass ' + UnicodeString(IntToStr(ArgCount)) + ' arguments'
  else if FClonePending and not SameHostSettings(HostSettings, FTemplate.Settings) then
    Result := 'Call cannot use a value from before the engine was set up: a setting its template fixes has changed ' +
      'since, so call PrepareHost first and read the function after it';
end;

function TGocciaEngine.Call(F, This: TValue; const Args: array of TValue; out Value: TValue): TGocciaRunResult;
var E: TEntry; I: Integer; Use: TEngineUse;
begin
  BeginUse(Use);
  Value := VUndefined;
  E := Default(TEntry);
  E.Kind := ekCall;
  E.Base := TempTop;
  try
    E.Refusal := CallRefusal(Length(Args));
    if E.Refusal = '' then
    begin
      E.ArgCount := Length(Args);
      PushRoot(VUndefined);
      PushRoot(F);
      PushRoot(This);
      for I := 0 to High(Args) do PushRoot(Args[I]);
    end;
    Result := Enter(E, 'Call');
  finally
    if TempTop > E.Base then Value := RootAt(E.Base);
    PopRoots(TempTop - E.Base);
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.Call(const F, This: TGocciaHandle; const Args: array of TGocciaHandle): TGocciaRunResult;
var E: TEntry; I: Integer; V: IGocciaValues; Use: TEngineUse;
begin
  V := Values;
  BeginUse(Use);
  E := Default(TEntry);
  E.Kind := ekCall;
  E.Handles := True;
  E.Base := TempTop;
  try
    E.Refusal := CallRefusal(Length(Args));
    if E.Refusal = '' then
    begin
      E.ArgCount := Length(Args);
      PushRoot(VUndefined);
      PushRoot(V.ToRaw(F));
      PushRoot(V.ToRaw(This));
      for I := 0 to High(Args) do PushRoot(V.ToRaw(Args[I]));
    end;
    Result := Enter(E, 'Call');
  finally
    PopRoots(TempTop - E.Base);
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.RunPending(TimeoutMs: Int64): TGocciaRunResult;
var E: TEntry;
begin
  E := Default(TEntry);
  E.Kind := ekPending;
  E.TimeoutMs := TimeoutMs;
  Result := Enter(E, 'RunPending');
end;

procedure TGocciaEngine.NeedWakeSignal;
begin
  if FWakeSignal <> nil then Exit;
  FWakeSignal := TWakeSignal.Create;
  FWake := FWakeSignal;
end;

function TGocciaEngine.WakeHandle: IGocciaWakeHandle;
begin
  NeedUsable;
  NeedWakeSignal;
  Result := FWake;
end;

function TGocciaEngine.RunTests(var Json, Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
var S: TEntryScope;
begin
  NeedThread;
  FLateError := '';
  if Busy then
  begin
    Json := '';
    Aborted := gaNone;
    Err := EntryRefused('RunTests');
    Exit(False);
  end;
  OpenScope(S);
  try
    Result := RunTestsEntered(Json, Err, Aborted);
    S.Returned := True;
  finally
    CloseScope(S);
  end;
end;

function TGocciaEngine.RunBenchmarks(Deterministic: Boolean; out Entries: TGocciaBenchEntries; out Total: Integer;
  out DurationNanoseconds: Int64; var Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
var S: TEntryScope;
begin
  NeedThread;
  if Busy then
  begin
    Entries := nil;
    Total := 0;
    DurationNanoseconds := 0;
    Aborted := gaNone;
    Err := EntryRefused('RunBenchmarks');
    Exit(False);
  end;
  OpenScope(S);
  try
    Result := RunBenchmarksEntered(Deterministic, Entries, Total, DurationNanoseconds, Err, Aborted);
    S.Returned := True;
  finally
    CloseScope(S);
  end;
end;

function TGocciaEngine.RunEntryKind(const E: TEntry): TGocciaRunResult;
begin
  case E.Kind of
    ekCall: Result := CallEntry(E);
    ekPending: Result := PendingEntry(E);
  else
    Result := RunEntry(E);
  end;
end;

procedure TGocciaEngine.ReportSetUpFailure(out R: TGocciaRunResult; const Err: UnicodeString);
begin
  R := Default(TGocciaRunResult);
  R.ErrorMessage := Err;
  { work the host source holds from before does not outlive the failed entry }
  FNoScript := True;
  try
    DiscardEmbedderWork;
  finally
    FNoScript := False;
  end;
  ReportSharedCount(R);
end;

{ under the cancellation, as an abort the run observed is discarded: an audit or a ceiling the discard reports does not
  replace it }
procedure TGocciaEngine.DropCancelled;
begin
  HoldHostCancellation;
  try
    DiscardWork(VUndefined, SHostRunCancelled, False);
    SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
  finally
    DisarmLimits;
  end;
end;

function TGocciaEngine.RunEntered(const E: TEntry): TGocciaRunResult;
var Signal: IRunAbortSignal; Stop: TStopLink; Requested, Started: Boolean; Err: UnicodeString;
begin
  { a run that never starts (a request before it, a host that cannot be set up) has had no audit failure either }
  FAuditDeliveryFailed := False;
  ForgetHostException;
  Signal := FNextRunAbort;
  if (Signal = nil) and (FOuterStop = nil) then
  begin
    Result := RunEntryKind(E);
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
    { a setup that failed is the entry's failure, with the handle never bound }
    ReportSetUpFailure(Result, Err);
    Exit;
  end;
  Started := False;
  BindStop(Stop, Signal);
  try
    if not RunAbortRequested then
    begin
      Started := True;
      Result := RunEntryKind(E);
    end
    else
    begin
      { a run cancelled before it started: nothing ran, and a shared budget's count is the job's so far }
      Result := Default(TGocciaRunResult);
      ReportSharedCount(Result);
    end;
  finally
    Requested := UnbindStop(Stop);
  end;
  if Requested and (Result.Aborted = gaNone) then
  begin
    { a request that came after the run's own last check: the run is reported cancelled, so what it left (a job a
      throwing entry queued, a timer) is discarded as after any abort, not run by the next entry, and the module
      evaluations it left unfinished load again, as a cancellation's do. A run cancelled before it started made
      nothing, and what earlier runs left stays. }
    if Started then DropCancelled;
    ReportHostCancellation(Result);
    DropHandles(Result);
    if E.Kind = ekCall then TempRoots[E.Base] := VUndefined;
  end;
  { an audit that failed while a script error's work was discarded did not end the run }
  if Result.Aborted <> gaHostAbort then FAuditDeliveryFailed := False;
end;

{ the JavaScript host environment, before the first entry's code: a provider that does not load fails the entry with its
  error, in R. The read policy judges a config's as the script's reads, not the command line's }
function TGocciaEngine.LoadEnvironment(var R: TGocciaRunResult): Boolean;
var Compiled: Boolean; EnvAbort, EnvMark: Integer; EnvEvaluationMark: Int64; EnvRules: TLoadRules;
  EnvAbortName, EnvAbortMessage: UnicodeString; LoadFailed: TModuleLoadFailure;
begin
  if (FHostEnvironment = '') or FEnvLoaded then Exit(True);
  EnvAbort := 0;
  Compiled := False;
  if FHostEnvironmentGuest then SetGuestLoads(True);
  try
    EnvMark := ModuleCount;
    EnvEvaluationMark := ModuleEvaluationStartMark;
    EnvRules := SetHostLoadRules(lrHostEnvironment);
    try
      { the provider module's code runs under the run's limits, as the entry's does, its frame bound included }
      Compiled := ArmLimits(False);
      SetMaxFrames(FMaxFrames);
      if Compiled then Compiled := LoadHostEnvironment;
    finally
      SetHostLoadRules(EnvRules);
      { a refusal still waiting when the provider's code is done: disarming would drop it (EndSetUp) }
      if MemoryRefusalOutstanding then EndOnMemoryRefusal;
      EnvAbort := AbortKind;
      { the abort's error, read while the limits are still in force }
      if EnvAbort <> 0 then
      begin
        EnvAbortName := AbortErrorName;
        EnvAbortMessage := AbortErrorMessage;
        R.SandboxLimit := AbortedAtCeiling;
      end;
      { each step runs whatever the one before it did (the discard calls the embedder's own Discard, which may
        raise) }
      try
        if (EnvAbort <> 0) or not Compiled then DiscardWork(Pending);
      finally
        try
          { an abort is not the provider's own failure, and the provider is the host's setup, not the run's code:
            what the abort cut short loads again on the next run }
          if EnvAbort <> 0 then SupersedeAbortedModules(EnvMark, EnvEvaluationMark);
        finally
          DisarmLimits;
        end;
      end;
    end;
  finally
    SetGuestLoads(False);
  end;
  Result := Compiled and (EnvAbort = 0);
  if Result then Exit;
  PushRoot(Pending);
  Pending := VUndefined;
  R.Aborted := AbortOf(EnvAbort);
  ReportSharedCount(R);
  { an abort reports its own error, as the entry's does }
  if EnvAbort <> 0 then
  begin
    R.ErrorMessage := EnvAbortName + ': ' + EnvAbortMessage;
    R.ErrorName := EnvAbortName;
    R.ErrorText := EnvAbortMessage;
    { the provider spent it, not the entry: a report names its file (Goccia.CLI.FileEngine SetupAbortOf) }
    R.ErrorFile := UnicodeString(ExpandHostFileName(FHostEnvironment));
  end
  else
  begin
    R.ErrorMessage := ThrownText(RootAt(TempTop - 1));
    if R.ErrorMessage = '' then R.ErrorMessage := 'uncaught exception';
    Pending := VUndefined;
    if not DescribeThrown(RootAt(TempTop - 1), R) and DescribeLoadFailure(RootAt(TempTop - 1), LoadFailed) then
      LocateLoadFailure(LoadFailed, '', '', R);
  end;
  { a host environment the abort handle cancelled reads as any cancelled run }
  if (EnvAbort = 4) and (HostAbortMessage = SHostRunCancelled) then ReportHostCancellation(R);
  PopRoots(1);
  Pending := VUndefined;
end;

function TGocciaEngine.RunEntry(const E: TEntry): TGocciaRunResult;
var Kind, Phase, I, ScriptId: Integer; T: PFuncTemplate; FileName: string;
  Err, EntryKey, FailedKey, Source, ScriptName: UnicodeString; FailedFile: string;
  Thrown, Completion, Imports: TValue; Start: Int64; ImportsRecord: TObject;
  Steps, Compiled, Waits, Finished, Rooted, Reported: Boolean;
begin
  Result := Default(TGocciaRunResult);
  FileName := E.FileName;
  Source := E.Source;
  Steps := E.Kind = ekStart;
  EntryKey := EntryKeyOf(FileName);
  { whose the error is: this entry's, unless one of an earlier step that a run ends fails }
  FailedKey := EntryKey;
  FailedFile := FileName;
  Err := '';
  if not PrepareHost(Err) then
  begin
    ReportSetUpFailure(Result, Err);
    Exit;
  end;
  FinishSupersede;
  FStepEvaluationMark := ModuleEvaluationStartMark;
  TakeMarks;
  { until ReportPending says what the step left, also when an exception keeps it from that }
  if Steps then FStepsLeft := True;
  ApplyEntrySettings;
  { the root's real path as it is now }
  InstallReadPolicy;
  FRunFile := FileName;
  TakeResolveCandidate;
  SetStepping(Steps);
  if not LoadEnvironment(Result) then Exit;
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
  Reported := False;
  Rooted := False;
  Waits := False;
  { what the callbacks that run here throw is RunPending's to return }
  if Steps then JobErrorsToHost := True;
  try
    Compiled := ArmLimits(FMeasureInstructions);
    StartRunTimers;
    { the completion value, rooted through the event loop; the value a failed run threw, kept there for the
      discard }
    PushRoot(VUndefined);
    Rooted := True;
    Start := GetNanoseconds;
    { an opcode or compile profile compiles the entry as it would be compiled to keep its value, whatever the
      report's form, so the code it counts does not depend on --output or --print }
    if Compiled and FArtifactEntry then
    begin
      ScriptImportSource := '';
      Compiled := LoadEntryArtifact(FileName, T, EntryKey, Result);
    end
    else if Compiled then
      Compiled := RunHoistedMocks(FileName) and HostCompileEntry(Source, UnicodeString(FileName), Kind, T,
        Result.IsModule, Err, (FResultForm <> grfNone) or FProfileOpcodes or (TGocciaCompileProfiler.Instance <> nil),
        ProvidedEntryName(EntryKey, UnicodeString(FileName)));
    Result.CompileNanoseconds := GetNanoseconds - Start;
    if not Compiled then
    begin
      RaiseHostException;
      if AbortKind <> 0 then
      begin
        { the run's limits stopped the compile: the run reports the abort as one met while running does, and
          nothing of the entry ran }
        Result.ErrorMessage := AbortErrorName + ': ' + AbortErrorMessage;
        ReportEntryAbort(Result);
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
        Result.ErrorFeature := ParseErrorFeature;
      end;
      { a bytecode file that did not load reports what LoadEntryArtifact wrote }
      ReportSharedCount(Result);
      Reported := True;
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
    { a run that fails on the rejections it leaves fails on its result's too }
    if (FResultForm = grfValue) and (Steps or Assigned(FOnUnhandledRejection)) then
    begin
      ResultInRoot;
      if Result.IsModule then FResultFrom := rfModule;
    end;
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
        Result.Ok := RunModuleFile(EntryKey, Phase);
        if not Steps then Result.Ok := Result.Ok and RunToEnd(FailedKey, FailedFile)
        else
        begin
          { reported from here, now or once it stops waiting }
          PushRoot(TakeEntryEvaluation);
          FResultRoot := TempTop - 1;
          MarkRejectionHandled(RootAt(TempTop - 1));
          Result.Ok := RunReadyCallbacks(Result.Ok);
          if Result.Ok then
            case PromiseStatus(RootAt(TempTop - 1), Thrown) of
              0: Waits := True;
              2:
                begin
                  Pending := Thrown;
                  Result.Ok := False;
                end;
            end;
          if Waits then AddWaiting(EntryKey, FileName, nil, nil, RootAt(TempTop - 1));
          PopRoots(1);
        end;
      finally
        ModuleWarningEntry := '';
      end;
      Completion := EntryCompletion;
      PopRoots(1);
      PushRoot(Completion);
      if FResultFrom = rfModule then
        if Waits then FResultFrom := rfNone else ResultInRoot;
      SetEntryCompletionWanted(False);
    end
    else
    begin
      Completion := VUndefined;
      Result.Ok := True;
      { an explicit Script's imports: their graph linked and evaluated first, then bound as its globals }
      if ScriptImportSource <> '' then
      begin
        { a failed import is located where the Script's other errors are: at the name it was run under, and for a
          bytecode file at EntryKey, the file's path with its source's extension (#3614) }
        if FArtifactEntry then ScriptName := '' else ScriptName := UnicodeString(FileName);
        Result.Ok := StartScriptImports(EntryKey, ScriptName, ScriptId, ScriptImportSource, Imports, ImportsRecord);
        PushRoot(Imports);
        if Steps then
        begin
          MarkRejectionHandled(TakeEntryEvaluation);
          Result.Ok := RunReadyCallbacks(Result.Ok);
          Waits := Result.Ok and (PromiseStatus(RootAt(TempTop - 1), Completion) = 0);
          if Waits then AddWaiting(EntryKey, FileName, T, ImportsRecord, RootAt(TempTop - 1));
        end
        else if Result.Ok and (PromiseStatus(Imports, Completion) = 0) then
          Result.Ok := RunToEnd(FailedKey, FailedFile) and not EndEntryWait;
        if Result.Ok and not Waits then Result.Ok := FinishScriptImports(RootAt(TempTop - 1), ImportsRecord);
        PopRoots(1);
        Completion := VUndefined;
      end;
      if Result.Ok and not Waits then Result.Ok := RunScriptRes(T, Completion);
      { nothing allocates between the run's return and the push }
      PopRoots(1);
      PushRoot(Completion);
      { the Script's top level has run, or never will, and nothing enters it again: its compiled code goes (ADR 0430).
        A Script that waits on its imports has not run yet; RunWaiting releases its code after its run }
      if not Waits then ReleaseScriptCode(T);
      if Steps then Result.Ok := RunReadyCallbacks(Result.Ok)
      else Result.Ok := Result.Ok and RunToEnd(FailedKey, FailedFile);
    end;
    if not Steps then
    begin
      { an error that a callback of an earlier step threw and no RunPending returned }
      if Result.Ok and not FTestMode and not FBenchMode and TakeJobError(Thrown) then
      begin
        Pending := Thrown;
        Result.Ok := False;
      end;
      if Result.Ok and RejectionsFail and TakeFirstRejection(HoldsPromise, Thrown) then
      begin
        Pending := Thrown;
        Result.Ok := False;
      end;
      if not Result.Ok and (AbortKind = 0) then
      begin
        if (FResultFrom = rfRoot) and Assigned(FOnUnhandledRejection) then TellOfResult;
        if FResultForm = grfValue then NoteGiven(Pending);
      end;
      { what a run left rejected goes with it, reported or not: a later run on this engine (a REPL's next input) is not
        blamed for it. A promise that the host gets, holds or held before stays }
      if FFailOnUnhandledRejection then DiscardRejections(HoldsPromise)
      else if RejectionsCount then ForgetRejections(HoldsPromise)
      else ForgetRejections(nil);
      { an entry module still waiting once nothing is left to settle it failed (a static import that never came, or
        GocciaScript's await of a promise that never settles); a rejection nothing handled comes first }
      if Result.Ok and Result.IsModule and EntryEvaluationPending then
      begin
        if not EndEntryWait then Pending := MakeError(TypeErrorProto, 'await: Promise did not settle');
        Result.Ok := False;
      end;
    end;
    if Result.Ok and not Waits and (FResultForm = grfValue) then Result.HasResult := True
    else if Result.Ok and not Waits and (FResultForm <> grfNone) then
    begin
      Result.Ok := ResultText(FResultForm, MemoryInForce, Result.ResultText);
      Result.HasResult := Result.Ok;
      if Steps then Result.Ok := RunReadyCallbacks(Result.Ok);
    end;
    Result.ExecuteNanoseconds := GetNanoseconds - Start;
    ReportEntryError(Result, FailedKey, FailedFile);
    if FResultForm = grfValue then GiveHandles(Result);
    Finished := True;
    Reported := True;
  finally
    { each step runs whatever the one before it did: the discard calls the embedder's own HasPending and Discard,
      which may raise, and the steps after it (the abort's modules, the hooks, the root, the limits) still run; the
      exception goes on to the embedder once they have }
    FResultFrom := rfNone;
    { a run that failed must not fail the calls and steps after it too: the event loop looks at this promise }
    TakeEntryEvaluation;
    try
      if Steps and not Reported then TakeLateStop;
      { a run that failed or aborted takes the work it left pending with it, work the host queued before it and work
        its host environment started included: the engine's next run is not blamed for it, and an aborted script
        never runs again. So does an entry that did not compile, or that the limits stopped while it compiled. A step's
        entry that threw keeps it, for the host's next step }
      if (AbortKind <> 0) or not (Result.Ok and Reported or Steps) then
        if Rooted then DiscardWork(RootAt(TempTop - 1))
        else DiscardWork(VUndefined);
    finally
      if Steps then JobErrorsToHost := False;
      try
        { the module evaluations an abort of any kind cut short load again on a later run (ADR 0242), finished ones
          stay, and so does it after an exception of the host's, which has no error of the script's to leave in them; a
          run that failed on its own throw leaves its error in them (DiscardFailedRunWork), as ECMA-262 does. It reads
          the abort, which DisarmLimits clears }
        if (AbortKind <> 0) or not (Reported or Steps) then SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark)
        else if not Reported then SupersedeCutStep;
      finally
        ProfileStop;
        SetProvidedSource('', '');
        ClearParsedEntryModule;
        if Rooted then PopRoots(1);
        { a test or benchmark file whose entry ran to its end keeps its limits for its suites (RunTests and
          RunBenchmarks disarm them); every other end disarms them here, an exception a host callback raised
          included }
        if not Finished or (AbortKind <> 0) or (not FTestMode and not FBenchMode) then DisarmLimits
        else
        begin
          StopInstructionMeasurement;
          FSuiteLimits := True;
        end;
        { the modules that still wait are the steps', and so may the imports be that wait for one }
        if not Steps and (FWaitingCount = 0) and not ImportsWaiting then FStepsLeft := False;
      end;
    end;
  end;
end;

{ ---- steps (ADR 0359) ---- }

function TGocciaEngine.CallEntry(const E: TEntry): TGocciaRunResult;
var V: TValue;
begin
  if not BeginStep(Result) then Exit;
  try
    Result.Ok := ArmLimits(FMeasureInstructions) and
      CallValue(RootAt(E.Base + 1), RootAt(E.Base + 2), @TempRoots[E.Base + 3], E.ArgCount, V);
    if Result.Ok then TempRoots[E.Base] := V;
    if E.Handles or (FResultForm = grfValue) then
    begin
      FResultFrom := rfRoot;
      FResultRoot := E.Base;
    end;
    Result.Ok := RunReadyCallbacks(Result.Ok);
    if Result.Ok and (E.Handles or (FResultForm = grfValue)) then Result.HasResult := True
    else if Result.Ok and (FResultForm <> grfNone) then
    begin
      PushRoot(RootAt(E.Base));
      Result.Ok := ResultText(FResultForm, MemoryInForce, Result.ResultText);
      Result.HasResult := Result.Ok;
      PopRoots(1);
      { the conversion runs script, whose promise callbacks are this call's }
      Result.Ok := RunReadyCallbacks(Result.Ok);
    end;
    PushRoot(VUndefined);
    EndStep(Result, '', FRunFile);
    if not Result.Ok then TempRoots[E.Base] := RootAt(TempTop - 1);
    TempRoots[TempTop - 1] := RootAt(E.Base);
    if E.Handles or (FResultForm = grfValue) then GiveHandles(Result);
    PopRoots(1);
  finally
    FResultFrom := rfNone;
    LeaveStep;
  end;
end;

function TGocciaEngine.PendingEntry(const E: TEntry): TGocciaRunResult;
var Key: UnicodeString; FileName: string; Wait: Int64;
begin
  if not BeginStep(Result) then Exit;
  Key := '';
  FileName := FRunFile;
  { an entry that stopped waiting in a call or a run is ready, and so is a rejection to tell the host of }
  if AnyWaiting(True) or (Assigned(FOnUnhandledRejection) and RejectionLeft(HoldsPromise)) then Wait := 0
  else Wait := E.TimeoutMs;
  try
    NeedWakeSignal;
    { the errors held for this call come first, one at a time, then those of the turn }
    Result.Ok := ArmLimits(FMeasureInstructions) and not TakeHeldError and
      WaitForPendingWork(Wait, FWakeSignal, FDeterministic);
    FStepStart := GetNanoseconds;
    Result.Ok := Result.Ok and RunTurn and RunWaiting(Key, FileName) and not TakeHeldError;
    PushRoot(VUndefined);
    EndStep(Result, Key, FileName);
    if FResultForm = grfValue then GiveHandles(Result);
    PopRoots(1);
  finally
    LeaveStep;
  end;
end;

{ Stepping False: for a use of a handle on a test or benchmark engine, which has no steps }
function TGocciaEngine.BeginStep(var R: TGocciaRunResult; Stepping: Boolean): Boolean;
var Err: UnicodeString;
begin
  R := Default(TGocciaRunResult);
  Err := '';
  Result := PrepareHost(Err);
  if not Result then
  begin
    ReportSetUpFailure(R, Err);
    Exit;
  end;
  FStepReported := False;
  FinishSupersede;
  FStepEvaluationMark := ModuleEvaluationStartMark;
  TakeMarks;
  if Stepping then FStepsLeft := True;
  ApplyEntrySettings;
  SetStepping(Stepping);
  if (FHostEnvironment <> '') and not FEnvLoaded then InstallReadPolicy;
  Result := LoadEnvironment(R);
  if not Result then Exit;
  R.Compiled := True;
  SetMaxFrames(FMaxFrames);
  if FProfileOpcodes or FProfileFunctions then ProfileStart(FProfileOpcodes, FProfileFunctions);
  FStepStart := GetNanoseconds;
end;

{ the outcome in R, the value a failed step threw in the root on top }
procedure TGocciaEngine.EndStep(var R: TGocciaRunResult; const EntryKey: UnicodeString; const FileName: string);
begin
  R.ExecuteNanoseconds := GetNanoseconds - FStepStart;
  ReportEntryError(R, EntryKey, FileName);
  { a call that a limit or a stop request ended has no value }
  if R.Aborted <> gaNone then TempRoots[TempTop - 1] := VUndefined;
  FStepReported := True;
end;

{ an entry that an exception of the host's ends has no result to report a stop request or a passed deadline in, which
  drop the work all the same }
procedure TGocciaEngine.TakeLateStop;
begin
  ObserveStop(True);
  Pending := VUndefined;
end;

{ (while the exception that ended a step in the middle goes on to the host) what the step cut: a module's evaluation
  starts again, and a request does not wait for what is not coming }
procedure TGocciaEngine.SupersedeCutStep;
begin
  if (ExceptObject <> nil) and (ExceptObject is EOutOfMemory) then FetchStepRefused;
  SupersedeStoppedModules(FStepEvaluationMark);
end;

procedure TGocciaEngine.LeaveStep;
begin
  { each step runs whatever the one before it did, as at the end of RunEntry }
  try
    if not FStepReported then TakeLateStop;
    if AbortKind <> 0 then DiscardWork(VUndefined);
  finally
    try
      if AbortKind <> 0 then SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark)
      else if not FStepReported then SupersedeCutStep;
    finally
      ProfileStop;
      DisarmLimits;
    end;
  end;
end;

{ MaxMemory, or the default }
function TGocciaEngine.MemoryInForce: Int64;
begin
  if FMaxMemory > 0 then Result := FMaxMemory else Result := DefaultHeapCeiling;
end;

procedure TGocciaEngine.ApplyMemoryLimit;
begin
  HeapLimitTo(MemoryInForce);
end;

{ the async context between entries, and the host's callbacks as they are now }
procedure TGocciaEngine.ApplyHostHooks;
begin
  KeepAsyncContext;
  SetConsoleSink(FOnConsole);
  ApplyRejectionSink;
  if Assigned(FAuditSink) then AuditHook := AuditFromScript else AuditHook := nil;
end;

procedure TGocciaEngine.ApplyEntrySettings;
begin
  ApplyMemoryLimit;
  ApplyHostHooks;
  SetActiveProfile(FProfile);
  SetStackPathRoot(FDiagnosticPathRoot);
  SetJSModuleSources(FJSModuleSources);
  { coverage: the run's code compiled with a line for every source line, and run through the coverage hook }
  CompileCoverage := FCoverage;
  CoverageOn := FCoverage;
  ClocksFollowTimers := FVirtualTimers;
end;

{ what an abort drops starts here: at this entry, or at the first of the steps whose work is still left }
procedure TGocciaEngine.TakeMarks;
begin
  if FStepsLeft then Exit;
  FWeakCleanupMark := WeakCleanupMark;
  FRunModuleMark := ModuleCount;
  FRunEvaluationStartMark := ModuleEvaluationStartMark;
  FModuleEvaluationMark := ModuleEvaluationMark;
end;

{ the timers' clock and the requests' time as a step has them, or as a run does. A stop request that is already there
  refuses the call; it ends the entry too, whose timers go with it }
procedure TGocciaEngine.SetStepping(On: Boolean);
begin
  FStepping := On;
  SetFetchOutlivesCall(On);
  if FTimersStopped then RecoverTimers;
  FTimersStopped := False;
  if FDeterministic then On := False;
  if On = FPaced then Exit;
  if SetTimersPaced(On) then FPaced := On
  else Pending := VUndefined;
end;

{ what a failed entry left. The host's Discard is a part of it }
procedure TGocciaEngine.DropFailedWork(Thrown: TValue; const FailText: UnicodeString; HasThrown: Boolean);
begin
  FNoScript := True;
  try
    DiscardFailedRunWork(FWeakCleanupMark, FModuleEvaluationMark, Thrown, FailText, HasThrown);
  finally
    FNoScript := False;
  end;
end;

procedure TGocciaEngine.DiscardWork(Thrown: TValue; const FailText: UnicodeString; HasThrown: Boolean);
begin
  FWaiting := nil;
  FWaitingCount := 0;
  FStepsLeft := False;
  if FWaitingRooted then FWaitingPromises := VUndefined;
  if AbortKind <> 0 then FTimersStopped := True;
  if FTable <> nil then FTable.DropPromises;
  DropFailedWork(Thrown, FailText, HasThrown);
end;

{ the promise callbacks that are ready, after the entry's own code, which ended with Ok; its error stays pending, and
  what a callback throws is held for RunPending }
function TGocciaEngine.RunReadyCallbacks(Ok: Boolean): Boolean;
var From: TResultFrom; Root: Integer;
begin
  if AbortKind <> 0 then Exit(False);
  PushRoot(Pending);
  Pending := VUndefined;
  { an entry that gives its result as a handle gives what was thrown as one too }
  From := FResultFrom;
  Root := FResultRoot;
  if not Ok and ((FResultFrom <> rfNone) or (FResultForm = grfValue)) then
  begin
    ResultInRoot;
    FResultFrom := rfThrown;
  end;
  JobErrorsToHost := True;
  try
    Result := RunReadyJobs;
  finally
    JobErrorsToHost := False;
    FResultFrom := From;
    FResultRoot := Root;
  end;
  if Result then
  begin
    Pending := RootAt(TempTop - 1);
    Result := Ok;
  end;
  PopRoots(1);
end;

{ the entry just evaluated waits: RunPending goes on with it (RunWaiting) }
procedure TGocciaEngine.AddWaiting(const Key: UnicodeString; const FileName: string; Template: PFuncTemplate;
  Imports: TObject; Evaluation: TValue);
var N: Integer;
begin
  PushRoot(Evaluation);
  if not FWaitingRooted then
  begin
    FWaitingPromises := VUndefined;
    AddRoot(@FWaitingPromises);
    FWaitingRooted := True;
  end;
  if not IsObject(FWaitingPromises) then FWaitingPromises := MkPtr(NewArray(0, 4));
  { the places in both lists, before the count says that there is one more }
  N := FWaitingCount;
  if N = Length(FWaiting) then SetLength(FWaiting, N * 2 + 4);
  ArrayPush(ObjOf(FWaitingPromises), RootAt(TempTop - 1));
  PopRoots(1);
  FWaitingCount := N + 1;
  FWaiting[N].Key := Key;
  FWaiting[N].FileName := FileName;
  FWaiting[N].Template := Template;
  FWaiting[N].Imports := Imports;
end;

{ whether an entry still waits, or (Settled) stopped waiting and is there for RunWaiting }
function TGocciaEngine.AnyWaiting(Settled: Boolean): Boolean;
var I: Integer; V: TValue;
begin
  for I := 0 to FWaitingCount - 1 do
    if (PromiseStatus(ObjOf(FWaitingPromises)^.Elements^.Data[I], V) <> 0) = Settled then Exit(True);
  Result := False;
end;

{ taking one out asks for no memory, as SetLength to a smaller length would: this happens while an ended run is
  cleared up, possibly one that the system had none for }
procedure TGocciaEngine.RemoveWaiting(Index: Integer);
var I: Integer; D: PValueArray;
begin
  D := ObjOf(FWaitingPromises)^.Elements;
  for I := Index + 1 to FWaitingCount - 1 do
  begin
    FWaiting[I - 1] := FWaiting[I];
    D^.Data[I - 1] := D^.Data[I];
  end;
  Dec(FWaitingCount);
  FWaiting[FWaitingCount] := Default(TWaitingEntry);
  ArraySetLength(ObjOf(FWaitingPromises), FWaitingCount);
end;

{ the modules that ended without an error, and the entries that an exception of the host's ended: nothing is left to do for
  them }
procedure TGocciaEngine.DropFinished;
var I: Integer; P, V: TValue;
begin
  for I := FWaitingCount - 1 downto 0 do
  begin
    P := ObjOf(FWaitingPromises)^.Elements^.Data[I];
    if PromiseCutShort(P) or ((FWaiting[I].Template = nil) and (PromiseStatus(P, V) = 1)) then RemoveWaiting(I);
  end;
end;

{ the entries that stopped waiting: a module that failed fails the step, under Key and FileName, and a Script whose
  imports are there runs. The first failure ends it, and the rest stay for the next step }
function TGocciaEngine.RunWaiting(var Key: UnicodeString; var FileName: string): Boolean;
var I: Integer; V: TValue; Waited: TWaitingEntry;
begin
  I := 0;
  while I < FWaitingCount do
  begin
    PushRoot(ObjOf(FWaitingPromises)^.Elements^.Data[I]);
    if PromiseStatus(RootAt(TempTop - 1), V) = 0 then
    begin
      PopRoots(1);
      Inc(I);
      Continue;
    end;
    Waited := FWaiting[I];
    RemoveWaiting(I);
    Result := True;
    if Waited.Template <> nil then
    begin
      Result := FinishScriptImports(RootAt(TempTop - 1), Waited.Imports) and RunScriptRes(Waited.Template, V);
      { the Script's one run is over, as in Run: its compiled code goes (ADR 0430) }
      ReleaseScriptCode(Waited.Template);
    end
    else if PromiseStatus(RootAt(TempTop - 1), V) = 2 then
    begin
      Pending := V;
      Result := False;
    end;
    PopRoots(1);
    if (Waited.Template <> nil) and (AbortKind = 0) then
      if FStepping then Result := RunReadyCallbacks(Result) else Result := Result and RunEventLoopIn(FVirtualTimers);
    if not Result then
    begin
      Key := Waited.Key;
      FileName := Waited.FileName;
      Exit;
    end;
    { a Script that ran may have settled an earlier one }
    if Waited.Template <> nil then I := 0;
  end;
  Result := True;
end;

{ a run's event loop, then the entries of earlier steps that it let go on, which it runs to their end too. A test
  file whose own code awaits a run of its tests (runTests()) while nothing is left and a unit of that run waits: the
  loop goes on as the runner's own pass runs it (RunTestSuites), so the unit fails alone and the file goes on, as it
  would in that pass (ADR 0392, ADR 0393). Under VirtualTimers the intervals keep the run going }
function TGocciaEngine.RunToEnd(var Key: UnicodeString; var FileName: string): Boolean;
begin
  Result := RunEventLoopIn(FVirtualTimers);
  while Result and AnyWaiting(True) do Result := RunWaiting(Key, FileName) and RunEventLoopIn(FVirtualTimers);
  while Result and EntryEvaluationPending and UnitWaits do
  begin
    Result := RunEventLoopIn(True);
    while Result and AnyWaiting(True) do Result := RunWaiting(Key, FileName) and RunEventLoop;
  end;
end;

{ whether the host hears of rejections without a handler, and whether as errors: one that has OnUnhandledRejection is told
  there instead }
function TGocciaEngine.RejectionsCount: Boolean;
begin
  Result := FFailOnUnhandledRejection or Assigned(FOnUnhandledRejection);
end;

function TGocciaEngine.RejectionsFail: Boolean;
begin
  Result := FFailOnUnhandledRejection and not Assigned(FOnUnhandledRejection);
end;

{ the first error held for the host, pending: what a callback of an earlier step threw, then, when they fail a run, a
  rejection without a handler. The promise callbacks and events that an error kept from running come before that: one
  may handle it }
function TGocciaEngine.TakeHeldError: Boolean;
var V: TValue;
begin
  Result := TakeJobError(V) or (RejectionsFail and (PendingJobCount = 0) and not RejectionsPending and
    TakeFirstRejection(HoldsPromise, V));
  if Result then Pending := V;
end;

procedure TGocciaEngine.ReportPending(var R: TGocciaRunResult);
var Work: TPendingWork; Due: Double;
begin
  R.NextDueMs := -1;
  if not FHostReady then Exit;
  FNoScript := True;
  try
    if not ReadPendingWork(Work) then Pending := VUndefined;
  finally
    FNoScript := False;
  end;
  DropFinished;
  { those the host does not ask for do not pile up }
  if not RejectionsCount then ForgetRejections(nil);
  R.Waiting := AnyWaiting(False);
  { a rejection to tell the host of: it let go of the promise since, or an exception of its own kept it from this one }
  if AnyWaiting(True) or (RejectionsCount and RejectionLeft(HoldsPromise)) then
  begin
    Work.Any := True;
    Work.OutsideMs := 0;
  end;
  R.HasPending := Work.Any;
  Due := Work.OutsideMs;
  if (Due < 0) or ((Work.TimerMs >= 0) and (Work.TimerMs < Due)) then Due := Work.TimerMs;
  if Due >= 0 then R.NextDueMs := Trunc(DCeil(Due));
  FStepsLeft := R.HasPending or R.Waiting;
end;

procedure TGocciaEngine.ReadPending(out AHasPending: Boolean; out ANextDueMs: Int64; out AWaiting: Boolean);
var R: TGocciaRunResult; S: TEntryScope;
begin
  NeedUsable;
  if Busy then raise ValueError(gvsRefused, EntryRefused('ReadPending'));
  R := Default(TGocciaRunResult);
  OpenScope(S);
  try
    ReportPending(R);
    S.Returned := True;
  finally
    CloseScope(S);
  end;
  AHasPending := R.HasPending;
  ANextDueMs := R.NextDueMs;
  AWaiting := R.Waiting;
end;

{ the limit or stop request that ended the entry, while it is still in force: its error, and the instructions counted
  whatever ended the entry }
procedure TGocciaEngine.ReportEntryAbort(var R: TGocciaRunResult);
begin
  if FAllowance <> nil then ReportSharedCount(R)
  else R.HasInstructionCount := ReadInstructionCount(R.InstructionCount);
  R.Aborted := AbortOf(AbortKind);
  R.SandboxLimit := AbortedAtCeiling;
  if AbortKind = 0 then Exit;
  R.ErrorName := AbortErrorName;
  R.ErrorText := AbortErrorMessage;
  { the abort handle's cancellation reads the same however it was observed; a capability audit's keeps its own
    message (the abort records which came first) }
  if (AbortKind = 4) and (HostAbortMessage = SHostRunCancelled) then ReportHostCancellation(R);
end;

{ how the entry ended, in R: the limit that stopped it, or the error pending, the value of which stays in the root on
  top }
procedure TGocciaEngine.ReportEntryError(var R: TGocciaRunResult; const EntryKey: UnicodeString; const FileName: string);
var HasErrorLocation, FailedToLoad: Boolean; LoadFailed: TModuleLoadFailure;
begin
  RaiseHostException;
  { a native that a step called last may have run past the deadline, with nothing after it to look; in a run the event
    loop looks }
  ObserveStop(FStepping);
  { an entry that was stopped has no completion value, whenever the request came }
  if AbortKind <> 0 then
  begin
    R.HasResult := False;
    R.ResultText := '';
  end;
  if not R.Ok or (AbortKind <> 0) then
  begin
    R.Ok := False;
    PushRoot(Pending);
    { an abort reports its own error: a job that met the limit may have taken the one it threw (its reaction
      rejects with it), leaving nothing pending }
    if AbortKind <> 0 then R.ErrorMessage := AbortErrorName + ': ' + AbortErrorMessage
    else R.ErrorMessage := ThrownText(RootAt(TempTop - 1));
    if R.ErrorMessage = '' then R.ErrorMessage := 'uncaught exception';
    Pending := VUndefined;
    { the limits stay armed until the entry ends: a spent one refuses every call, so its error is not inspected }
    HasErrorLocation := (AbortKind = 0) and DescribeThrown(RootAt(TempTop - 1), R);
    { a module load failure's error carries its record, so another error is never located at it }
    FailedToLoad := DescribeLoadFailure(RootAt(TempTop - 1), LoadFailed);
    TempRoots[TempTop - 2] := RootAt(TempTop - 1);
    PopRoots(1);
    Pending := VUndefined;
    if not HasErrorLocation and FailedToLoad then
      LocateLoadFailure(LoadFailed, EntryKey, UnicodeString(FileName), R);
  end;
  ReportEntryAbort(R);
end;

function TGocciaEngine.RunTestsEntered(var Json, Err: UnicodeString; var Aborted: TGocciaAbort): Boolean;
var Returned: Boolean;
begin
  FinishSupersede;
  Returned := False;
  TakeHostError;
  Aborted := gaNone;
  Json := '';
  Err := '';
  FLateError := '';
  Result := False;
  try
    Result := RunTestSuites(Json, Err, FLateError);
    RaiseHostException;
    Returned := True;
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
      if (AbortKind <> 0) or not (Result and Returned) or (FLateError <> '') then
        { a late error was taken with TakePendingString, which holds its value (HostErrorV): an unfinished module
          records that value, not Err }
        DropFailedWork(VUndefined, Err, False);
      { the module evaluations the abort cut short load again on a later run, as an entry's do }
      if (AbortKind <> 0) or not Returned then SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
    finally
      DisarmLimits;
    end;
  end;
end;

procedure TGocciaEngine.EndTests;
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    if AbortKind <> 0 then
    begin
      DropFailedWork(VUndefined, '', True);
      SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
    end;
    DisarmLimits;
  finally
    FState.EndUse(Use);
  end;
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
var Returned: Boolean;
begin
  FinishSupersede;
  Returned := False;
  TakeHostError;
  BenchDescribeThrown := @DescribeBenchThrown;
  Aborted := gaNone;
  Err := '';
  if FProfileOpcodes or FProfileFunctions then ProfileStart(FProfileOpcodes, FProfileFunctions);
  Result := False;
  try
    Result := RunBenchmarkSuites(Deterministic, Entries, Total, DurationNanoseconds, Err);
    RaiseHostException;
    Returned := True;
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
      if (AbortKind <> 0) or not (Result and Returned) then
        DropFailedWork(VUndefined, Err, False);
      if (AbortKind <> 0) or not Returned then SupersedeAbortedModules(FRunModuleMark, FRunEvaluationStartMark);
      ProfileStop;
    finally
      DisarmLimits;
    end;
  end;
end;

procedure TGocciaEngine.SetHeapSnapshots(V: Boolean);
var Use: TEngineUse;
begin
  BeginUse(Use);
  try
    FHeapSnapshots := V;
    HeapObserving := V;
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.HeapSnapshotObserved(out Observations: Integer): TArray<TGocciaHeapRoot>;
var I, N: Integer; V: TValue; Use: TEngineUse;
begin
  BeginUse(Use);
  try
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
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.HeapSnapshotVerify(const Root: TGocciaHeapRoot; const FileName: string; const Source: UnicodeString;
  out Detail: UnicodeString): TGocciaHeapVerdict;
var Err, Refusal: UnicodeString; Kind, Base: Integer; V: TValue; Again: TBytes; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Detail := '';
    Err := '';
    if not PrepareHost(Err) then
    begin
      Detail := 'the destination engine could not be set up: ' + Err;
      Exit(ghvFailed);
    end;
    ApplyMemoryLimit;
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
  finally
    FState.EndUse(Use);
  end;
end;

function TGocciaEngine.LateError: UnicodeString;
begin
  NeedUsable;
  Result := FLateError;
end;

function TGocciaEngine.LateRejection: UnicodeString;
var Reason: TValue; Use: TEngineUse;
begin
  BeginUse(Use);
  try
    Result := '';
    Reason := VUndefined;
    if not TakeUnhandledRejection(Reason) then Exit;
    PushRoot(Reason);
    Result := ThrownText(RootAt(TempTop - 1));
    PopRoots(1);
    { a reason whose text is empty (Promise.reject("")) still fails the file }
    if Result = '' then Result := 'unhandled promise rejection';
  finally
    FState.EndUse(Use);
  end;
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
  if TGocciaEngineTemplate(Data).FSettings.Sandbox then InstallSandbox(nil);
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
    WriteConsoleLine(True, UnicodeString(Format('GOCCIA_CLONE: %d engine(s) cloned', [EngineClonesMade])));
    BareImage.Free;
  end;
  DoneCriticalSection(BareImageLock);
end.
