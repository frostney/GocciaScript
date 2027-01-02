unit Goccia.Modules;
{ 16.2.1 Modules: Source Text Module Records loaded from files, linked and evaluated; module namespace objects
  (10.4.6, Goccia.VM's okModuleNS); import() and import.meta.

  A module compiles (goal 3, Goccia.Compiler) to a generator over its cell table: calling it is InitializeEnvironment
  (its function declarations made, its exported bindings published as cells), resuming it is ExecuteModule.
  Imports are the exporters' cells in the importer's table. Linking runs every module's start first, then fills
  the import slots, so cycles see each other's functions. A module with top-level await is an async generator;
  its evaluation waits for it (a simplification of 16.2.1.5.3's asynchronous ordering). }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}

interface

uses
  Goccia.Core, Goccia.Instructions, Goccia.Artifact;

procedure InitModules;
{ frees this thread's module map with the engine it belongs to (EngineDone) }
procedure ModulesDone;
{ 28.1.1 %AbstractModuleSource% of the running realm (made when asked: the first module source or $262 asks) }
function AbstractModuleSourceIntrinsic: TValue;
{ loads, links and evaluates the module at Path (the host's entry point); False with the error pending, Phase
  0 when it is a parse or link (resolution) error, 1 an evaluation error }
function RunModuleFile(const Path: UnicodeString; var Phase: Integer): Boolean;
type
  { whose rules a module load follows (ADR 0346). lrEngine: the engine's own, its resolver, content check, compiled
    module cache, provider package check and read policy; every import() of a script follows them, whenever its job
    runs. lrHostEnvironment: the host environment's module and what it imports, by the same rules but the read policy.
    lrSetUp: what the host loads to set the engine up (a globals module, a module manifest), which reaches none of
    them. The read policy judges a config's load (Goccia.HostAPI SetGuestLoads) whichever rules it follows }
  TLoadRules = (lrEngine, lrHostEnvironment, lrSetUp);
{ the rules the host's own loads (EvaluateModuleNamespace) follow from here on, until the caller puts back the ones
  this returns. A module such a load makes imports by them too, but only until the load ends: from then on it is within
  a script's reach, and imports as the script does, during a later load of the host's as well }
function SetHostLoadRules(Rules: TLoadRules): TLoadRules;
{ the rules of the load under way }
function CurrentLoadRules: TLoadRules;
{ whether a load by Rules goes through what the host set on the engine: its resolver, content check, compiled module
  cache and provider package check. Whether the read policy judges it is Goccia.HostAPI's to say (LoadIsJudged) }
function ReachesHostSettings(Rules: TLoadRules): Boolean; inline;
{ the rules an import of the module with this record id would follow now }
function LoadRulesOf(ModuleId: Integer): TLoadRules;
{ a module a host evaluates before its entry (a globals module, a module manifest): loaded, linked and evaluated
  (its top-level await settled through the microtasks and the host's ModuleHostTaskHook work), its namespace in NS;
  the jobs it leaves are the entry's. It loads by the rules SetHostLoadRules set }
function EvaluateModuleNamespace(const Path: UnicodeString; var NS: TValue): Boolean;
{ whether the entry RunModuleFile ran, or the imports StartScriptImports did, are still evaluating: a top-level await
  waits on what nothing settled, or a static import on a module that comes later }
function EntryEvaluationPending: Boolean;
{ when that entry or those imports wait for a module that comes later (HOST_MODULE_LATER) and nothing is left that could
  supply it: True with the error that says so pending, located at the import declaration, and the wait is over }
function EndEntryWait: Boolean;
{ that entry's or those imports' evaluation promise, undefined when they did not load, for a host that runs them in steps
  and reports how they end: the event loop no longer looks at it, and the caller roots it }
function TakeEntryEvaluation: TValue;
{ whether that entry, or those imports, threw, Reason what: a module that waited at a top-level await may do so long
  after RunModuleFile returned }
function EntryEvaluationFailed(out Reason: TValue): Boolean;
{ the asynchronous module evaluations started so far, a mark for the next two }
function ModuleEvaluationMark: Int64;
{ whether a module whose asynchronous evaluation started after Mark has not finished it }
function ModuleEvaluationsPendingSince(Mark: Int64): Boolean;
{ a run that failed or aborted ends the asynchronous module evaluations it started: each still waiting fails with E
  as its [[EvaluationError]], and so do the modules waiting on it (ES2026 §16.2.1.6.1.3.5
  AsyncModuleExecutionRejected(module, error)), so a later import gets E rather than a promise nothing will
  settle. Their promises' reactions are queued for the run's discard (DiscardFailedRunWork) to drop. }
procedure FailModuleEvaluationsSince(Mark: Int64; E: TValue);
{ the error a host's resolution refused a request with (its hook returning -2): the import throws it }
procedure SetResolveError(V: TValue);
{ whether a module record of this thread is keyed Key (it was loaded, by the host or the script) }
function ModuleRecordExists(const Key: UnicodeString): Boolean;
{ an explicit Script entry's import declarations and re-exports (GocciaScript accepts them, docs/language.md, Entry
  source type), Source a module of only them (Goccia.Eval ScriptImportSource), keyed EntryPath + ScriptImportsSuffix,
  whose requests resolve as the entry's own would: from the base of ScriptId (NewScriptReferrer). Its load and link
  failures are located at ScriptName, the name the Script was run under, as the Script's other errors are; EntryPath
  stays what identifies the module and the site a capability audit is given (#3614). Start loads and
  links it as one graph (a link error evaluates no module), then evaluates it, its microtasks run: Evaluation its
  promise, which the host settles through its event loop when a top-level await waits on more, and Imports the record
  Finish takes. Finish, once the promise fulfilled, binds each name the Script imports as a const global lexical
  binding on the binding it imports, for the Script to run against; False with the error pending. }
const ScriptImportsSuffix = '#script-imports';

function StartScriptImports(const EntryPath, ScriptName: UnicodeString; ScriptId: Integer; const Source: UnicodeString;
  var Evaluation: TValue; out Imports: TObject): Boolean;
function FinishScriptImports(Evaluation: TValue; Imports: TObject): Boolean;

type
  { a host's modules: for a request key, try only the host registry when FilePath is empty and only the
    file at FilePath otherwise. 1 with Exp an array of the module's export names and values, interleaved (a
    synthetic module, evaluated at once), 2 with Exp the module's JavaScript source text, 3 with the module's
    bytecode file handed over through SetHostModuleArtifact (loaded and checked as an imported .gbc file is), 4
    when the host supplies the module later (HOST_MODULE_LATER), 0 when the host has no such module (a file is then
    read as JavaScript), -1 with an error pending. A SourceOnly lookup asks for source text for a typed import and must
    not initialize a native factory or ask a provider. }
  THostModuleHook = function(const Key, FilePath: UnicodeString; SourceOnly: Boolean; var Exp: TValue): Integer;
const
  { THostModuleHook's answer of a bytecode file (SetHostModuleArtifact) }
  HOST_MODULE_BYTECODE = 3;
  { THostModuleHook's answer for a module it does not have yet. An import(), a PreloadModule and an entry (RunModuleFile,
    StartScriptImports) wait: the rest of the graph is still asked for, and the load goes on at ResumeWaitingImports. A
    load nothing can wait in (LoadMayWait: a module a host evaluates, a load a host callback starts) fails with an error
    that names the module. }
  HOST_MODULE_LATER = 4;
type
  THostModuleKeyHook = function(const Key: UnicodeString): Boolean;

  { a host's resolution of a specifier imported by Referrer: 1 with Resolved the request key (a host module's key or
    an absolute path), RealPath the canonical file path checked by the host when available, and VirtualKey set for
    host keys. 0 resolves as the engine does, -1 gives the error message in Resolved. }
  THostResolveHook = function(const Spec, Referrer: UnicodeString; out Resolved, RealPath: UnicodeString;
    out VirtualKey: Boolean): Integer;

{ the bytecode file a host module hook answers with (its result 3), taken by the load that called the hook }
procedure SetHostModuleArtifact(const Bytes: RawByteString);
{ instead of the bytes: why the host refused the answer before handing it over (the load records it as the file's
  error, as it records a file that fails verification) }
procedure SetHostModuleArtifactRefusal(const Reason: UnicodeString);
{ for a THostModuleHook: whether the load that asks it can wait for a module that comes later }
function LoadMayWait: Boolean;
{ whether an import() or an entry of this thread waits for a module the host answered HOST_MODULE_LATER for }
function ImportsWaiting: Boolean;
{ the waiting imports try again, each in a job of its own (none runs before this returns): the host calls it when it has
  one of those modules, or knows that it cannot have it }
procedure ResumeWaitingImports;
{ loads the module Specifier names, resolved from no referrer, and every module it imports, but neither links nor evaluates
  them: a promise of undefined, rejected when one of them cannot be loaded. It waits as an import() does for a module that
  comes later. For a host that fetches a graph before its turn to run, such as a page's deferred module script. }
function PreloadModule(const Specifier: UnicodeString): TValue;
{ drops the waiting imports, their promises unsettled, with the jobs a failed run leaves (DiscardFailedRunWork) }
procedure DiscardWaitingImports;
{ the count of import() calls and waiting entries so far: DiscardWaitingImportsFrom(ImportMark) later drops the waiting
  ones made since }
function ImportMark: Int64;
procedure DiscardWaitingImportsFrom(Mark: Int64);
{ the waiting imports as a list to put back once their jobs are dropped unrun: the caller roots it }
function WaitingImportList: TValue;
procedure PutBackWaitingImports(List: TValue);
{ this thread's host module hook (nil: none). StandInHook answers whether the module at a key takes the place of a file,
  as a vi.mock does: an import of it loads it as one without a type does, whatever type the import names }
procedure SetHostModuleHook(Hook: THostModuleHook; KeyHook: THostModuleKeyHook = nil;
  NoSourceHook: THostModuleKeyHook = nil; SupportsFileFormats: Boolean = False;
  StandInHook: THostModuleKeyHook = nil);
{ 16.2.1.10 HostGetImportMetaProperties / HostFinalizeImportMeta: the host fills a module's import.meta (made
  with a null prototype) once, given the module's address (a host file's canonical path, the base its relative
  imports resolve from) and its record's id (LoadRulesOf); nil leaves it empty }
var ImportMetaInitHook: function(Meta: TValue; const Path: UnicodeString; ModuleId: Integer): Boolean = nil;
{ the host's exports of a JSON module (type: 'json') from its value, names and values interleaved (GocciaScript
  exports the top-level object's properties besides default); nil: default only, as ECMA-262 has it }
var JSONExportsHook: function(V: TValue; var Exp: TValue): Boolean = nil;
{ the specifier the module at Path was first imported by, which names it in a load error instead of a host path
  (ADR 0108); nil: Path itself }
var ModuleSpecifierHook: function(const Path: UnicodeString): UnicodeString = nil;
{ a data file's parse failure: the pending SyntaxError again as `Failed to parse <What>: <detail>`, which names the
  file. Any other pending error, such as a limit's, stays as it is. False }
function DataParseFailed(const What: UnicodeString): Boolean;
{ the host's work a module it evaluates before its entry may wait on, which is what fetch() has under way: does the next
  of it, Ran telling whether there was any, and waits while a request made since Since (ModuleHostWorkMark's answer
  then, High(Integer) for no wait) is in flight; False when script failed or a limit or a stop request ended the wait.
  nil: none }
var ModuleHostTaskHook: function(Since: Integer; out Ran: Boolean): Boolean = nil;
  ModuleHostWorkMark: function: Integer = nil;
threadvar
  { the name a host module hook's answer of source (2) is compiled and located under, when it is not the module's
    key: a vitest mock module's is the test file its factory was written in (Goccia.HostAPI HostModule), so a location
    in it is the test file's. The loader takes it as the hook returns }
  HostSourceDiagPath: UnicodeString;
  { the path that source's import(), import.meta and relative specifiers resolve from, when it is not the module's
    address: a vitest mock module's is the test file's real path. Taken as HostSourceDiagPath is }
  HostSourceImportBase: UnicodeString;
{ this thread's host resolution hook (nil: none) }
procedure SetHostResolveHook(Hook: THostResolveHook);
{ Spec as an import in Referrer resolves it: a host module's key, or an absolute path }
function ResolveModuleSpecifier(const Spec, Referrer: UnicodeString): UnicodeString;
{ Existing host file's canonical path, or empty for a host key or a custom file system. }
function HostRealFilePath(const Path: UnicodeString): UnicodeString;
{ the source of the module at Path, as the host has it (a module entry read from stdin, or a section of a file):
  loading Path takes it instead of reading the file. An empty Path clears it. RunName is the name the entry was run
  under: a host's stdin name (<stdin>, or <stdin>[partN] for a --multifile section; IsStdinSourceName) is the name the
  module's code reports in stack frames and diagnostics, as a Script's does, while Path stays the address its
  import.meta and relative imports use }
procedure SetProvidedSource(const Path, Source: UnicodeString; const RunName: UnicodeString = '');
{ the path the code of an entry provided at Path under RunName reports, as SetProvidedSource gives it: RunName when it
  is a host's stdin name (IsStdinSourceName), else Path }
function ProvidedEntryName(const Path, RunName: UnicodeString): UnicodeString;
{ GocciaScript's experimental JavaScript module source objects (--experimental-js-module-source): a source text
  module's source phase import gives one }
procedure SetJSModuleSources(On: Boolean);
{ the setting in force, for a caller that sets the engine's own for a while and puts this one back }
function JSModuleSourcesEnabled: Boolean;
{ this thread's module records so far: a mark ModuleSourcePathSince counts from }
{ heap snapshots (Goccia.HeapSnapshot): module record I's path and compiled code (nil for a host, JSON or source-phase
  record); False past the last }
function ModuleTemplateAt(I: Integer; out Path: UnicodeString; out T: PFuncTemplate; out Hash: QWord): Boolean;
{ loads the module at Path and what it imports, compiled and not evaluated (a record already loaded as it is):
  its code, nil for a record without, and a hash of the source it was compiled from; False with the error
  pending }
function LoadModuleTemplate(const Path: UnicodeString; out T: PFuncTemplate; out Hash: QWord): Boolean;
function ModuleCount: Integer;
{ the module evaluations started so far (InnerModuleEvaluation), a mark for SupersedeAbortedModules }
function ModuleEvaluationStartMark: Int64;
{ after an abort (a timeout, an instruction or memory limit, a host cancellation): the records the aborted work made
  since RecordMark that did not finish, and the older records whose linking it left unfinished or whose evaluation it
  started after EvalMark without finishing it, superseded, so the next request for one loads it again (the abort is not
  the module's own failure); a superseded record that evaluated releases its environment, generator, namespaces,
  promise, its error unless a deferred namespace may still read it, and import.meta unless a function of the module
  may }
procedure SupersedeAbortedModules(RecordMark: Integer; EvalMark: Int64);
{ after an exception of the host's, while it is held (Goccia.VM HostExceptionLeaves): the same for the records whose
  evaluation it ended, and no other. What else waits goes on, as the script around may when a host's function catches the
  exception, or the engine's next step does }
procedure SupersedeCutShortModules;
{ after an exception of the engine's own (the system had no memory) ended a step: the same for the records whose
  evaluation started after EvalMark and was running then, for those whose evaluation went on in the job it ended, and
  for all that wait for one of them. None of their bodies goes on, and a promise of their evaluation stays pending }
procedure SupersedeStoppedModules(EvalMark: Int64);
{ what the system had no memory for in one of these three, which they ask for after a run that ended, possibly because
  there was none. They do not raise that, so that the run still ends with what ended it. The next entry does it before
  it takes its marks, or, where the run goes on after an exception of the host's, its next import or evaluation of a
  module. This one raises it when memory is refused again, with the roots as they were }
procedure FinishSupersede;
{ the file eligible for a code frame at Path, if a guest module loaded after Mark records came from it }
function ModuleSourcePathSince(const Path: UnicodeString; Mark: Integer): UnicodeString;
{ the entry's first module record (ModuleCount when the run starts): the records before it are the host's, and a
  module they import later is too (TModRec.HostOwned) }
procedure SetEntryModuleMark(Mark: Integer);
{ the provided entry's completion value (a host's --print): Wanted compiles it to keep the value, which
  EntryCompletion returns once it ran (undefined before) }
procedure SetEntryCompletionWanted(Wanted: Boolean);
type
  { what a module load failure's error records about it (DescribeLoadFailure) }
  TModuleLoadFailure = record
    Parse: Boolean;          { an imported module that did not parse: Name, Path, Line, Column, Suggestion and Feature
                               are its }
    Path: UnicodeString;     { otherwise the import declaration that did not load (the innermost importer's) }
    Line, Column: Integer;
    Name, Suggestion, Feature: UnicodeString;
    Resolved: UnicodeString; { the path a missing module resolved to, '' when none }
  end;
{ what the module loader recorded on V, the error a module load failed with, for a host's diagnostic: False for any
  other value. The record goes with the error, so a failure the script caught locates nothing else. }
function DescribeLoadFailure(V: TValue; out Failure: TModuleLoadFailure): Boolean;
var
  { the host's resolution candidate (Goccia.HostAPI's TakeResolveCandidate), taken when a load failure is recorded }
  TakeLoadFailureResolved: function: UnicodeString = nil;
{ the static import whose specifier the host is resolving now (while a module links): the importing module's path
  and the declaration's line and column; False otherwise }
function ImportSiteNow(out Path: UnicodeString; out Line, Column: Integer): Boolean;
function EntryCompletion: TValue;
type
  { a host's file system for an engine: the bytes of the file at Path, False when there is none (a sandbox's virtual
    file system) }
  TFileReadHook = function(const Path: UnicodeString; var B: RawByteString): Boolean;
{ the file reader (nil: the host's files) of the thread's current engine, or, on a thread without an engine, of the one it
  makes first. An engine that is made beside others starts with none: set it once it is there }
procedure SetFileReadHook(Hook: TFileReadHook);
type
  { a host's file system for an engine: when the file at Path was last modified, False when it cannot say (a sandbox's
    virtual file system) }
  TFileTimeHook = function(const Path: UnicodeString; out Modified: TDateTime): Boolean;
{ its file clock (nil: the host's files), set with the file reader }
procedure SetFileTimeHook(Hook: TFileTimeHook);
{ the bytes of the file at Path through the engine's file reader; False when there is none }
function ReadFileBytes(const Path: UnicodeString; var B: RawByteString): Boolean;
{ reads the resolved file for a data module, with the same content check as other imports }
function ReadModuleBytes(const Path, FilePath: UnicodeString; var B: RawByteString): Boolean;
type
  { a host's check of a module file's bytes before they are compiled or exposed (a provider package file against
    its pin, ADR 0122): raises with the message the import fails with }
  TModuleContentCheck = procedure(const Path: UnicodeString; const B: RawByteString) of object;
{ this thread's module content check (nil: none) }
procedure SetModuleContentCheck(Check: TModuleContentCheck);
type
  { a host's cache of compiled modules (docs/embedding.md, Module compile cache). Lookup answers, in Bytes, what Store
    was given for a module with this Path, Source and Completion, or False; Store keeps the bytecode file of a module
    that compiled from source. Path is the module's diagnostic path, Source the text the engine read from the module's
    file (or the entry's source), Completion whether the module compiled as the entry whose completion value the run
    reports. A hit is used only when its bytes are one of the bytecode files this process stored (by SHA-256, the most
    recent STORED_ARTIFACT_LIMIT), record Path and match the run's profile; anything else compiles from source.
    Neither may run script code; an ordinary exception from Lookup counts as a miss, from Store as no store. }
  TModuleCacheLookup = function(const Path, Source: UnicodeString; Completion: Boolean;
    out Bytes: RawByteString): Boolean of object;
  TModuleCacheStore = procedure(const Path, Source: UnicodeString; Completion: Boolean;
    const Bytes: RawByteString) of object;
{ this thread's compiled module cache (nil for either: no lookups, or no stores) }
procedure SetModuleCache(Lookup: TModuleCacheLookup; Store: TModuleCacheStore);
{ an engine without a module content provider (GocciaScriptLoaderBare): an import that resolves to a file fails
  with Error 'Cannot load module: no module content provider is configured' and code
  ERR_MODULE_LOADING_UNSUPPORTED, as GocciaScript's engine without one fails it (docs/errors.md); no path on it }
procedure SetModuleLoadingUnsupported(Value: Boolean);
type
  { a host's check of a bytecode module before it links (Goccia.Artifact): its profile against the run's; False with
    Err the message the import fails with }
  TArtifactCheck = function(const A: TGocciaArtifact; var Err: UnicodeString): Boolean of object;
{ this thread's bytecode check (nil: every valid bytecode module is accepted) }
procedure SetArtifactCheck(Check: TArtifactCheck);
{ the module record a bytecode file at GbcPath loads as: its directory and name with the extension of the source
  it was compiled from (a .js file for none), so an import of the source and one of the file share it }
function ArtifactModulePath(const GbcPath, SourcePath: UnicodeString): UnicodeString;
{ the same for the file as it is, which is read for the source it names; GbcPath itself when it is no bytecode file, or
  when a run was given source under that name, which is what an import of it gets }
function BytecodeFileModulePath(const GbcPath: UnicodeString): UnicodeString;
{ whether the request being resolved now is only a source phase import's (import source x): its module's source
  text is what it needs, so a resolver takes no bytecode companion for it }
function ResolvingSourcePhase: Boolean;
{ whether the request being resolved now names an import type (a with clause's type): a typed import loads the file as
  bytes, text or data, never as module code, so a .cjs file is refused only to an untyped one (ADR 0223) }
function ResolvingTypedImport: Boolean;
{ an entry module given as bytecode (a .gbc entry): Bytes load as the module keyed Path (its ArtifactModulePath)
  when RunModuleFile runs it; '' clears it }
procedure SetProvidedArtifact(const Path, GbcPath: UnicodeString; const Bytes: RawByteString);
{ a Script entry's identity for the imports its code makes: a negative ModuleId, which MarkScriptTemplates gives
  its templates, so its import() calls (its closures' in later runs too) resolve from the real path of the file
  Path names, or of the bytecode file at GbcPath as a bytecode module's would (Path then its ArtifactModulePath),
  or from Path itself when it names no host file. The engine keeps it until its modules are released. }
function NewScriptReferrer(const Path, GbcPath: UnicodeString): Integer;
{ ModuleId on T and every template it contains that has none }
procedure MarkScriptTemplates(T: PFuncTemplate; ModuleId: Integer);

implementation

uses
  SysUtils, Classes, Generics.Collections, Goccia.FileUtils, Goccia.Error.Messages, Goccia.Error.Suggestions, Goccia.VM,
  Goccia.Weak, Goccia.Lazy, Goccia.ValueChain,
  Goccia.Compiler, Goccia.Eval, Goccia.FileExtensions, Goccia.ModuleResolver, Goccia.Promise,
  Goccia.ThreadCleanupRegistry, Goccia.TextEncoding, Goccia.EngineFault, Goccia.DiagnosticPaths, Goccia.Bytecode.Profile, Goccia.SHA256,
  Goccia.ThreadState, Goccia.UnicodeStringList, Goccia.BaseMap, Goccia.OrderedStringMap, Goccia.HashMap, Goccia.TextSemantics, Goccia.StringHash;


const
  { the test262 host's module with a source phase representation (INTERPRETING.md: "<module source>") }
  HostSourceSpecifier = '<module source>';

type
  TModStatus = (msNew, msLinking, msLinked, msEvaluating, msEvaluatingAsync, msEvaluated);
  TModuleAddress = record
    Path: UnicodeString;      { resolver spelling for diagnostics }
    RealPath: UnicodeString;  { canonical load address, relative import base and import.meta address of a host file }
    ModuleType: UnicodeString;
    { A Script's privately compiled imports are never a normal file or host module. }
    ScriptOrigin: UnicodeString;
    { a Script's imports: the name the Script was run under, where their failures are shown (DiagnosticSource); not
      part of what identifies them, which ScriptOrigin is }
    ScriptName: UnicodeString;
    VirtualKey: Boolean;
    { the base its requests resolve from when it is not FilePath (a Script entry's imports: the entry's; a mock
      module: the test file's), '' none }
    ImportBase: UnicodeString;
    function FilePath: UnicodeString;
    function ReferrerPath: UnicodeString;
  end;
  TModRec = class
    Id: Integer;
    Address: TModuleAddress;
    { 16.2.1.5 [[Realm]]: the realm the record was made in. A module record is one realm's, so another realm that
      imports the same path (a ShadowRealm's importValue, a test262 realm's import) loads a record of its own: the
      records are found by realm and path (FindModule). }
    Realm: Integer;
    { LinkRequests: 0 not run or failed (a dependency did not load: Deps has nil entries, and the next request
      loads them again, 16.2.1.5.1 as a new graph load would), 1 running (a cycle reached the record), 2 done }
    RequestsState: Byte;
    { the pass (LoadPass) in which LinkRequests last ended because a module's source comes later, 0 when it did not:
      Deps then keeps the records it found, and the same pass does not walk its requests again }
    WaitPass: Int64;
    { the pass in which LoadBesideWaits looked at the record }
    SeenPass: Int64;
    Info: TModuleInfo;
    Tpl: PFuncTemplate;
    Status: TModStatus;
    Errored: Boolean;   { with Status msEvaluated: [[EvaluationError]] (rError); with msNew: a load error }
    Deps: array of TModRec;
    { 16.2.1.6 Cyclic Module Record fields of the evaluation }
    DFSAnc, PendingAsync: Integer;
    CycleRoot: TModRec;
    AsyncOrder: Int64;   { [[AsyncEvaluationOrder]]: 0 unset, -1 done }
    { when its evaluation started (EvalStarts at InnerModuleEvaluation), 0 never: the evaluations an abort cut short }
    EvalStart: Int64;
    AsyncParents: array of TModRec;
    { loaded for the host: before the entry's run (EntryModuleMark), or imported by such a module, transitively }
    HostOwned: Boolean;
    { the rules of the load that made it, and which of the host's loads that was (HostLoads): its own import() follows
      them while that load is under way (ImportRulesOf) }
    Rules: TLoadRules;
    HostLoad: Integer;
    { read from a file whose modification time is Modified: a request that finds the file newer loads it again
      (ADR 0139), and this record is Superseded, kept for what imported it already }
    HasModified: Boolean;
    Modified: TDateTime;
    Superseded: Boolean;
    { what still goes on with it: an import() that found it and has not settled, a host's (EvaluateModuleNamespace), or
      the load of its graph (LoadWholeGraph) }
    Holds: Integer;
    { what it held is let go (ReleaseEvaluated) }
    Released: Boolean;
    { its load came to an end: its code is in it, or the error it failed with. False for good when an exception ended the
      load (the system had no memory for it): the next request loads it again }
    LoadEnded: Boolean;
    { it was superseded because a later run gave its address other code (SupersedeEarlierEntry): what imported it keeps
      it. No longer once an abort cut it short }
    EarlierEntry: Boolean;
    { the entry of a run that gave its code, and whether an import, by itself included, or anything else found it }
    OfRun, Found: Boolean;
    { its code is a bytecode file's }
    Bytecode: Boolean;
    { an exception of the host's ended its evaluation (SupersedeCutShortModules) }
    CutShort: Boolean;
    { an exception of the engine's own ended the job its evaluation went on in (SupersedeStoppedModules) }
    Stopped: Boolean;
    { a clean-up that has not come to its end supersedes it, and what hangs on it (SupersedeWithThem) }
    Cut: Boolean;
    { the next record, in the order they were made, that RecordTable keeps under this one's key (NextByKey) or
      PathTable under this one's path (NextByPath); nil for the last, and for a superseded record }
    NextByKey, NextByPath: TModRec;
    { the source it was compiled from (SourceHashOf), 0 for none, and the same whatever its line ends are }
    Hash, TextHash: QWord;
    { the name its code reports in stack frames and diagnostics (DiagnosticPathOf), set when it is compiled; '' for
      its address }
    DiagPath: UnicodeString;
    constructor Create;
    destructor Destroy; override;
  end;
  TResKind = (rkNull, rkAmbiguous, rkBinding, rkNamespace, rkDeferNS, rkSource);
  TResolution = record
    Kind: TResKind;
    Module: TModRec;
    Slot: Integer;
  end;

  { SupersedeCutShortModules, SupersedeStoppedModules and SupersedeAbortedModules }
  TSupersedeKind = (skCutShort, skStopped, skAborted);

const
  { the values of a module kept in ModRoots at Id * RS + k }
  RS = 8; rTable = 0; rGen = 1; rNS = 2; rMeta = 3; rError = 4; rDNS = 5; rCap = 6;
  { the promise of a body with top-level await that has not ended }
  rBody = 7;
  { a generator's KindFlags once it completed }
  GEN_DONE = 3;

threadvar
  { A Script's imports form their own module for each entry. A REPL can reuse the same entry name. }
  ScriptImportRuns: Integer;
  Mods: TList<TModRec>;
  { (SetEntryModuleMark) and, while a host-owned module's import loads, True: the records it makes are the host's }
  EntryModuleMark: Integer;
  HostLoading: Boolean;
  { the rules of the load under way, and of the host's own loads (SetHostLoadRules) }
  LoadRules, HostLoadRules: TLoadRules;
  { the host's loads so far (SetHostLoadRules). Those before the first entry, the first host environment's included,
    count as one: no script has run yet that could hold a function one of them left, and the read policy judges what a
    config names there anyway (Goccia.HostAPI LoadIsJudged) }
  HostLoads: Integer;
  EntryStarted: Boolean;
  AsyncEvalCount: Int64;   { IncrementModuleAsyncEvaluationCount }
  EvalStarts: Int64;       { the evaluations InnerModuleEvaluation started (TModRec.EvalStart) }
  { the clean-ups of an ended run that have not come to their end (FinishSupersede), and their marks }
  SupersedeDue: set of TSupersedeKind;
  SupersedeDueRecords: Integer;
  SupersedeDueEvals: Int64;
  ModRoots: TValue;     { a rooted array: RS slots per module }
  ImportsMade: Int64;       { the import() calls and waiting entries so far (ImportMark) }
  { a rooted chain (Goccia.ValueChain) of a job and its async context per import() or entry that waits for a
    module's source (HOST_MODULE_LATER) }
  WaitingImports: TValue;
  { the attempts to load the graph of an import() or an entry so far; the one running now, 0 for a load nothing can wait
    in; and whether the load that just failed did because a source comes later, with no error pending }
  LoadPasses, LoadPass: Int64;
  LoadWaits: Boolean;
  { an entry's last attempt, once nothing is left that could supply what it waits for (EndEntryWait); and what the host
    module hook is told (LoadMayWait) }
  LastAttempt, HookMayWait: Boolean;
  AMSCtor: TValue;        { the realm's %AbstractModuleSource% (made when first asked for) }
  HostModSource: TValue;  { the realm's source object of the host's source module }
  { GocciaScript's experimental JavaScript module source objects (--experimental-js-module-source): each source
    text module's, by its Id, and the prototype they share (ModuleSource.prototype, inheriting from
    %AbstractModuleSource%.prototype); JSModSourceKey marks them }
  JSModSources: TValue;
  JSModSourceProto: TValue;
  JSModSourceKey: PStr;
  { the engine's table of module load failure records, keyed by each failure's error (RecordLoadFailure) }
  LoadFailureTable: TValue;
  JSModuleSourcesOn: Boolean;
  { the evaluation promise of the entry RunModuleFile, or of the imports StartScriptImports, ran last }
  EntryEvalPromise: TValue;
  ResolveErrorV: TValue;

function TModuleAddress.FilePath: UnicodeString;
begin
  if ScriptOrigin <> '' then Result := ScriptOrigin
  else if RealPath <> '' then Result := RealPath
  else Result := Path;
end;

function TModuleAddress.ReferrerPath: UnicodeString;
begin
  if ImportBase <> '' then Result := ImportBase else Result := FilePath;
end;

constructor TModRec.Create;
begin
  inherited Create;
  Realm := CurRealm;
  Rules := LoadRules;
  HostLoad := HostLoads;
end;

destructor TModRec.Destroy;
begin
  Info.Free;
  inherited;
end;


{ GocciaScript's SyntaxError for an import of a name its module does not export }
function MissingExportMessage(const Request, Name: UnicodeString): UnicodeString;
begin
  Result := 'Module "' + RequestSpecifier(Request) + '" has no export named "' + Name + '"';
end;

function GetRoot(M: TModRec; K: Integer): TValue; inline;
begin
  Result := ObjOf(ModRoots)^.Elements^.Data[M.Id * RS + K];
end;

{ whether GetRoot may read M's root K: the array reaches only as far as the last root set (SetRoot grows it) }
function RootInReach(M: TModRec; K: Integer): Boolean; inline;
begin
  Result := M.Id * RS + K < Integer(ObjOf(ModRoots)^.Elements^.Len);
end;

procedure SetRoot(M: TModRec; K: Integer; V: TValue);
begin
  while ObjOf(ModRoots)^.Elements^.Len <= M.Id * RS + K do
  begin
    PushRoot(V);
    ArrayPush(ObjOf(ModRoots), VUndefined);
    V := RootAt(TempTop - 1);
    PopRoots(1);
  end;
  ValueArrayStore(ObjOf(ModRoots)^.Elements, M.Id * RS + K, V);
end;

{ ---- loading ---- }

threadvar
  HostModules: THostModuleHook;
  HostModuleKey, HostModuleWithoutSource, HostModuleStandsIn: THostModuleKeyHook;
  HostFileFormats: Boolean;
  HostResolve: THostResolveHook;
  { pre-engine: the file source (SetFileReadHook: a sandbox, an embedder), which a host may set before its engine exists }
  FileRead: TFileReadHook;
  { pre-engine: set with FileRead }
  FileTime: TFileTimeHook;

{ FPC 3.3.1 writes a call of a procedural threadvar as a direct call of the variable in its GNU assembler output
  (`call U_$...`, for the AFL build, -Aas): called through a local copy, it is called through a register }
function CallHostModules(const Key, FilePath: UnicodeString; SourceOnly: Boolean; var Exp: TValue): Integer;
var H: THostModuleHook; Pass: Int64; MayWait: Boolean;
begin
  H := HostModules;
  { a load the host starts in here cannot wait, and comes back here with an answer of its own to that }
  Pass := LoadPass;
  MayWait := HookMayWait;
  HookMayWait := (Pass <> 0) or LastAttempt;
  LoadPass := 0;
  Result := H(Key, FilePath, SourceOnly, Exp);
  HookMayWait := MayWait;
  LoadPass := Pass;
end;

function CallHostResolve(const Spec, Referrer: UnicodeString; out Resolved, RealPath: UnicodeString;
  out VirtualKey: Boolean): Integer;
var H: THostResolveHook; Pass: Int64;
begin
  H := HostResolve;
  Pass := LoadPass;
  LoadPass := 0;
  Result := H(Spec, Referrer, Resolved, RealPath, VirtualKey);
  LoadPass := Pass;
end;

function CallFileRead(const Path: UnicodeString; var B: RawByteString): Boolean;
var H: TFileReadHook;
begin
  H := FileRead;
  Result := H(Path, B);
end;

function CallFileTime(const Path: UnicodeString; out Modified: TDateTime): Boolean;
var H: TFileTimeHook;
begin
  H := FileTime;
  Result := H(Path, Modified);
end;

procedure SetFileTimeHook(Hook: TFileTimeHook);
begin
  FileTime := Hook;
end;

{ when the file at Path was last modified, through this thread's file clock }
function FileModified(const Path: UnicodeString; out Modified: TDateTime): Boolean;
begin
  Modified := 0;
  if Assigned(FileTime) then Exit(CallFileTime(Path, Modified));
  Result := TryHostFileModifiedTime(Path, Modified);
end;

{ FNV-1a over a module's source: which version of it a record was compiled from. AnyLineEnds is the same for a text that
  differs only in how its lines end: each CR LF and CR counts as LF, and line breaks at the end not at all }
function SourceHashOf(const S: UnicodeString; out AnyLineEnds: QWord): QWord;
var I, Last: Integer; C: WideChar;
begin
  {$PUSH}{$OVERFLOWCHECKS OFF}{$RANGECHECKS OFF}
  Last := Length(S);
  while (Last > 0) and ((S[Last] = #10) or (S[Last] = #13)) do Dec(Last);
  Result := 14695981039346656037;
  for I := 1 to Last do Result := (Result xor Ord(S[I])) * 1099511628211;
  AnyLineEnds := Result;
  for I := Last + 1 to Length(S) do Result := (Result xor Ord(S[I])) * 1099511628211;
  if (Last = 0) or (IndexWord(PWideChar(S)^, Last, 13) < 0) then Exit;
  AnyLineEnds := 14695981039346656037;
  for I := 1 to Last do
  begin
    C := S[I];
    if C = #13 then
    begin
      if S[I + 1] = #10 then Continue;
      C := #10;
    end;
    AnyLineEnds := (AnyLineEnds xor Ord(C)) * 1099511628211;
  end;
  {$POP}
end;

{ SourceHashOf's FNV-1a over a bytecode file's bytes }
function BytesHashOf(const B: RawByteString): QWord;
var I: Integer;
begin
  {$PUSH}{$OVERFLOWCHECKS OFF}{$RANGECHECKS OFF}
  Result := 14695981039346656037;
  for I := 1 to Length(B) do Result := (Result xor Ord(B[I])) * 1099511628211;
  {$POP}
end;

procedure SetFileReadHook(Hook: TFileReadHook);
begin
  FileRead := Hook;
end;

threadvar
  ContentCheck: TModuleContentCheck;
  { the last module read failed its content check, whose error is pending }
  ContentRefused: Boolean;

{ FPC 3.3.1 writes a call of a procedural threadvar as a direct call of the variable in its GNU assembler output
  (`call U_$...`, for the AFL build, -Aas): called through a local copy, it is called through a register }
procedure CallContentCheck(const Path: UnicodeString; const B: RawByteString);
var H: TModuleContentCheck;
begin
  H := ContentCheck;
  H(Path, B);
end;

threadvar
  LoadingUnsupported: Boolean;

procedure SetModuleContentCheck(Check: TModuleContentCheck);
begin
  ContentCheck := Check;
end;

threadvar
  CacheLookup: TModuleCacheLookup;
  CacheStore: TModuleCacheStore;

procedure SetModuleCache(Lookup: TModuleCacheLookup; Store: TModuleCacheStore);
begin
  CacheLookup := Lookup;
  CacheStore := Store;
end;

procedure SetModuleLoadingUnsupported(Value: Boolean);
begin
  LoadingUnsupported := Value;
end;

{ SetModuleLoadingUnsupported's refusal, pending }
procedure RefuseModuleLoading;
var E, Code: TValue;
begin
  ThrowError('Error', SErrorModuleLoadingUnsupported);
  E := Pending;
  PushRoot(E);
  { the error is read from its root after the string's allocation, which can move it }
  Code := StrFromUnicode('ERR_MODULE_LOADING_UNSUPPORTED');
  DefineOwn(RootAt(TempTop - 1), AtomOf('code'), Code, pfHidden);
  SetErrorHostSuggestion(RootAt(TempTop - 1), SSuggestConfigureModuleContentProvider);
  Pending := RootAt(TempTop - 1);
  PopRoots(1);
end;

function ReadFileBytesBounded(const Path: UnicodeString; MaxBytes: Int64; var B: RawByteString;
  out Exceeded: Boolean): Boolean; forward;

function SetHostLoadRules(Rules: TLoadRules): TLoadRules;
begin
  Result := HostLoadRules;
  HostLoadRules := Rules;
  if EntryStarted and (Result = lrEngine) and (Rules <> lrEngine) then Inc(HostLoads);
end;

function CurrentLoadRules: TLoadRules;
begin
  Result := LoadRules;
end;

function ReachesHostSettings(Rules: TLoadRules): Boolean;
begin
  Result := Rules <> lrSetUp;
end;

{ the rules an import of M's code follows now: those of the host's load that made M while it is under way, and the
  engine's otherwise. A module of an earlier load can be running for a script, which must not borrow the host's }
function ImportRulesOf(M: TModRec): TLoadRules;
begin
  if (HostLoadRules <> lrEngine) and (M.HostLoad = HostLoads) then Result := M.Rules
  else Result := lrEngine;
end;

function LoadRulesOf(ModuleId: Integer): TLoadRules;
begin
  if (ModuleId > 0) and (ModuleId <= Mods.Count) then Result := ImportRulesOf(Mods[ModuleId - 1])
  else Result := lrEngine;
end;

{ a module file's bytes, through the host's content check }
function ReadModuleBytesBounded(const Path, FilePath: UnicodeString; MaxBytes: Int64;
  var B: RawByteString; out Exceeded: Boolean): Boolean;
begin
  ContentRefused := False;
  Result := ReadFileBytesBounded(FilePath, MaxBytes, B, Exceeded);
  if Exceeded then Exit(False);
  if Result and LoadingUnsupported then
  begin
    B := '';
    RefuseModuleLoading;
    ContentRefused := True;
    Exit(False);
  end;
  if not Result or not Assigned(ContentCheck) or not ReachesHostSettings(LoadRules) then Exit;
  try
    CallContentCheck(Path, B);
  except
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      B := '';
      ThrowError('Error', UnicodeString(UTF8Decode(E.Message)));
      ContentRefused := True;
      Result := False;
    end;
  end;
end;

function ReadModuleBytes(const Path, FilePath: UnicodeString; var B: RawByteString): Boolean;
var Exceeded: Boolean;
begin
  Result := ReadModuleBytesBounded(Path, FilePath, -1, B, Exceeded);
end;

{ a module file that did not load: its content check's error, else not found }
function ModuleReadFailed(const Path: UnicodeString): Boolean;
begin
  if ContentRefused then
  begin
    ContentRefused := False;
    Exit(False);
  end;
  { the path as diagnostics show it (--hide-paths, Goccia.DiagnosticPaths) }
  Result := ThrowTypeError('Cannot find module ''' + StackSourceForDisplay(Path) + '''');
end;

type
  { a host file that is not a regular file (a pipe), as its one read left it }
  THeldRead = record
    Path: UnicodeString;
    Bytes: RawByteString;
    Read, Exceeded: Boolean;
  end;

threadvar
  { the host files this engine read that can be read only once (a pipe), each as its read left it: a later read of
    the same path (a second import of a bytecode file, a ShadowRealm's own record of a module, a manifest the root
    config and the command line both name) gets the same bytes instead of waiting on the pipe again. A regular file
    is read each time, so a changed one loads again (ADR 0139). Cleared with the module map (ModulesDone). }
  HeldReads: array of THeldRead;

{ whether Path names the file Held was read from: the same name, or, where the host says which file a name reaches
  without opening it, the same file (a config joins a relative manifest to its directory, a command line may name it
  through a linked directory; two spellings that differ only by "link/.." can be two files). Elsewhere, the same name
  once expanded. }
function SameHeldFile(const Held, Path: UnicodeString): Boolean;
begin
  if Held = Path then Exit(True);
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Result := SameHostFileIdentity(string(Held), string(Path));
  {$ELSE}
  Result := ExpandFileName(string(Held)) = ExpandFileName(string(Path));
  {$IFEND}
end;

function ReadFileBytesBounded(const Path: UnicodeString; MaxBytes: Int64; var B: RawByteString;
  out Exceeded: Boolean): Boolean;
var
  F: TFileStream;
  Bytes: TBytes;
  ReadOnce: Boolean;
  I: Integer;

  { the read's outcome, kept for a later read of a file that can be read only once }
  procedure Hold(ARead: Boolean);
  begin
    if not ReadOnce then Exit;
    SetLength(HeldReads, Length(HeldReads) + 1);
    HeldReads[High(HeldReads)].Path := Path;
    HeldReads[High(HeldReads)].Bytes := B;
    HeldReads[High(HeldReads)].Read := ARead;
    HeldReads[High(HeldReads)].Exceeded := Exceeded;
  end;

begin
  B := '';
  Exceeded := False;
  if Assigned(FileRead) then
  begin
    Result := CallFileRead(Path, B);
    if Result and (MaxBytes >= 0) and (Length(B) > MaxBytes) then
    begin
      B := '';
      Exceeded := True;
      Exit(False);
    end;
    Exit;
  end;
  Result := False;
  if (Path = '') or not HostFileExists(string(Path)) then Exit;
  ReadOnce := not HostPathNamesRegularFile(string(Path));
  if ReadOnce then
    for I := 0 to High(HeldReads) do
      if SameHeldFile(HeldReads[I].Path, Path) then
      begin
        { what the one read left: a pipe read past a limit has lost the bytes after it }
        Exceeded := HeldReads[I].Exceeded or
          ((MaxBytes >= 0) and (Length(HeldReads[I].Bytes) > MaxBytes));
        if Exceeded or not HeldReads[I].Read then Exit;
        B := HeldReads[I].Bytes;
        Exit(True);
      end;
  try
    F := TFileStream.Create(string(Path), fmOpenRead or fmShareDenyNone);
    try
      if not ReadStreamHandleBytes(F.Handle, string(Path), MaxBytes, Bytes, Exceeded) then
      begin
        B := '';
        Hold(False);
        Exit;
      end;
      SetLength(B, Length(Bytes));
      if Length(Bytes) > 0 then Move(Bytes[0], B[1], Length(Bytes));
    finally
      F.Free;
    end;
  except
    on EStreamError do
    begin
      B := '';
      Hold(False);
      Exit;
    end;
  end;
  Hold(True);
  Result := True;
end;

function ReadFileBytes(const Path: UnicodeString; var B: RawByteString): Boolean;
var Exceeded: Boolean;
begin
  Result := ReadFileBytesBounded(Path, -1, B, Exceeded);
end;

threadvar
  { the bytecode file the host module hook answered with (SetHostModuleArtifact), until LoadModule takes it }
  HostModuleArtifact: RawByteString;
  HostModuleArtifactRefusal: UnicodeString;

procedure SetHostModuleArtifact(const Bytes: RawByteString);
begin
  HostModuleArtifact := Bytes;
  HostModuleArtifactRefusal := '';
end;

procedure SetHostModuleArtifactRefusal(const Reason: UnicodeString);
begin
  HostModuleArtifact := '';
  HostModuleArtifactRefusal := Reason;
end;

{ the bytecode file the hook answered with, or the reason it was refused; the hand-over is cleared }
function TakeHostModuleArtifact(out Refusal: UnicodeString): RawByteString;
begin
  Result := HostModuleArtifact;
  Refusal := HostModuleArtifactRefusal;
  HostModuleArtifact := '';
  HostModuleArtifactRefusal := '';
end;

procedure SetHostModuleHook(Hook: THostModuleHook; KeyHook, NoSourceHook: THostModuleKeyHook;
  SupportsFileFormats: Boolean; StandInHook: THostModuleKeyHook);
begin
  HostModules := Hook;
  HostModuleKey := KeyHook;
  HostModuleWithoutSource := NoSourceHook;
  HostModuleStandsIn := StandInHook;
  HostFileFormats := SupportsFileFormats;
end;

procedure SetHostResolveHook(Hook: THostResolveHook);
begin
  HostResolve := Hook;
end;

{ a host module's key, not a path: a specifier with a URL-like scheme of two or more letters (goccia:, node:) or a
  bare one (vitest), which is neither absolute nor relative }
function IsSchemeSpecifier(const Spec: UnicodeString): Boolean;
var I, C: Integer;
begin
  if (Spec = '') or IsAbsoluteFilePath(Spec) or (Copy(Spec, 1, 2) = './') or (Copy(Spec, 1, 3) = '../') or (Spec = '.') or
     (Spec = '..') then Exit(False);
  C := Pos(':', Spec);
  if C = 0 then Exit(Pos('/', Spec) = 0);
  if C < 3 then Exit(False);
  for I := 1 to C - 1 do
    if not CharInSet(Spec[I], ['a'..'z', 'A'..'Z', '0'..'9', '+', '-', '.']) then Exit(False);
  Result := True;
end;

function HostRealFilePath(const Path: UnicodeString): UnicodeString;
begin
  Result := '';
  if not Assigned(FileRead) and IsAbsoluteFilePath(Path) then
    Result := UnicodeString(CanonicalHostPath(string(Path)));
end;

{ a direct entry or a hostless resolver can name an on-disk file }
function HostFileAddress(const Path: UnicodeString): TModuleAddress;
begin
  Result := Default(TModuleAddress);
  Result.Path := Path;
  Result.RealPath := HostRealFilePath(Path);
end;

threadvar
  { ResolvingTypedImport: the request being resolved has an import type (ResolveRequest). The host may resolve another
    one meanwhile, which has its own answer }
  TypedImportRequest: Boolean;

{ a resolution failure travels as its key: #0 and the message (LoadModule throws it) }
function ResolvePath(const Spec, Referrer: UnicodeString): TModuleAddress;
var Base: UnicodeString;
begin
  Result := Default(TModuleAddress);
  if Assigned(HostResolve) then
    case CallHostResolve(Spec, Referrer, Result.Path, Result.RealPath, Result.VirtualKey) of
      1: Exit;
      -1: begin Result.Path := #0 + Result.Path; Exit; end;
      { the error the host made (ResolveError), not a message }
      -2: begin Result.Path := #0#1; Exit; end;
    end;
  if HostPathHasNul(Spec) then
  begin
    Result.Path := #0 + 'Module not found: "' + Spec + '"';
    Exit;
  end;
  if Assigned(HostModules) and IsSchemeSpecifier(Spec) then
  begin
    Result.Path := Spec;
    Result.VirtualKey := True;
    Exit;
  end;
  { a specifier with an unpaired surrogate names no host file, and converting it to look for one would drop the
    surrogate and reach the file named by the rest: a missing module, named as written (ADR 0360) }
  if not IsWellFormedUTF16(Spec) then
  begin
    Result.Path := #0 + 'Module not found: "' + Spec + '"';
    Exit;
  end;
  if IsAbsoluteFilePath(Spec) then Result := HostFileAddress(UnicodeString(ExpandFileName(string(Spec))))
  else
  begin
    if (Referrer = '') or (Referrer[1] = '<') then Base := UnicodeString(HostCurrentDirectory) + '/'
    else Base := UnicodeString(ExtractFilePath(ExpandFileName(string(Referrer))));
    Result := HostFileAddress(UnicodeString(ExpandFileName(string(Base + Spec))));
  end;
  { a .cjs file is CommonJS, which no import loads as module code, judged by the file it is (ADR 0223); the host's
    resolver refuses it too }
  if (Referrer <> '') and not TypedImportRequest and
     (((Result.RealPath <> '') and IsCommonJSFileName(UTF8Encode(Result.RealPath))) or
      ((Result.RealPath = '') and IsCommonJSFileName(UTF8Encode(Result.Path)))) then
    Result.Path := #0 + CommonJSFileMessage(Spec);
end;

function ResolveModuleSpecifier(const Spec, Referrer: UnicodeString): UnicodeString;
begin
  Result := ResolvePath(Spec, Referrer).Path;
end;

threadvar
  ProvidedPath, ProvidedSrc: UnicodeString;
  { SetProvidedSource's RunName when it is a host's stdin name, else '' }
  ProvidedName: UnicodeString;
  { ImportSiteNow }
  SitePath: UnicodeString;
  SiteLine, SiteColumn: Integer;

  CompletionWanted: Boolean;
  { the id of the provided entry's record once it is loaded (RunModuleFile), else -1 }
  CompletionModule: Integer;
  Completion: TValue;
  CompletionRootedGen: Integer;

{ the engine's table of load failure records: an ephemeron table (Goccia.Weak) keyed by each failure's error. The
  record stays beside its error, not on it, so the error's own properties (what a heap snapshot keeps) are unchanged,
  a caught error is not kept alive, and no other value can reach the record through a prototype or a proxy }
function LoadFailureTableCall(Fn: TNativeFn; Key, Value: TValue; Argc: Integer; out Res: TValue): Boolean;
var A: array[0..3] of TValue;
begin
  A[0] := VUndefined;
  A[1] := LoadFailureTable;
  A[2] := Key;
  A[3] := Value;
  Result := Fn(@A[0], Argc, Res);
end;

{ V's record of a load failure, '' when it has none }
function LoadFailureRecord(V: TValue): UnicodeString;
var R: TValue;
begin
  Result := '';
  if not IsObject(LoadFailureTable) or not IsObject(V) then Exit;
  if LoadFailureTableCall(@TableGetNative, V, VUndefined, 2, R) and IsString(R) then Result := StrToUnicode(StrOf(R));
end;

{ a field of a record: its length, a colon, then the text, so any path round-trips }
function RecordField(const Text: UnicodeString): UnicodeString;
begin
  Result := IntToStr(Length(Text)) + ':' + Text;
end;

{ the next field of Text from At (advanced past it); False when Text is not a record }
function NextRecordField(const Text: UnicodeString; var At: Integer; out Field: UnicodeString): Boolean;
var Colon, Len: Integer;
begin
  Result := False;
  Field := '';
  Colon := At;
  while (Colon <= Length(Text)) and (Text[Colon] <> ':') do Inc(Colon);
  if (Colon > Length(Text)) or not TryStrToInt(string(Copy(Text, At, Colon - At)), Len) or (Len < 0) or
     (Colon + Len > Length(Text)) then Exit;
  Field := Copy(Text, Colon + 1, Len);
  At := Colon + 1 + Len;
  Result := True;
end;

{ records a load failure for the pending error, when it is an object without one: the innermost failure's stays }
procedure RecordLoadFailure(Parse: Boolean; const Path: UnicodeString; Line, Column: Integer;
  const Name, Suggestion, Feature: UnicodeString);
var Resolved, Text: UnicodeString; R: TValue;
begin
  if not IsObject(LoadFailureTable) or not IsObject(Pending) or (LoadFailureRecord(Pending) <> '') then Exit;
  Resolved := '';
  if not Parse and Assigned(TakeLoadFailureResolved) then Resolved := TakeLoadFailureResolved();
  Text := RecordField(BoolToStr(Parse, '1', '0')) + RecordField(Path) + RecordField(IntToStr(Line)) +
    RecordField(IntToStr(Column)) + RecordField(Name) + RecordField(Suggestion) + RecordField(Feature) +
    RecordField(Resolved);
  { the text allocated and rooted first: Pending is read after it, so a moving collection cannot leave it stale }
  PushRoot(StrFromUnicode(Text));
  LoadFailureTableCall(@TableSetNative, Pending, RootAt(TempTop - 1), 3, R);
  PopRoots(1);
end;

function DescribeLoadFailure(V: TValue; out Failure: TModuleLoadFailure): Boolean;
var Text, Kind, LineText, ColumnText: UnicodeString; At: Integer;
begin
  Failure := Default(TModuleLoadFailure);
  Text := LoadFailureRecord(V);
  At := 1;
  Result := (Text <> '') and NextRecordField(Text, At, Kind) and NextRecordField(Text, At, Failure.Path) and
    NextRecordField(Text, At, LineText) and NextRecordField(Text, At, ColumnText) and
    NextRecordField(Text, At, Failure.Name) and NextRecordField(Text, At, Failure.Suggestion) and
    NextRecordField(Text, At, Failure.Feature) and NextRecordField(Text, At, Failure.Resolved);
  if not Result then
  begin
    Failure := Default(TModuleLoadFailure);
    Exit;
  end;
  Failure.Parse := Kind = '1';
  Failure.Line := StrToIntDef(LineText, 0);
  Failure.Column := StrToIntDef(ColumnText, 0);
end;

function ImportSiteNow(out Path: UnicodeString; out Line, Column: Integer): Boolean;
begin
  Path := SitePath;
  Line := SiteLine;
  Column := SiteColumn;
  Result := Path <> '';
end;

procedure SetEntryCompletionWanted(Wanted: Boolean);
begin
  RootInEngine(CompletionRootedGen, [@Completion]);
  Completion := VUndefined;
  CompletionWanted := Wanted;
  CompletionModule := -1;
end;

function EntryCompletion: TValue;
begin
  if SameEngine(CompletionRootedGen) then Result := Completion else Result := VUndefined;
end;

{ M is the provided entry, compiled to keep its completion value: its record once it is loaded, and until then, while
  nothing evaluates, the one made for its path, which is no virtual or data module's }
function IsCompletionEntry(M: TModRec): Boolean;
var P: UnicodeString; Id: Integer;
begin
  if not CompletionWanted then Exit(False);
  Id := CompletionModule;
  if Id >= 0 then Exit(M.Id = Id);
  P := ProvidedPath;
  Result := (P <> '') and (M.Address.Path = P) and not M.Address.VirtualKey and (M.Address.ModuleType = '') and
    (M.Address.ScriptOrigin = '');
end;

function ProvidedEntryName(const Path, RunName: UnicodeString): UnicodeString;
begin
  if (Path <> '') and IsStdinSourceName(RunName) then Result := RunName else Result := Path;
end;

procedure SetProvidedSource(const Path, Source: UnicodeString; const RunName: UnicodeString);
begin
  ProvidedPath := Path;
  ProvidedSrc := Source;
  if ProvidedEntryName(Path, RunName) <> Path then ProvidedName := RunName else ProvidedName := '';
end;

function ReadSource(const Address: TModuleAddress; var Src: UnicodeString): Boolean;
var B: RawByteString; P: UnicodeString;
begin
  P := ProvidedPath;
  if (P <> '') and (P = Address.Path) then
  begin
    Src := ProvidedSrc;
    if (Src <> '') and (Src[1] = #$FEFF) then Delete(Src, 1, 1);
    Exit(True);
  end;
  Result := ReadModuleBytes(Address.Path, Address.FilePath, B);
  if not Result then Exit;
  SetCodePage(B, CP_UTF8, False);
  Src := UTF8DecodeKeepingNoncharacters(B);
  if (Src <> '') and (Src[1] = #$FEFF) then Delete(Src, 1, 1);
end;

{ whether AType is an import type the engine loads (LoadTypedModule) }
function IsModuleType(const AType: UnicodeString): Boolean;
begin
  Result := (AType = 'json') or (AType = 'text') or (AType = 'bytes');
end;

{ a request key (ModuleRequestKey) resolved against its referrer: its specifier as written, with its import type }
function ResolveRequest(const Req, Referrer: UnicodeString): TModuleAddress;
var Spec, AType: UnicodeString; Outer: Boolean; StandsIn: THostModuleKeyHook;
begin
  { a key ModuleRequestParts cannot read, which neither a compile nor a verified bytecode file gives, is taken as a
    specifier with no type }
  if not ModuleRequestParts(Req, Spec, AType) then
  begin
    Spec := Req;
    AType := '';
  end;
  if (AType = '') and (Spec = HostSourceSpecifier) then
  begin
    Result := Default(TModuleAddress);
    Result.Path := Spec;
    Exit;
  end;
  Outer := TypedImportRequest;
  TypedImportRequest := AType <> '';
  try
    Result := ResolvePath(Spec, Referrer);
  finally
    TypedImportRequest := Outer;
  end;
  { a type the engine does not load is refused whatever the module is }
  if Result.VirtualKey and IsModuleType(AType) then
  begin
    StandsIn := HostModuleStandsIn;
    if Assigned(StandsIn) and StandsIn(Result.Path) then Exit;
  end;
  Result.ModuleType := AType;
end;

{ Different extensions can select the same implicit data or text loader. }
function ImplicitDataFormat(const Path: UnicodeString): string;
var Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(string(Path)));
  if IsTextAssetExtension(Ext) then Exit(EXT_TXT);
  if IsJSON5Extension(Ext) then Exit(EXT_JSON5);
  if IsYAMLExtension(Ext) then Exit(EXT_YAML);
  if IsStructuredDataExtension(Ext) then Exit(Ext);
  Result := '';
end;

type
  TRecordList = TList<TModRec>;

threadvar
  { the records that are not superseded, the first of those under each key, the others chained after it in the order
    the records were made (Mods): RecordTable's by RecordKey (NextByKey), PathTable's by the name each was loaded under,
    Address.Path (NextByPath). RecordCodePage is the code page RecordKey folded the keys under. RecordTable is a
    TDictionary because its keys are byte strings, as TNameIndex's are: TOrderedStringMap hashes and compares UTF-16
    strings, and THashMap a string key's address. It hashes with Goccia.StringHash's seed, as every table of names a
    program or a file chooses does (#3661) }
  RecordTable: TDictionary<RawByteString, TModRec>;
  RecordCodePage: TSystemCodePage;
  PathTable: TOrderedStringMap<TModRec>;
  { the records made for the host (HostOwned), in the order they were made }
  HostRecords: TRecordList;

procedure AppendBytes(var Key: RawByteString; const Bytes; Count: Integer);
var At: Integer;
begin
  At := Length(Key);
  SetLength(Key, At + Count);
  if Count > 0 then Move(Bytes, Key[At + 1], Count);
end;

{ S's length, then its UTF-16 code units as they are }
procedure AppendUTF16(var Key: RawByteString; const S: UnicodeString);
var N: Integer;
begin
  N := Length(S);
  AppendBytes(Key, N, SizeOf(N));
  if N > 0 then AppendBytes(Key, S[1], N * SizeOf(WideChar));
end;

{ the key under which FindModule finds the record of Address in Realm: the realm, whether the key is a virtual one,
  the module type, the script origin, and the path FindModule compares. A host file's real path is converted and
  folded as SameText compares it (to the system code page, ASCII letters in one case), so two spellings SameText
  equates share a key, and the host's identity of the file (SameHostFileIdentity) decides between them as it did }
function RecordKey(Realm: Integer; const Address: TModuleAddress): RawByteString;
var Folded: AnsiString; I: Integer; Kind: Byte;
begin
  Result := '';
  AppendBytes(Result, Realm, SizeOf(Realm));
  Kind := Ord(Address.VirtualKey);
  AppendBytes(Result, Kind, 1);
  AppendUTF16(Result, Address.ModuleType);
  AppendUTF16(Result, Address.ScriptOrigin);
  if Address.RealPath = '' then
  begin
    Kind := 0;
    AppendBytes(Result, Kind, 1);
    AppendUTF16(Result, Address.Path);
    Exit;
  end;
  Kind := 1;
  AppendBytes(Result, Kind, 1);
  Folded := AnsiString(Address.RealPath);
  UniqueString(Folded);
  for I := 1 to Length(Folded) do
    if Folded[I] in ['A'..'Z'] then Folded[I] := AnsiChar(Ord(Folded[I]) + 32);
  if Folded <> '' then AppendBytes(Result, Folded[1], Length(Folded));
end;

procedure IndexRecordKey(M: TModRec);
var Key: RawByteString; Last: TModRec;
begin
  M.NextByKey := nil;
  Key := RecordKey(M.Realm, M.Address);
  if not RecordTable.TryGetValue(Key, Last) then
  begin
    RecordTable.Add(Key, M);
    Exit;
  end;
  while Last.NextByKey <> nil do Last := Last.NextByKey;
  Last.NextByKey := M;
end;

{ RecordTable built again from Mods, its keys folded under the code page in force }
procedure RebuildRecordTable;
var M: TModRec;
begin
  if RecordTable = nil then RecordTable := TDictionary<RawByteString, TModRec>.Create(TSeededRawByteStringComparer.Create)
  else RecordTable.Clear;
  RecordCodePage := DefaultSystemCodePage;
  try
    for M in Mods do
    begin
      M.NextByKey := nil;
      if not M.Superseded then IndexRecordKey(M);
    end;
  except
    { half a table would find only half the records: the next use builds it again }
    FreeAndNil(RecordTable);
    raise;
  end;
end;

{ room in List for one more, so that adding it asks for no memory }
procedure RoomForOne(List: TList<TModRec>);
begin
  if List.Count = List.Capacity then List.Capacity := List.Count * 2 + 4;
end;

{ M, made now, added to the records (Mods) and to the tables, or, when the system has no memory for that, freed and in
  none of them }
procedure AddRecord(M: TModRec);
var Last: TModRec;
begin
  try
    RoomForOne(Mods);
    if M.HostOwned then
    begin
      if HostRecords = nil then HostRecords := TRecordList.Create;
      RoomForOne(HostRecords);
    end;
    if PathTable = nil then PathTable := TOrderedStringMap<TModRec>.Create;
    if (RecordTable = nil) or (RecordCodePage <> DefaultSystemCodePage) then RebuildRecordTable;
    IndexRecordKey(M);
    M.NextByPath := nil;
    if not PathTable.TryGetValue(M.Address.Path, Last) then PathTable.Add(M.Address.Path, M)
    else
    begin
      while Last.NextByPath <> nil do Last := Last.NextByPath;
      Last.NextByPath := M;
    end;
  except
    { the record's key may be in the table, which is built again from Mods }
    FreeAndNil(RecordTable);
    M.Free;
    raise;
  end;
  Mods.Add(M);
  if M.HostOwned then HostRecords.Add(M);
end;

{ M superseded (a newer version of its file loaded, or an aborted run's record): no table finds it any more. A
  RecordTable folded under another code page is left as it is: the next lookup builds it again without M. It can be
  asked for again when the system had no memory for it, so M says last that it is done }
procedure Supersede(M: TModRec);
var Key: RawByteString; Prev: TModRec;
begin
  if M.Superseded then Exit;
  if (RecordTable <> nil) and (RecordCodePage = DefaultSystemCodePage) then
  begin
    Key := RecordKey(M.Realm, M.Address);
    if RecordTable.TryGetValue(Key, Prev) then
      if Prev = M then
      begin
        if M.NextByKey = nil then RecordTable.Remove(Key)
        else RecordTable[Key] := M.NextByKey;
      end
      else
      begin
        while (Prev.NextByKey <> nil) and (Prev.NextByKey <> M) do Prev := Prev.NextByKey;
        if Prev.NextByKey = M then Prev.NextByKey := M.NextByKey;
      end;
    M.NextByKey := nil;
  end;
  if (PathTable <> nil) and PathTable.TryGetValue(M.Address.Path, Prev) then
  begin
    if Prev = M then
    begin
      if M.NextByPath = nil then PathTable.Remove(M.Address.Path)
      else PathTable.AddOrSetValue(M.Address.Path, M.NextByPath);
    end
    else
    begin
      while (Prev.NextByPath <> nil) and (Prev.NextByPath <> M) do Prev := Prev.NextByPath;
      if Prev.NextByPath = M then Prev.NextByPath := M.NextByPath;
    end;
    M.NextByPath := nil;
  end;
  M.Superseded := True;
end;

procedure FreeRecordTables;
begin
  FreeAndNil(RecordTable);
  FreeAndNil(PathTable);
  FreeAndNil(HostRecords);
end;

type
  { the module records a walk of the graph met, in the order it met them. Whether it holds one is answered by walking
    them below NAME_INDEX_MIN_COUNT and through a table from there on, as a module's names are (ADR 0279) }
  TRecordSet = class
  private
    FItems: TRecordList;
    FIndex: THashMap<TModRec, Boolean>;
  public
    constructor Create;
    destructor Destroy; override;
    function Contains(M: TModRec): Boolean;
    { M added unless the set holds it already: False then }
    function Add(M: TModRec): Boolean;
    { M added, which the set does not hold }
    procedure Append(M: TModRec);
    property Items: TRecordList read FItems;
  end;

constructor TRecordSet.Create;
begin
  inherited Create;
  FItems := TRecordList.Create;
end;

destructor TRecordSet.Destroy;
begin
  FIndex.Free;
  FItems.Free;
  inherited Destroy;
end;

function TRecordSet.Contains(M: TModRec): Boolean;
var I: Integer;
begin
  if FItems.Count < NAME_INDEX_MIN_COUNT then
  begin
    for I := 0 to FItems.Count - 1 do
      if FItems[I] = M then
      begin
        CountModuleRecordLookup(I + 1);
        Exit(True);
      end;
    CountModuleRecordLookup(FItems.Count);
    Exit(False);
  end;
  if FIndex = nil then
  begin
    FIndex := THashMap<TModRec, Boolean>.Create;
    for I := 0 to FItems.Count - 1 do FIndex.AddOrSetValue(FItems[I], True);
  end;
  CountModuleRecordLookup(1);
  Result := FIndex.ContainsKey(M);
end;

function TRecordSet.Add(M: TModRec): Boolean;
begin
  Result := not Contains(M);
  if Result then Append(M);
end;

procedure TRecordSet.Append(M: TModRec);
begin
  FItems.Add(M);
  if FIndex <> nil then FIndex.AddOrSetValue(M, True);
end;

{ the running realm's record of a resolved address. Virtual and disk modules have separate identities. The records
  compared are those RecordTable keeps under the address's key, the first of them the walk of every record found }
function FindModule(const Address: TModuleAddress): TModRec;
var M, Next: TModRec; Probes: Integer;
begin
  Result := nil;
  if (RecordTable = nil) or (RecordCodePage <> DefaultSystemCodePage) then RebuildRecordTable;
  Probes := 0;
  if RecordTable.TryGetValue(RecordKey(CurRealm, Address), Next) then
    while Next <> nil do
    begin
      M := Next;
      Next := M.NextByKey;
      Inc(Probes);
      if M.Superseded or (M.Realm <> CurRealm) or (M.Address.ModuleType <> Address.ModuleType) or
         (M.Address.VirtualKey <> Address.VirtualKey) or (M.Address.ScriptOrigin <> Address.ScriptOrigin) then Continue;
      if Address.RealPath = '' then
      begin
        if (M.Address.RealPath = '') and (M.Address.Path = Address.Path) then
        begin
          Result := M;
          Break;
        end;
      end
      else if (M.Address.RealPath = Address.RealPath) or
        (SameText(M.Address.RealPath, Address.RealPath) and
          SameHostFileIdentity(string(M.Address.RealPath), string(Address.RealPath))) then
      begin
        if HostFileFormats and (Address.ModuleType = '') and (M.Address.Path <> Address.Path) and
           (ImplicitDataFormat(M.Address.Path) <> ImplicitDataFormat(Address.Path)) then Continue;
        Result := M;
        Break;
      end;
    end;
  CountModuleRecordLookup(Probes);
end;

{ the record a request for Address gets, nil when it has to load one: a record whose load an exception ended (LoadEnded)
  goes }
function FindForLoad(const Address: TModuleAddress): TModRec;
begin
  Result := FindModule(Address);
  if (Result = nil) or Result.LoadEnded then Exit;
  Supersede(Result);
  Result := nil;
end;

function IsHostOwnedModule(M: TModRec): Boolean;
begin
  Result := M.HostOwned or (M.Id < EntryModuleMark);
end;

function LoadMayWait: Boolean;
begin
  Result := HookMayWait;
end;

{ the host answered HOST_MODULE_LATER for Path: the import() or entry whose graph is loading waits, any other load
  fails }
function SourceComesLater(const Path: UnicodeString): Boolean;
begin
  if LastAttempt then
    Exit(ThrowTypeError('The module ' + QuotedStr(StackSourceForDisplay(Path)) +
      ' never came, and nothing is left that could supply it'));
  if LoadPass = 0 then
    Exit(ThrowTypeError('The module ' + QuotedStr(StackSourceForDisplay(Path)) +
      ' comes later, and nothing can wait for it here'));
  LoadWaits := True;
  Result := False;
end;

function ClosedCell(V: TValue): TValue; forward;
function HasModuleSource(M: TModRec): Boolean; forward;
function ModuleSourceOf(M: TModRec): TValue; forward;
function MakeHostModule(const Address: TModuleAddress; Exp: TValue; var M: TModRec): Boolean; forward;

function DataParseFailed(const What: UnicodeString): Boolean;
var E, M: TValue; IsSyntax: Boolean;
begin
  Result := False;
  E := Pending;
  IsSyntax := False;
  if not IsObject(E) or not ProtoChainHas(E, SyntaxErrorProto, IsSyntax) or not IsSyntax then Exit;
  if not GetV(E, AtomOf('message'), M) or not IsString(M) then Exit;
  Result := ThrowError('SyntaxError', 'Failed to parse ' + What + ': ' + StrToUnicode(StrOf(M)));
end;

{ ParseJSONModule's SyntaxError (16.2.1.8.2), named after the module as the host's data formats name theirs
  (docs/errors.md) }
function JSONModuleParseFailed(const Path: UnicodeString): Boolean;
var Spec: UnicodeString;
begin
  if Assigned(ModuleSpecifierHook) then Spec := ModuleSpecifierHook(Path) else Spec := Path;
  Result := DataParseFailed('JSON module "' + Spec + '"');
end;

{ a module of a non-JavaScript type, a Synthetic Module Record with the one export default, evaluated at once:
  'json' (ParseJSONModule), 'text' (the import text proposal: the source decoded as UTF-8) and 'bytes' (the
  import bytes proposal: a Uint8Array over an immutable ArrayBuffer) }
function LoadTypedModule(const Address: TModuleAddress; var M: TModRec): Boolean;
var K: Integer; AType, Src: UnicodeString; B: RawByteString; V, Tbl: TValue; Encoded: TBytes;
begin
  AType := Address.ModuleType;
  if not IsModuleType(AType) then
    Exit(ThrowTypeError('Unsupported module type ''' + AType + ''''));
  { a host's virtual module (an address, not a path) reinterprets the source it stores }
  if Address.VirtualKey then
  begin
    if not Assigned(HostModules) then Exit(ModuleReadFailed(Address.Path));
    K := CallHostModules(Address.Path, '', True, V);
    { (the name a mock module's source is located under and the base it resolves from: a typed module has no use for
      either) }
    HostSourceDiagPath := '';
    HostSourceImportBase := '';
    if K = -1 then Exit(False);
    if K = HOST_MODULE_LATER then Exit(SourceComesLater(Address.Path));
    if K <> 2 then Exit(ModuleReadFailed(Address.Path));
    Src := StrToUnicode(StrOf(V));
  end;
  if AType = 'bytes' then
  begin
    if Address.VirtualKey then
    begin
      { a virtual module's text as TextEncoder encodes it: an unpaired surrogate is EF BF BD, not dropped }
      Encoded := EncodeUTF8WithReplacement(Src);
      SetLength(B, Length(Encoded));
      if Length(Encoded) > 0 then Move(Encoded[0], B[1], Length(Encoded));
    end
    else if not ReadModuleBytes(Address.Path, Address.FilePath, B) then Exit(ModuleReadFailed(Address.Path));
    if not BytesHook(B, V) then Exit(False);
  end
  else
  begin
    if not Address.VirtualKey and not ReadSource(Address, Src) then Exit(ModuleReadFailed(Address.Path));
    if AType = 'text' then
    begin
      if not StrFromUnicodeChecked(Src, V) then Exit(False);
    end
    else if not JSONTextHook(Src, V) then Exit(JSONModuleParseFailed(Address.Path));
  end;
  if (AType = 'json') and Assigned(JSONExportsHook) then
  begin
    if not JSONExportsHook(V, Tbl) then Exit(False);
    if IsObject(Tbl) then Exit(MakeHostModule(Address, Tbl, M));
  end;
  PushRoot(V);
  M := TModRec.Create;
  M.Address := Address;
  M.Id := Mods.Count;
  M.HostOwned := HostLoading;
  AddRecord(M);
  SetRoot(M, rError, VUndefined);
  M.Info := TModuleInfo.Create;
  SetLength(M.Info.LocalExports, 1);
  M.Info.LocalExports[0].ExportName := 'default';
  M.Info.LocalExports[0].Slot := 0;
  M.Info.SlotCount := 1;
  Tbl := MkPtr(NewModCells(1));
  SetRoot(M, rTable, Tbl);
  Tbl := ClosedCell(RootAt(TempTop - 1));
  ValueArrayStore(ModCellsOf(ObjOf(GetRoot(M, rTable))), 0, Tbl);
  PopRoots(1);
  M.LoadEnded := True;
  M.Status := msEvaluated;
  Result := True;
end;

{ a synthetic module (16.2.1.8) of the host's: Exp its names and values, interleaved }
function MakeHostModule(const Address: TModuleAddress; Exp: TValue; var M: TModRec): Boolean;
var
  I, N, Base: Integer;
  V: TValue;
  E: PValueArray;
  Entries: array of TModEntry;
  Names: TDictionary<UnicodeString, Byte>;
  NewModule: TModRec;
begin
  if not IsObject(Exp) or (ObjOf(Exp)^.OKind <> okArray) then
    Exit(ThrowTypeError('host module ' + QuotedStr(Address.Path) + ': exports are not a list'));
  E := ObjOf(Exp)^.Elements;
  if (ArrayLength(ObjOf(Exp)) <> E^.Len) or Odd(E^.Len) then
    Exit(ThrowTypeError('host module ' + QuotedStr(Address.Path) + ': exports must be name-value pairs'));

  { Validate before allocating cells or publishing the module record. }
  N := E^.Len div 2;
  SetLength(Entries, N);
  Names := TDictionary<UnicodeString, Byte>.Create(TSeededUnicodeStringComparer.Create);
  try
    for I := 0 to N - 1 do
    begin
      if not IsString(E^.Data[2 * I]) then
        Exit(ThrowTypeError('host module ' + QuotedStr(Address.Path) + ': an export name is not a string'));
      if E^.Data[2 * I + 1] = VHole then
        Exit(ThrowTypeError('host module ' + QuotedStr(Address.Path) + ': an export value is missing'));
      Entries[I].ExportName := StrToUnicode(StrOf(E^.Data[2 * I]));
      Entries[I].Slot := I;
      if not Names.TryAdd(Entries[I].ExportName, 0) then
        Exit(ThrowTypeError('host module ' + QuotedStr(Address.Path) + ': duplicate export ' + QuotedStr(Entries[I].ExportName)));
    end;
  finally
    Names.Free;
  end;

  Base := TempTop;
  PushRoot(Exp);
  try
    PushRoot(MkPtr(NewModCells(N)));
    for I := 0 to N - 1 do
    begin
      E := ObjOf(RootAt(Base))^.Elements;
      V := ClosedCell(E^.Data[2 * I + 1]);
      ValueArrayStore(ModCellsOf(ObjOf(RootAt(Base + 1))), I, V);
    end;
    NewModule := TModRec.Create;
    try
      NewModule.Address := Address;
      NewModule.Id := Mods.Count;
      NewModule.HostOwned := HostLoading;
      NewModule.Info := TModuleInfo.Create;
      NewModule.Info.LocalExports := Entries;
      NewModule.Info.SlotCount := N;
      NewModule.LoadEnded := True;
      NewModule.Status := msEvaluated;
      SetRoot(NewModule, rError, VUndefined);
      SetRoot(NewModule, rTable, RootAt(Base + 1));
    except
      NewModule.Free;
      raise;
    end;
    AddRecord(NewModule);
    M := NewModule;
  finally
    PopRoots(TempTop - Base);
  end;
  Result := True;
end;

{ 16.2.1.5.1 LoadRequestedModules (synchronously, from files): the module at Path and everything it requests }
{ hard links are distinct module addresses, but the host's source stays private through each of them }
function SameFileAsHostModule(const Address: TModuleAddress): Boolean;

  function Same(R: TModRec): Boolean;
  begin
    Result := (R.Address.RealPath <> '') and ((R.Address.RealPath = Address.RealPath) or
      SameHostFileIdentity(string(Address.RealPath), string(R.Address.RealPath)));
  end;

var R: TModRec; I, Probes: Integer;
begin
  Result := False;
  if Address.RealPath = '' then Exit;
  { the host's records: those before the entry's mark, and those made for the host since (HostRecords) }
  Probes := 0;
  try
    for I := 0 to EntryModuleMark - 1 do
    begin
      if I >= Mods.Count then Break;
      Inc(Probes);
      if Same(Mods[I]) then Exit(True);
    end;
    if HostRecords <> nil then
      for R in HostRecords do
        if R.Id >= EntryModuleMark then
        begin
          Inc(Probes);
          if Same(R) then Exit(True);
        end;
  finally
    CountModuleRecordLookup(Probes);
  end;
end;

threadvar
  SourcePhaseRequest: Boolean;
  ArtifactCheck: TArtifactCheck;
  ProvidedArtifactPath: UnicodeString;
  ProvidedArtifactRealPath: UnicodeString;
  ProvidedArtifactBytes: RawByteString;

{ FPC 3.3.1 writes a call of a procedural threadvar as a direct call of the variable in its GNU assembler output
  (`call U_$...`, for the AFL build, -Aas): called through a local copy, it is called through a register }
function CallArtifactCheck(const A: TGocciaArtifact; var Err: UnicodeString): Boolean;
var H: TArtifactCheck;
begin
  H := ArtifactCheck;
  Result := H(A, Err);
end;

{ Address is the entry whose source the host gave: that source is its code, whatever its file name says or names }
function IsProvidedSource(const Address: TModuleAddress): Boolean;
var P, ArtifactPath: UnicodeString;
begin
  P := ProvidedPath;
  ArtifactPath := ProvidedArtifactPath;
  Result := (P <> '') and (Address.Path = P) and (ArtifactPath <> P) and not Address.VirtualKey and
    (Address.ModuleType = '') and (Address.ScriptOrigin = '');
end;

function ResolvingSourcePhase: Boolean;
begin
  Result := SourcePhaseRequest;
end;

function ResolvingTypedImport: Boolean;
begin
  Result := TypedImportRequest;
end;

{ request Req of M is evaluated (an eager or deferred import, a re-export), not only a source phase import }
function EvaluatedRequest(M: TModRec; const Req: UnicodeString): Boolean;
var Probes: Integer;
begin
  Result := M.Info.RequestPhases(Req, Probes) <> 0;
  CountModuleRequestLookup(Probes);
end;

procedure SetArtifactCheck(Check: TArtifactCheck);
begin
  ArtifactCheck := Check;
end;

function ArtifactModulePath(const GbcPath, SourcePath: UnicodeString): UnicodeString;
var Ext: UnicodeString;
begin
  Ext := UnicodeString(ExtractFileExt(string(SourcePath)));
  if (Ext = '') or SameText(string(Ext), '.gbc') then Ext := '.js';
  Result := UnicodeString(ChangeFileExt(string(GbcPath), string(Ext)));
end;

function BytecodeFileModulePath(const GbcPath: UnicodeString): UnicodeString;
var B: RawByteString; Src, Err: UnicodeString; Exceeded: Boolean;
begin
  if not ModuleRecordExists(GbcPath) and ReadFileBytesBounded(GbcPath, GOCCIA_GBC_MAX_FILE_BYTES, B, Exceeded) and
     ArtifactSourcePath(PByte(B), Length(B), Src, Err) then Result := ArtifactModulePath(GbcPath, Src)
  else Result := GbcPath;
end;

{ Follow a source file alias too. A standalone artifact still has a logical source address. }
function ArtifactRealModulePath(const Gbc: TModuleAddress; const Path: UnicodeString): UnicodeString;
var SourcePath: UnicodeString;
begin
  if Gbc.RealPath = '' then Exit(HostRealFilePath(Path));
  SourcePath := ArtifactModulePath(Gbc.RealPath, Path);
  Result := HostRealFilePath(SourcePath);
  if Result = '' then Result := SourcePath;
end;

procedure SetProvidedArtifact(const Path, GbcPath: UnicodeString; const Bytes: RawByteString);
begin
  ProvidedArtifactPath := Path;
  ProvidedArtifactRealPath := ArtifactRealModulePath(HostFileAddress(GbcPath), Path);
  ProvidedArtifactBytes := Bytes;
end;

threadvar
  { the base each Script's code resolves its imports from, by -ModuleId - 1 (NewScriptReferrer) }
  ScriptBases: array of UnicodeString;

function NewScriptReferrer(const Path, GbcPath: UnicodeString): Integer;
var Base: UnicodeString; N: Integer;
begin
  if GbcPath <> '' then Base := ArtifactRealModulePath(HostFileAddress(GbcPath), Path)
  else Base := HostRealFilePath(Path);
  if Base = '' then Base := Path;
  N := Length(ScriptBases);
  SetLength(ScriptBases, N + 1);
  ScriptBases[N] := Base;
  Result := -(N + 1);
end;

{ the base of a Script's code with ModuleId Id (< 0), '' for none }
function ScriptBaseOf(Id: Integer): UnicodeString;
begin
  if (Id < 0) and (-Id <= Length(ScriptBases)) then Result := ScriptBases[-Id - 1] else Result := '';
end;

procedure MarkScriptTemplates(T: PFuncTemplate; ModuleId: Integer);
var I: Integer;
begin
  if (T = nil) or (T^.ModuleId <> 0) then Exit;
  T^.ModuleId := ModuleId;
  for I := 0 to High(T^.Children) do MarkScriptTemplates(T^.Children[I], ModuleId);
  MarkScriptTemplates(T^.FieldInit, ModuleId);
end;

function LoadModule(const Address: TModuleAddress; var M: TModRec;
  const CompanionSource: UnicodeString = ''): Boolean; forward;

{ the name a module's code reports in stack frames and diagnostics: a host file's real path (ADR 0217), the file
  its import.meta and relative imports already use, so a module reached through a symlink names its target; the
  entry the host provided (its source or its bytecode) keeps the name it was run under, and a virtual module or a
  Script's imports their address. A real path a virtual module's address claims is not taken: the file keeps its own
  spelling, so a frame never names two modules. An entry run under a host's stdin name (<stdin>) reports that
  name, not the address the host made of it }
function DiagnosticPathOf(const Address: TModuleAddress): UnicodeString;
var IsHostKey: THostModuleKeyHook;
begin
  if (ProvidedName <> '') and (Address.Path = ProvidedPath) and (Address.ScriptOrigin = '') and
     (Address.ModuleType = '') then Exit(ProvidedName);
  Result := Address.Path;
  if (Address.RealPath = '') or (Address.RealPath = Address.Path) or Address.VirtualKey or
     (Address.ScriptOrigin <> '') or (Address.Path = ProvidedPath) or (Address.Path = ProvidedArtifactPath) then Exit;
  IsHostKey := HostModuleKey;
  if Assigned(IsHostKey) then
  begin
    { the lookup may run the host's code: what is pending stays as it was }
    PushRoot(Pending);
    try
      Pending := VUndefined;
      if IsHostKey(Address.RealPath) then Exit;
    finally
      Pending := RootAt(TempTop - 1);
      PopRoots(1);
    end;
  end;
  Result := Address.RealPath;
end;

{ where M's diagnostics are located: a Script's imports at the name the Script was run under (#3614), any other
  module at its diagnostic path }
function DiagnosticSource(M: TModRec): UnicodeString;
begin
  Result := M.Address.ScriptName;
  if Result = '' then Result := M.Address.ScriptOrigin;
  if Result = '' then Result := M.DiagPath;
  if Result = '' then Result := M.Address.Path;
end;

{ the file a host's resolution decision for one of M's requests is made in (ImportSiteNow), which a capability audit
  records: a Script's imports their entry's address, not the name DiagnosticSource shows }
function SiteSource(M: TModRec): UnicodeString;
begin
  Result := M.Address.ScriptOrigin;
  if Result = '' then Result := DiagnosticSource(M);
end;

function NativeModuleHasNoSource(const Address: TModuleAddress): Boolean;
var Hook: THostModuleKeyHook;
begin
  Hook := HostModuleWithoutSource;
  Result := Address.VirtualKey and Assigned(Hook) and Hook(Address.Path);
end;

const NoSourcePhaseRepresentation = 'A source text module has no source phase representation';

{ whether M's requests were not all loaded: LinkRequests did not run or failed }
function RequestsUnloaded(M: TModRec): Boolean;
begin
  Result := (M.Status = msNew) and (M.Info <> nil) and (M.RequestsState = 0) and (Length(M.Info.Requests) > 0);
end;

{ M's requests resolved against its path and loaded, each in M.Deps. When the source of one comes later the others are
  still loaded, so that the host is asked for the whole graph it can reach, and the result is False with LoadWaits and no
  error pending; an error of any of them is the result instead. }
function LinkRequests(M: TModRec): Boolean; forward;

function WalkRequests(M: TModRec): Boolean;
var Resolved: TModuleAddress; Path, Site: UnicodeString; I: Integer; D: TModRec;
  SourceOnly, Waits, Loaded: Boolean;
begin
  { two modules of the graph that is loading import M: its requests were walked for the first }
  if (LoadPass <> 0) and (M.WaitPass = LoadPass) then
  begin
    LoadWaits := True;
    Exit(False);
  end;
  Path := DiagnosticSource(M);
  Site := SiteSource(M);
  M.RequestsState := 1;
  Result := False;
  Waits := False;
  SetLength(M.Deps, Length(M.Info.Requests));
  { after a wait the records found then are M's: only what is missing is loaded }
  if M.WaitPass = 0 then
    for I := 0 to High(M.Deps) do M.Deps[I] := nil;
  M.WaitPass := 0;
  for I := 0 to High(M.Info.Requests) do
  begin
    D := M.Deps[I];
    { a record that an abort or a newer file superseded is asked for again; an earlier run's entry goes on as it was, and
      M with it (EarlierEntry) }
    if (D <> nil) and D.Superseded and not D.EarlierEntry then
    begin
      D := nil;
      M.Deps[I] := nil;
    end;
    if (D <> nil) and not RequestsUnloaded(D) then Continue;
    LoadWaits := False;
    { by its record: its address is a later run's }
    if (D <> nil) and D.EarlierEntry then Loaded := LinkRequests(D)
    else
    begin
      { the declaration is where a host's resolution decision is made (ImportSiteNow) }
      SitePath := Site;
      SiteLine := 0;
      SiteColumn := 0;
      if I <= High(M.Info.RequestLines) then
      begin
        SiteLine := M.Info.RequestLines[I];
        SiteColumn := M.Info.RequestColumns[I];
      end;
      SourceOnly := not EvaluatedRequest(M, M.Info.Requests[I]);
      SourcePhaseRequest := SourceOnly;
      try
        { a candidate path an earlier resolution left (a caught import()'s) is not this request's }
        if Assigned(TakeLoadFailureResolved) then TakeLoadFailureResolved();
        Resolved := ResolveRequest(M.Info.Requests[I], M.Address.ReferrerPath);
      finally
        SitePath := '';
        SourcePhaseRequest := False;
      end;
      if SourceOnly and NativeModuleHasNoSource(Resolved) then
      begin
        M.RequestsState := 0;
        Exit(ThrowError('SyntaxError', 'Module source is not available for "' + RequestSpecifier(M.Info.Requests[I]) +
          '"'));
      end;
      Loaded := LoadModule(Resolved, D);
    end;
    if not Loaded then
    begin
      if LoadWaits then
      begin
        Waits := True;
        M.Deps[I] := D;
        Continue;
      end;
      if (I <= High(M.Info.RequestLines)) and (M.Info.RequestLines[I] > 0) then
        RecordLoadFailure(False, Path, M.Info.RequestLines[I], M.Info.RequestColumns[I], '', '', '');
      M.RequestsState := 0;
      Exit(False);
    end;
    M.Deps[I] := D;
  end;
  if Waits then
  begin
    M.RequestsState := 0;
    M.WaitPass := LoadPass;
    LoadWaits := True;
    Exit(False);
  end;
  M.RequestsState := 2;
  Result := True;
end;

function LinkRequests(M: TModRec): Boolean;
begin
  try
    Result := WalkRequests(M);
  except
    { the system had no memory: M's requests were not loaded, and the next request loads them }
    on EOutOfMemory do
    begin
      M.RequestsState := 0;
      raise;
    end;
  end;
end;

{ a module record keyed Key made from the bytecode file bytes B (read from From): read, verified, checked
  against the run's profile (ArtifactCheck, for the host's set-up loads as well: this build must be able to run the
  code whoever loads it), then its requests loaded }
function LoadArtifactRecord(const Address: TModuleAddress; const From: UnicodeString; const B: RawByteString;
  var M: TModRec; const Refusal: UnicodeString = ''): Boolean;
var A: TGocciaArtifact; Err: UnicodeString;
begin
  A := Default(TGocciaArtifact);
  M := TModRec.Create;
  M.Address := Address;
  M.Id := Mods.Count;
  M.HostOwned := HostLoading;
  M.HasModified := False;
  M.Bytecode := True;
  { the file's own bytes identify its code, as a source module's text does (a heap snapshot's restore compares them) }
  M.Hash := BytesHashOf(B);
  AddRecord(M);
  SetRoot(M, rError, VUndefined);
  Err := Refusal;
  { a refused answer is recorded as the file's error, as a file that fails verification is }
  M.DiagPath := DiagnosticPathOf(Address);
  if (Refusal = '') and LoadArtifact(PByte(B), Length(B), M.DiagPath, M.Id + 1, A, Err) then
  begin
    if A.Info = nil then
    begin
      Err := 'Imported bytecode requires a linked module artifact';
      A.Top := nil;
    end
    else if Assigned(ArtifactCheck) and not CallArtifactCheck(A, Err) then
    begin
      FreeAndNil(A.Info);
      A.Top := nil;
    end;
  end;
  if A.Top = nil then
  begin
    ThrowError('Error', 'Cannot load bytecode module ''' + StackSourceForDisplay(From) + ''': ' + Err);
    SetRoot(M, rError, Pending);
    M.Errored := True;
    M.LoadEnded := True;
    Exit(False);
  end;
  M.Tpl := A.Top;
  M.Info := A.Info;
  M.LoadEnded := True;
  Result := LinkRequests(M);
end;

{ a request for a bytecode file (an explicit .gbc import, or the companion a resolver preferred): the record of its
  logical address, loaded from the file unless that record exists }
function LoadArtifactModule(const Gbc: TModuleAddress; var M: TModRec): Boolean;
var B: RawByteString; Src, Err: UnicodeString; Address: TModuleAddress; Exceeded: Boolean;
begin
  B := '';
  { an oversized file is refused before buffering past the limit, in one open so a pipe works too }
  if not ReadModuleBytesBounded(Gbc.Path, Gbc.FilePath, GOCCIA_GBC_MAX_FILE_BYTES, B, Exceeded) then
  begin
    if Exceeded then
      Exit(ThrowError('Error', 'Cannot load bytecode module ''' + StackSourceForDisplay(Gbc.Path) + ''': ' +
        UnicodeString(Format('bytecode file exceeds the %d byte limit', [GOCCIA_GBC_MAX_FILE_BYTES]))));
    Exit(ModuleReadFailed(Gbc.Path));
  end;
  Err := '';
  if not ArtifactSourcePath(PByte(B), Length(B), Src, Err) then
    Exit(ThrowError('Error', 'Cannot load bytecode module ''' + StackSourceForDisplay(Gbc.Path) + ''': ' + Err));
  Address := Default(TModuleAddress);
  Address.Path := ArtifactModulePath(Gbc.Path, Src);
  Address.RealPath := ArtifactRealModulePath(Gbc, Address.Path);
  M := FindForLoad(Address);
  if Assigned(M) then
  begin
    M.Found := True;
    if M.Errored and (M.Status = msNew) then begin Pending := GetRoot(M, rError); Exit(False); end;
    { a record whose requests failed to load: loaded again, so the failure repeats (or a dependency now there
      loads) instead of the graph walk meeting the missing dependency }
    if RequestsUnloaded(M) then Exit(LinkRequests(M));
    Exit(True);
  end;
  Result := LoadArtifactRecord(Address, Gbc.Path, B, M);
end;

const
  { how many stored bytecode files the engine remembers; an older one's answer is a miss }
  STORED_ARTIFACT_LIMIT = 16384;

var
  { the SHA-256 of the bytecode files this process handed to a compiled module cache's store (SetModuleCache), for
    every thread's engines, the most recent STORED_ARTIFACT_LIMIT of them: a lookup's answer is used only when it is
    one of them, so its bytes are intact and its code keeps the compiler's liveness at each suspension (LoadArtifact's
    aloKeepSuspensionLiveness) }
  StoredArtifacts: TDictionary<RawByteString, Byte>;
  { the same digests, oldest first }
  StoredArtifactOrder: TQueue<RawByteString>;
  StoredArtifactsLock: TRTLCriticalSection;

function ArtifactDigest(const B: RawByteString): RawByteString;
var C: TSHA256Context;
begin
  SHA256Init(C);
  if B <> '' then SHA256Update(C, Pointer(B), Length(B));
  Result := RawByteString(SHA256FinalHex(C));
end;

procedure RememberStoredArtifact(const B: RawByteString);
var D: RawByteString;
begin
  D := ArtifactDigest(B);
  EnterCriticalSection(StoredArtifactsLock);
  try
    if StoredArtifacts.ContainsKey(D) then Exit;
    if StoredArtifactOrder.Count >= STORED_ARTIFACT_LIMIT then StoredArtifacts.Remove(StoredArtifactOrder.Dequeue);
    StoredArtifacts.Add(D, 0);
    try
      StoredArtifactOrder.Enqueue(D);
    except
      StoredArtifacts.Remove(D);
      raise;
    end;
  finally
    LeaveCriticalSection(StoredArtifactsLock);
  end;
end;

function IsStoredArtifact(const B: RawByteString): Boolean;
var D: RawByteString;
begin
  D := ArtifactDigest(B);
  EnterCriticalSection(StoredArtifactsLock);
  try
    Result := StoredArtifacts.ContainsKey(D);
  finally
    LeaveCriticalSection(StoredArtifactsLock);
  end;
end;

{ a module record's code from the host's compiled module cache (SetModuleCache): False, with nothing changed, when
  the lookup has no answer (or raises), or its answer is not a bytecode file this process stored, or does not fit
  the run's profile or M's path. A refused answer's templates are released before anything else runs. }
function LoadCachedModule(M: TModRec; const Src: UnicodeString; Completion: Boolean; H: TModuleCacheLookup): Boolean;
var Check: TArtifactCheck; B: RawByteString; A: TGocciaArtifact; Err, Recorded: UnicodeString;
  RecordedProfile, Current: TGocciaCompileProfile; Unr, RecordedUnr, Answered, Sources: Boolean; Mark: Integer;
  Saved: TLangProfile;
begin
  Result := False;
  B := '';
  { a lookup that compiles something of its own (CompileArtifact) leaves the run's profile as it found it }
  Saved := ActiveProfile;
  try
    try
      Answered := H(M.DiagPath, Src, Completion, B);
    finally
      SetActiveProfile(Saved);
    end;
    { an answer the engine cannot check (no memory for its digest, say) is a miss as well }
    if not Answered or (B = '') or not IsStoredArtifact(B) then Exit;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      Exit;
    end;
  end;
  Err := '';
  if not ArtifactHeader(PByte(B), Length(B), Recorded, RecordedProfile, RecordedUnr, Err) or
    (Recorded <> M.DiagPath) then Exit;
  Sources := JSModuleSourcesOn;
  Current := CurrentArtifactProfile(True, Sources, Unr);
  if not Current.Matches(RecordedProfile) or (Unr <> RecordedUnr) then Exit;
  { the host's check sees the header's path and profile, before anything is decoded: whatever it does, the templates
    released below are only this answer's }
  Check := ArtifactCheck;
  if Assigned(Check) then
  begin
    A := Default(TGocciaArtifact);
    A.SourcePath := Recorded;
    A.Profile := RecordedProfile;
    A.Unrestricted := RecordedUnr;
    try
      if not Check(A, Err) then Exit;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        Exit;
      end;
    end;
  end;
  Mark := TemplateMark;
  A := Default(TGocciaArtifact);
  if LoadArtifact(PByte(B), Length(B), M.DiagPath, M.Id + 1, A, Err, [aloKeepSuspensionLiveness]) and (A.Info <> nil) then
  begin
    M.Tpl := A.Top;
    M.Info := A.Info;
    Exit(True);
  end;
  A.Info.Free;
  FreeTemplatesFrom(Mark);
end;

{ compiles M from Src as for a bytecode file (every function now, no engine-specific global slots) and hands the host's
  cache the file's bytes; M runs the code it compiled. Nothing is stored when the compile reported warnings (a hit
  would not report them again), when the template cannot be written as a bytecode file, or when the store raises. }
function CompileAndStoreModule(M: TModRec; const Src: UnicodeString; Completion: Boolean; H: TModuleCacheStore;
  var Err, ErrName: UnicodeString): Boolean;
var WasEager, WasArtifact, Unr, Sources: Boolean; A: TGocciaArtifact; Bytes: TBytes; B: RawByteString;
begin
  WasEager := EagerCompileOn;
  WasArtifact := ArtifactCompileOn;
  SetEagerCompile(True);
  SetArtifactCompile(True);
  try
    Result := ParseAndCompileModule(Src, M.DiagPath, M.Id + 1, M.Tpl, M.Info, Err, ErrName, False);
  finally
    SetEagerCompile(WasEager);
    SetArtifactCompile(WasArtifact);
  end;
  if not Result or not Assigned(H) then Exit;
  if ActiveProfile.Restricted and (LastParseWarningCount > 0) then Exit;
  { what follows only feeds the cache: an ordinary failure in it (a template the format cannot hold, a file that
    would pass GOCCIA_GBC_MAX_FILE_BYTES, no memory for the bytes or their digest, a store that raises) leaves the
    module compiled and stores nothing }
  try
    A := Default(TGocciaArtifact);
    A.SourcePath := M.DiagPath;
    Sources := JSModuleSourcesOn;
    A.Profile := CurrentArtifactProfile(True, Sources, Unr);
    A.Unrestricted := Unr;
    A.Top := M.Tpl;
    A.Info := M.Info;
    Bytes := SaveArtifact(A);
    SetString(B, PAnsiChar(@Bytes[0]), Length(Bytes));
    RememberStoredArtifact(B);
    H(M.DiagPath, Src, Completion, B);
  except
    on E: Exception do
      if IsEngineFault(E) then raise;
  end;
end;

procedure ReleaseReplaced; forward;

{ one that held M (Holds) is done with it }
procedure LetGo(M: TModRec);
begin
  Dec(M.Holds);
  if (M.Holds = 0) and M.Superseded and not M.Released then ReleaseReplaced;
end;

{ when the regular file a module is read from was last modified, taken before it is read: a change while it loads makes
  the next request load it again. False for a module without one: a virtual module, or one whose source a run was given,
  except as bytes, which come from the file then too (LoadTypedModule) }
function ModuleFileModified(const Address: TModuleAddress; out Modified: TDateTime): Boolean;
var Prov: UnicodeString;
begin
  Modified := 0;
  Prov := ProvidedPath;
  Result := not Address.VirtualKey and ((Prov = '') or (Prov <> Address.Path) or (Address.ModuleType = 'bytes')) and
    FileModified(Address.FilePath, Modified);
end;

function LoadModule(const Address: TModuleAddress; var M: TModRec;
  const CompanionSource: UnicodeString): Boolean;

  { a data module, once it loaded, as the version of its file that HasModified and Modified tell }
  function DataLoaded(Loaded, HasModified: Boolean; Modified: TDateTime): Boolean;
  begin
    Result := Loaded;
    if not Loaded then Exit;
    M.HasModified := HasModified;
    M.Modified := Modified;
  end;

var Path, Src, Err, ErrName, Prov, Refusal, SrcDiagPath, SrcImportBase: UnicodeString; I: Integer; V: TValue;
  Compiled, FromFile, HasModified, Cacheable: Boolean; Modified: TDateTime; Bytes: RawByteString; Lookup: TModuleCacheLookup;
  Store: TModuleCacheStore; Coverage, CoverageWas, Completion, GivenSource: Boolean;
begin
  Path := Address.Path;
  SrcDiagPath := '';
  SrcImportBase := '';
  if (Length(Path) >= 2) and (Path[1] = #0) and (Path[2] = #1) then
  begin
    { a resolution the host refused with an error of its own }
    Pending := ResolveErrorV;
    ResolveErrorV := VUndefined;
    Exit(False);
  end;
  if (Path <> '') and (Path[1] = #0) then
  begin
    { a failed resolution (ResolvePath) }
    Exit(ThrowError('Error', Copy(Path, 2, MaxInt)));
  end;
  { bytecode: the provided entry, or a .gbc file, unless a run was given source under that name }
  GivenSource := IsProvidedSource(Address);
  M := FindForLoad(Address);
  if (M = nil) and not GivenSource and not Address.VirtualKey and (Address.ModuleType = '') and
     SameText(ExtractFileExt(string(Path)), '.gbc') then
    Exit(LoadArtifactModule(Address, M));
  if (M = nil) and (Address.ScriptOrigin = '') and (Address.ModuleType = '') and not Address.VirtualKey and
    (ProvidedArtifactPath <> '') and (Path = ProvidedArtifactPath) then
    Exit(LoadArtifactRecord(Address, Path, ProvidedArtifactBytes, M));
  { a settled record whose file changed since it was read loads again (ADR 0139: a newer version, or a retry of
    one that failed): what imported it keeps it, this request and later ones get the new one }
  if Assigned(M) and M.HasModified and (M.Status in [msNew, msEvaluated]) and FileModified(Address.FilePath, Modified) and
     (Modified > M.Modified) then
  begin
    Supersede(M);
    M := nil;
    ReleaseReplaced;
  end;
  if Assigned(M) then
  begin
    M.Found := True;
    if M.Errored and (M.Status = msNew) then begin Pending := GetRoot(M, rError); Exit(False); end;
    { a record whose requests failed to load: loaded again, so the failure repeats (or a dependency now there
      loads) instead of the graph walk meeting the missing dependency }
    if RequestsUnloaded(M) then Exit(LinkRequests(M));
    Exit(True);
  end;
  if Address.ModuleType <> '' then
  begin
    HasModified := ModuleFileModified(Address, Modified);
    Exit(DataLoaded(LoadTypedModule(Address, M), HasModified, Modified));
  end;
  if Path = HostSourceSpecifier then
  begin
    { a module record without exports or evaluation, only a source phase representation }
    M := TModRec.Create;
    M.Address := Address;
    M.Id := Mods.Count;
    M.HostOwned := HostLoading;
    AddRecord(M);
    SetRoot(M, rError, VUndefined);
    M.Info := TModuleInfo.Create;
    M.Info.SlotCount := 0;
    SetRoot(M, rTable, MkPtr(NewModCells(0)));
    M.LoadEnded := True;
    M.Status := msEvaluated;
    Exit(True);
  end;
  Cacheable := False;
  HasModified := False;
  if Address.ScriptOrigin <> '' then
  begin
    Src := CompanionSource;
    FromFile := False;
  end
  else
  begin
    Src := '';
    I := 0;
    HostSourceDiagPath := '';
    HostSourceImportBase := '';
    HasModified := ModuleFileModified(Address, Modified);
    if Assigned(HostModules) and not GivenSource then
      if Address.VirtualKey then I := CallHostModules(Path, '', False, V)
      else I := CallHostModules(Path, Address.FilePath, False, V);
    SrcDiagPath := HostSourceDiagPath;
    HostSourceDiagPath := '';
    SrcImportBase := HostSourceImportBase;
    HostSourceImportBase := '';
    case I of
      1: Exit(DataLoaded(MakeHostModule(Address, V, M), HasModified, Modified));
      2: Src := StrToUnicode(StrOf(V));
      { a bytecode file under the host's key: one record, checked against the run's profile like an imported .gbc }
      HOST_MODULE_BYTECODE:
        begin
          Bytes := TakeHostModuleArtifact(Refusal);
          Exit(LoadArtifactRecord(Address, Path, Bytes, M, Refusal));
        end;
      HOST_MODULE_LATER: Exit(SourceComesLater(Path));
      -1: Exit(False);
    end;
    if (I = 0) and Address.VirtualKey then Exit(ModuleReadFailed(Path));
    Prov := ProvidedPath;
    FromFile := (I <> 2) and not ((Prov <> '') and (Prov = Path));
    HasModified := HasModified and (I <> 2);
    if (I <> 2) and not ReadSource(Address, Src) then Exit(ModuleReadFailed(Path));
    { the entry and module files go through the host's compiled module cache; a host's source answer does not, nor
      does code compiled with coverage counters, which no profile records }
    Lookup := CacheLookup;
    Store := CacheStore;
    Coverage := CompileCoverageOn;
    Cacheable := (I <> 2) and not Coverage and ReachesHostSettings(LoadRules) and (Assigned(Lookup) or Assigned(Store));
  end;
  M := TModRec.Create;
  M.Address := Address;
  M.Id := Mods.Count;
  M.HostOwned := HostLoading or (FromFile and SameFileAsHostModule(Address));
  M.HasModified := HasModified;
  if HasModified then M.Modified := Modified;
  M.Hash := SourceHashOf(Src, M.TextHash);
  M.DiagPath := DiagnosticPathOf(Address);
  if SrcDiagPath <> '' then M.DiagPath := SrcDiagPath;
  if SrcImportBase <> '' then M.Address.ImportBase := SrcImportBase;
  AddRecord(M);
  SetRoot(M, rError, VUndefined);
  ModuleReturnLast := IsCompletionEntry(M);
  { a host's source compiled under another module's name (a vi.mock module, under its test file's) is code the host
    wrote: it carries no coverage counter, so a coverage report counts none of it as that file's }
  CoverageWas := CompileCoverage;
  if SrcDiagPath <> '' then CompileCoverage := False;
  try
    Completion := ModuleReturnLast;
    if Cacheable and Assigned(Lookup) and LoadCachedModule(M, Src, Completion, Lookup) then
    begin
      Compiled := True;
      ClearParsedEntryModule;
    end
    else
    begin
      { a lookup may have compiled something of its own (CompileArtifact resets the flag) }
      ModuleReturnLast := Completion;
      if Cacheable and Assigned(Store) then
        Compiled := CompileAndStoreModule(M, Src, Completion, Store, Err, ErrName)
      else
        Compiled := ParseAndCompileModule(Src, M.DiagPath, M.Id + 1, M.Tpl, M.Info, Err, ErrName,
          Address.ScriptOrigin <> '');
    end;
  finally
    ModuleReturnLast := False;
    CompileCoverage := CoverageWas;
  end;
  if not Compiled then
  begin
    ThrowCompileError(ErrName, Err);
    if ParseErrorLine > 0 then
      RecordLoadFailure(True, DiagnosticSource(M), ParseErrorLine, ParseErrorColumn, ErrName, ParseErrorSuggestion,
        ParseErrorFeature);
    SetRoot(M, rError, Pending);
    M.Errored := True;
    M.LoadEnded := True;
    Exit(False);
  end;
  M.LoadEnded := True;
  Result := LinkRequests(M);
end;

function DepOf(M: TModRec; const Req: UnicodeString): TModRec;
var I, Probes: Integer;
begin
  I := M.Info.FindRequest(Req, Probes);
  CountModuleRequestLookup(Probes);
  if (I < 0) or (I > High(M.Deps)) then Exit(nil);
  Result := M.Deps[I];
end;

{ ---- 16.2.1.7.2.2 ResolveExport / .1 GetExportedNames ---- }

type
  { ResolveExport's resolveSet: the (module, name) pairs asked so far in one resolution, Count of them in Items.
    From NAME_INDEX_MIN_COUNT pairs on, Index holds them too, by ResolveSetKey }
  TResolveSet = record
    Items: array of record M: TModRec; N: UnicodeString; end;
    Count: Integer;
    Index: TOrderedStringMap<Boolean>;
  end;

function ResolveSetKey(M: TModRec; const Name: UnicodeString): UnicodeString;
begin
  { the record's Id is its index in Mods, and the colon ends its digits }
  Result := UnicodeString(IntToStr(M.Id)) + ':' + Name;
end;

{ whether RS_ holds (M, Name); it does afterwards }
function ResolveAsked(var RS_: TResolveSet; M: TModRec; const Name: UnicodeString): Boolean;
var I: Integer; Key: UnicodeString;
begin
  Result := False;
  if RS_.Count < NAME_INDEX_MIN_COUNT then
  begin
    for I := 0 to RS_.Count - 1 do
      if (RS_.Items[I].M = M) and (RS_.Items[I].N = Name) then
      begin
        CountModuleRecordLookup(I + 1);
        Exit(True);
      end;
    CountModuleRecordLookup(RS_.Count);
  end
  else
  begin
    if RS_.Index = nil then
    begin
      RS_.Index := TOrderedStringMap<Boolean>.Create;
      for I := 0 to RS_.Count - 1 do RS_.Index.AddOrSetValue(ResolveSetKey(RS_.Items[I].M, RS_.Items[I].N), True);
    end;
    CountModuleRecordLookup(1);
    Key := ResolveSetKey(M, Name);
    if RS_.Index.ContainsKey(Key) then Exit(True);
    RS_.Index.Add(Key, True);
  end;
  if RS_.Count >= Length(RS_.Items) then SetLength(RS_.Items, RS_.Count * 2 + 8);
  RS_.Items[RS_.Count].M := M;
  RS_.Items[RS_.Count].N := Name;
  Inc(RS_.Count);
end;

function ResolveExport(M: TModRec; const Name: UnicodeString; var RS_: TResolveSet): TResolution;
var I, Probes: Integer; R: TResolution; Star: TResolution; D: TModRec;
begin
  Result.Kind := rkNull; Result.Module := nil; Result.Slot := -1;
  if ResolveAsked(RS_, M, Name) then Exit;   { a circular import request }
  I := M.Info.FindLocalExport(Name, Probes);
  CountModuleNameLookup(Probes);
  if I >= 0 then
  begin
    Result.Kind := rkBinding; Result.Module := M; Result.Slot := M.Info.LocalExports[I].Slot;
    Exit;
  end;
  I := M.Info.FindIndirectExport(Name, Probes);
  CountModuleNameLookup(Probes);
  if I >= 0 then
  begin
    D := DepOf(M, M.Info.IndirectExports[I].Request);
    if M.Info.IndirectExports[I].ImportName = ModNamespace then
    begin
      Result.Kind := rkNamespace; Result.Module := D;
      Exit;
    end;
    if M.Info.IndirectExports[I].ImportName = ModDeferNamespace then
    begin
      Result.Kind := rkDeferNS; Result.Module := D;
      Exit;
    end;
    { a re-exported source-phase import: the imported module's source object (Source Phase Imports) }
    if M.Info.IndirectExports[I].ImportName = ModSource then
    begin
      Result.Kind := rkSource; Result.Module := D;
      Exit;
    end;
    Exit(ResolveExport(D, M.Info.IndirectExports[I].ImportName, RS_));
  end;
  if Name = 'default' then Exit;
  Star.Kind := rkNull;
  for I := 0 to High(M.Info.StarExports) do
  begin
    R := ResolveExport(DepOf(M, M.Info.StarExports[I]), Name, RS_);
    if R.Kind = rkAmbiguous then Exit(R);
    if R.Kind = rkNull then Continue;
    if Star.Kind = rkNull then Star := R
    else if (R.Module <> Star.Module) or (R.Kind <> Star.Kind) or (R.Slot <> Star.Slot) then
    begin
      Result.Kind := rkAmbiguous;
      Exit;
    end;
  end;
  Result := Star;
end;

{ ResolveExport(M, Name) with a fresh resolveSet, and how many (module, name) pairs it asked: its cost }
function ResolveCounting(M: TModRec; const Name: UnicodeString; out Asked: Integer): TResolution;
var RS_: TResolveSet;
begin
  RS_ := Default(TResolveSet);
  try
    Result := ResolveExport(M, Name, RS_);
    Asked := RS_.Count;
  finally
    RS_.Index.Free;
  end;
end;

function Resolve(M: TModRec; const Name: UnicodeString): TResolution;
var Asked: Integer;
begin
  Result := ResolveCounting(M, Name, Asked);
end;

{ the names as their UTF-16 code units, as the module records hold them: a data module's key may be a lone surrogate,
  which a byte string cannot hold (it would come back as U+FFFD). Names arrives empty (from GetNamespace) and finds a
  name through its own table from HASH_INDEX_MIN_COUNT names on (FindString), as ADR 0279 and ADR 0299 say.
  16.2.1.7.2.1 GetExportedNames returns each export * module's list to the module that names it, which adds the names
  it does not hold, so a chain of n export * passed each name up every level of it (ADR 0338). Adding each name
  where the walk first meets it gives the same list: the names in the order the depth-first walk meets them, each
  once, "default" taken from M alone. M's own names are added as they are: a module exports a name once. }
procedure ExportedNames(M: TModRec; Seen: TRecordSet; Names: TUnicodeStringList);
var HasEmpty: Boolean;

  procedure AddName(const Name: UnicodeString);
  var Probes: Integer; Found: Boolean;
  begin
    if Name = 'default' then Exit;
    { Names' table never holds the empty name, which FindString walks the list for: HasEmpty answers for it instead
      from the count at which FindString's table starts, with one probe, as for any other name }
    if (Name = '') and (Names.Count >= TUnicodeStringList.HASH_INDEX_MIN_COUNT) then
    begin
      Found := HasEmpty;
      Probes := 1;
    end
    else
      Found := Names.FindString(Name, Probes);
    if not Found then
    begin
      Names.Add(Name);
      if Name = '' then HasEmpty := True;
    end;
    CountModuleNameLookup(Probes);
  end;

  procedure Walk(X: TModRec);
  var I: Integer;
  begin
    if not Seen.Add(X) then Exit;
    for I := 0 to High(X.Info.LocalExports) do AddName(X.Info.LocalExports[I].ExportName);
    for I := 0 to High(X.Info.IndirectExports) do AddName(X.Info.IndirectExports[I].ExportName);
    for I := 0 to High(X.Info.StarExports) do Walk(DepOf(X, X.Info.StarExports[I]));
  end;

var I: Integer;
begin
  if not Seen.Add(M) then Exit;
  HasEmpty := False;
  for I := 0 to High(M.Info.LocalExports) do
  begin
    Names.Add(M.Info.LocalExports[I].ExportName);
    if M.Info.LocalExports[I].ExportName = '' then HasEmpty := True;
  end;
  for I := 0 to High(M.Info.IndirectExports) do
  begin
    Names.Add(M.Info.IndirectExports[I].ExportName);
    if M.Info.IndirectExports[I].ExportName = '' then HasEmpty := True;
  end;
  for I := 0 to High(M.Info.StarExports) do Walk(DepOf(M, M.Info.StarExports[I]));
end;

function ClosedCell(V: TValue): TValue;
var U: PUpval;
begin
  PushRoot(V);
  U := NewUpval;
  U^.StackIndex := -1;
  U^.Value := RootAt(TempTop - 1);
  PopRoots(1);
  Result := MkPtr(U);
end;

function CellOf(const R: TResolution): TValue; forward;

{ 10.4.6.12 ModuleNamespaceCreate step 6: E's [key, cell] pairs in the code unit order of their keys, which is the
  order NSLookup's search needs (StrCompare) and not the order of the names' UTF-8 bytes: a name that starts above
  U+FFFF has a surrogate first and sorts before one that starts in U+E000 to U+FFFF. A heap sort in place: it
  allocates nothing, so no collection runs while it holds E, and it only moves values E already holds, so it needs
  no write barrier. }
procedure SortNamespacePairs(E: PValueArray);
var Count, First, Last: Integer;

  function KeyBefore(A, B: Integer): Boolean;
  begin
    Result := StrCompare(PStr(PtrOf(E^.Data[A * 2])), PStr(PtrOf(E^.Data[B * 2]))) < 0;
  end;

  procedure SwapPairs(A, B: Integer);
  var V: TValue;
  begin
    V := E^.Data[A * 2]; E^.Data[A * 2] := E^.Data[B * 2]; E^.Data[B * 2] := V;
    V := E^.Data[A * 2 + 1]; E^.Data[A * 2 + 1] := E^.Data[B * 2 + 1]; E^.Data[B * 2 + 1] := V;
  end;

  { the pair at Root sinks until neither child comes after it, within the pairs up to Last }
  procedure SiftDown(Root, Last: Integer);
  var Child: Integer;
  begin
    while Root * 2 + 1 <= Last do
    begin
      Child := Root * 2 + 1;
      if (Child < Last) and KeyBefore(Child, Child + 1) then Inc(Child);
      if not KeyBefore(Root, Child) then Exit;
      SwapPairs(Root, Child);
      Root := Child;
    end;
  end;

begin
  Count := E^.Len div 2;
  for First := Count div 2 - 1 downto 0 do SiftDown(First, Count - 1);
  for Last := Count - 1 downto 1 do
  begin
    SwapPairs(0, Last);
    SiftDown(0, Last - 1);
  end;
end;

{ a deferred namespace's exports: its module's namespace's [key, cell] pairs without "then", in the same order }
procedure SetDeferredExports(NS, DNS: TValue);
var Base, I: Integer; O: PObj; E: PValueArray;
begin
  Base := TempTop;
  PushRoot(NS);
  PushRoot(DNS);
  PushRoot(MkPtr(NewArray(0, 8)));
  E := ObjOf(ObjOf(RootAt(Base))^.Aux1)^.Elements;
  I := 0;
  while I < Integer(E^.Len) div 2 do
  begin
    if StrToUnicode(PStr(PtrOf(E^.Data[I * 2]))) <> 'then' then
    begin
      ArrayPush(ObjOf(RootAt(Base + 2)), E^.Data[I * 2]);
      E := ObjOf(ObjOf(RootAt(Base))^.Aux1)^.Elements;
      ArrayPush(ObjOf(RootAt(Base + 2)), E^.Data[I * 2 + 1]);
      E := ObjOf(ObjOf(RootAt(Base))^.Aux1)^.Elements;
    end;
    Inc(I);
  end;
  O := ObjOf(RootAt(Base + 1));
  O^.Aux1 := RootAt(Base + 2);
  WriteBarrier(@O^.Hdr, O^.Aux1);
  PopRoots(3);
end;

type
  { what ResolveExport answers for each name a module exports, when it is not null (an ambiguous name included) }
  TResolutionTable = TOrderedStringMap<TResolution>;

function SameResolution(const A, B: TResolution): Boolean;
begin
  Result := (A.Module = B.Module) and (A.Kind = B.Kind) and (A.Slot = B.Slot);
end;

{ whether the module's own exports name Name: a local export or an indirect one, which ResolveExport answers before
  it asks any export * }
function OwnsExport(M: TModRec; const Name: UnicodeString): Boolean;
var Probes: Integer;
begin
  Result := M.Info.FindLocalExport(Name, Probes) >= 0;
  CountModuleNameLookup(Probes);
  if Result then Exit;
  Result := M.Info.FindIndirectExport(Name, Probes) >= 0;
  CountModuleNameLookup(Probes);
end;

type
  { the work a resolution table has cost so far (Done), as ResolutionTableOf counts it, and the most it may cost
    (Budget): the making stops once Done passes Budget }
  TTableWork = record
    Done, Budget: Int64;
  end;

function OverBudget(const W: TTableWork): Boolean; inline;
begin
  Result := W.Done > W.Budget;
end;

{ the modules M's export * declarations reach, M's own among them, each after those its export * declarations name
  (Order), and how many export * declarations of these modules name each (Named). False when they form a cycle, or one
  names no loaded module, or when the walk passes W's budget (each module costs one and its export * declarations) }
function WalkStarExports(M: TModRec; State: THashMap<TModRec, Integer>; Named: THashMap<TModRec, Integer>;
  Order: TRecordList; var W: TTableWork): Boolean;
var I, S: Integer; D: TModRec;
begin
  Inc(W.Done, 1 + Length(M.Info.StarExports));
  if OverBudget(W) then Exit(False);
  State.Add(M, 1);   { 1 while its declarations are walked, 2 after }
  for I := 0 to High(M.Info.StarExports) do
  begin
    D := DepOf(M, M.Info.StarExports[I]);
    if D = nil then Exit(False);
    if Named.TryGetValue(D, S) then Named.AddOrSetValue(D, S + 1) else Named.Add(D, 1);
    if State.TryGetValue(D, S) then
    begin
      if S = 1 then Exit(False);
      Continue;
    end;
    if not WalkStarExports(D, State, Named, Order, W) then Exit(False);
  end;
  State.AddOrSetValue(M, 2);
  Order.Add(M);
  Result := True;
end;

{ Into, from what an export * declaration of the module Owner brings: each name of From but "default" and the names
  Owner's own exports have, and where two of them resolve a name differently, the name is ambiguous (16.2.1.7.2.2
  ResolveExport steps 9 to 12). Each name of From costs W one; the merge stops once W passes its budget }
procedure MergeStarNames(Owner: TModRec; From, Into: TResolutionTable; var W: TTableWork);
var Pair: TResolutionTable.TKeyValuePair; Held, Amb: TResolution;
begin
  Amb.Kind := rkAmbiguous; Amb.Module := nil; Amb.Slot := -1;
  for Pair in From do
  begin
    Inc(W.Done);
    if OverBudget(W) then Exit;
    if (Pair.Key = 'default') or OwnsExport(Owner, Pair.Key) then Continue;
    if not Into.TryGetValue(Pair.Key, Held) then Into.Add(Pair.Key, Pair.Value)
    else if (Held.Kind <> rkAmbiguous) and ((Pair.Value.Kind = rkAmbiguous) or not SameResolution(Held, Pair.Value)) then
      Into.AddOrSetValue(Pair.Key, Amb);
  end;
end;

{ M's resolution table: what ResolveExport(M, name) answers, with a fresh resolveSet, for each name M exports, as
  GetNamespace asks it, each module's table made once. A module's own exports are resolved by name, and the names an
  export * brings are the table of the module it names: a name's answer does not depend on where the resolution that
  asks it started (one resolveSet visits each (module, name) pair reachable from the start once, so the start's answer
  is decided by the bindings reachable from it, which an export * passes up as they are). The last module whose
  export * names a module takes that module's table, the others copy what it brings. nil when the export *
  declarations M reaches form a cycle: the caller then resolves each name on its own.
  Budget bounds the work: each module reached costs one and its export * declarations, each name a module's table
  takes or merges from another one, and each own export the (module, name) pairs its resolution asks. nil, with Over
  True, once the work passes Budget (an own export's resolution is finished first) }
function ResolutionTableOf(M: TModRec; Budget: Int64; out Over: Boolean): TResolutionTable;
var State, Named: THashMap<TModRec, Integer>; Order: TRecordList; Tables: THashMap<TModRec, TResolutionTable>;
  X, D: TModRec; T, DT: TResolutionTable; I, J, Left: Integer; W: TTableWork;

  { X's own export Name resolved into T, once }
  procedure AddOwn(const Name: UnicodeString);
  var R: TResolution; Asked: Integer;
  begin
    Inc(W.Done);
    if T.ContainsKey(Name) then Exit;
    R := ResolveCounting(X, Name, Asked);
    Inc(W.Done, Asked);
    if R.Kind <> rkNull then T.Add(Name, R);
  end;

begin
  Result := nil;
  Over := False;
  W.Done := 0;
  W.Budget := Budget;
  State := THashMap<TModRec, Integer>.Create;
  Named := THashMap<TModRec, Integer>.Create;
  Order := TRecordList.Create;
  Tables := THashMap<TModRec, TResolutionTable>.Create;
  try
    if not WalkStarExports(M, State, Named, Order, W) then
    begin
      Over := OverBudget(W);
      Exit;
    end;
    for X in Order do
    begin
      T := nil;
      try
        for I := 0 to High(X.Info.StarExports) do
        begin
          D := DepOf(X, X.Info.StarExports[I]);
          Tables.TryGetValue(D, DT);
          Named.TryGetValue(D, Left);
          Dec(Left);
          Named.AddOrSetValue(D, Left);
          if (T = nil) and (Left = 0) then
          begin
            { taken: without "default" and the names X's own exports have }
            T := DT;
            Tables.AddOrSetValue(D, nil);
            Inc(W.Done, 1 + Length(X.Info.LocalExports) + Length(X.Info.IndirectExports));
            T.Remove('default');
            for J := 0 to High(X.Info.LocalExports) do T.Remove(X.Info.LocalExports[J].ExportName);
            for J := 0 to High(X.Info.IndirectExports) do T.Remove(X.Info.IndirectExports[J].ExportName);
          end
          else
          begin
            if T = nil then T := TResolutionTable.Create;
            MergeStarNames(X, DT, T, W);
            if Left = 0 then
            begin
              DT.Free;
              Tables.AddOrSetValue(D, nil);
            end;
          end;
        end;
        if T = nil then T := TResolutionTable.Create;
        for I := 0 to High(X.Info.LocalExports) do
        begin
          if OverBudget(W) then Break;
          AddOwn(X.Info.LocalExports[I].ExportName);
        end;
        for I := 0 to High(X.Info.IndirectExports) do
        begin
          if OverBudget(W) then Break;
          AddOwn(X.Info.IndirectExports[I].ExportName);
        end;
        if OverBudget(W) then
        begin
          Over := True;
          Exit;   { T is freed below, and the tables made so far after }
        end;
        Tables.AddOrSetValue(X, T);
        T := nil;
      finally
        T.Free;
      end;
    end;
    Tables.TryGetValue(M, Result);
    Tables.AddOrSetValue(M, nil);
  finally
    for X in Order do
      if Tables.TryGetValue(X, T) then T.Free;
    Tables.Free;
    Order.Free;
    Named.Free;
    State.Free;
  end;
end;

// ES2026 §16.2.1.13 GetModuleNamespace / §10.4.6.12 ModuleNamespaceCreate
function GetNamespace(M: TModRec): TValue;
var Names: TUnicodeStringList; Seen: TRecordSet; I: Integer; R: TResolution; O: PObj; Arr: PObj; Base: Integer;
  Table: TResolutionTable; Over: Boolean;
begin
  Result := GetRoot(M, rNS);
  if IsObject(Result) then Exit;
  Names := TUnicodeStringList.Create;
  Seen := TRecordSet.Create;
  Table := nil;
  Base := TempTop;
  try
    ExportedNames(M, Seen, Names);
    Table := ResolutionTableOf(M, High(Int64), Over);
    O := NewObject(RootShapeFor(VNull), 0, okModuleNS);
    PushRoot(MkPtr(O));
    { the tag string made before the object is read from its root (whatever order the arguments take) }
    PushRoot(StrFromUnicode('Module'));
    DefineOwn(RootAt(Base), SymKey(SymToStringTagW), RootAt(Base + 1), 0);
    PopRoots(1);
    PushRoot(MkPtr(NewArray(0, 8)));
    { the namespace may be old by now (the allocations since it was made can promote it): the store's barrier }
    ObjOf(RootAt(Base))^.Aux1 := RootAt(Base + 1);
    WriteBarrier(@ObjOf(RootAt(Base))^.Hdr, RootAt(Base + 1));
    ObjOf(RootAt(Base))^.OFlags := ObjOf(RootAt(Base))^.OFlags or 8;   { not extensible }
    ObjOf(RootAt(Base))^.Shape := ShapeFork(ObjOf(RootAt(Base))^.Shape);   { its own shape: no inline cache shares it }
    SetRoot(M, rNS, RootAt(Base));
    { the unambiguous names with their cells; SortNamespacePairs below puts them in code unit order }
    for I := 0 to Names.Count - 1 do
    begin
      if Table = nil then R := Resolve(M, Names[I])
      else if not Table.TryGetValue(Names[I], R) then Continue;
      if not (R.Kind in [rkBinding, rkNamespace, rkDeferNS, rkSource]) then Continue;
      ArrayPush(ObjOf(RootAt(Base + 1)), MkPtr(AtomOf(Names[I])));
      ArrayPush(ObjOf(RootAt(Base + 1)), CellOf(R));
    end;
    SortNamespacePairs(ObjOf(RootAt(Base + 1))^.Elements);
    { a deferred namespace of M made while the cells above were resolved (M, or a module in its cycle, exports
      M's deferred namespace) copied the pairs there were then, before the sort: it takes the finished list }
    if IsObject(GetRoot(M, rDNS)) then SetDeferredExports(RootAt(Base), GetRoot(M, rDNS));
    Result := RootAt(Base);
  finally
    PopRoots(TempTop - Base);
    Names.Free;
    Seen.Free;
    Table.Free;
  end;
end;

{ GetModuleNamespace(module, defer): the deferred namespace, a namespace object (OFlags 16, its module's Id in
  Aux2) whose exports leave out "then", with @@toStringTag "Deferred Module". A module has one (ModuleNamespaceCreate
  stores it in [[DeferredNamespace]] once): it is stored before its module's namespace is made, because making that
  namespace resolves each export's cell, and an export of M's own deferred namespace (M's, or a module's in its cycle)
  comes back here for the stored object. Its exports are copied from that namespace, and again by GetNamespace once a
  namespace whose making was under way has them all }
function GetDeferredNamespace(M: TModRec): TValue;
var Base: Integer; O: PObj;
begin
  Result := GetRoot(M, rDNS);
  if IsObject(Result) then Exit;
  Base := TempTop;
  O := NewObject(RootShapeFor(VNull), 0, okModuleNS);
  PushRoot(MkPtr(O));
  PushRoot(StrFromUnicode('Deferred Module'));
  DefineOwn(RootAt(Base), SymKey(SymToStringTagW), RootAt(Base + 1), 0);
  PopRoots(1);
  { no exports until the namespace's are copied below }
  PushRoot(MkPtr(NewArray(0, 0)));
  O := ObjOf(RootAt(Base));
  O^.Aux1 := RootAt(Base + 1);
  WriteBarrier(@O^.Hdr, O^.Aux1);
  PopRoots(1);
  O^.Aux2 := MkInt(M.Id);
  O^.OFlags := O^.OFlags or 8 or 16;
  O^.Shape := ShapeFork(O^.Shape);
  SetRoot(M, rDNS, RootAt(Base));
  PushRoot(GetNamespace(M));
  SetDeferredExports(RootAt(Base + 1), RootAt(Base));
  Result := RootAt(Base);
  PopRoots(2);
end;

function CellOf(const R: TResolution): TValue;
begin
  if R.Kind = rkSource then Exit(ClosedCell(ModuleSourceOf(R.Module)));
  if R.Kind = rkNamespace then Exit(ClosedCell(GetNamespace(R.Module)));
  if R.Kind = rkDeferNS then Exit(ClosedCell(GetDeferredNamespace(R.Module)));
  Result := ModCellsOf(ObjOf(GetRoot(R.Module, rTable)))^.Data[R.Slot];
end;

{ ---- 16.2.1.5.2 Link ---- }

{ the graph's records not linked yet, in L. False when the requests of one of them are not all loaded: Unloaded that
  record, or nil when it is loading them now (RequestsState 1: a load a host callback started while an import of that
  record was being supplied) }
function CollectGraph(M: TModRec; L: TList<TModRec>; out Unloaded: TModRec): Boolean;
var D: TModRec;
begin
  Unloaded := nil;
  Result := True;
  { a record L holds is msLinking from the moment it is added until the walk ends }
  if M.Status <> msNew then Exit;
  if RequestsUnloaded(M) then
  begin
    Unloaded := M;
    Exit(False);
  end;
  L.Add(M);
  M.Status := msLinking;
  if M.RequestsState = 1 then Exit(False);
  for D in M.Deps do
    if (D = nil) or not CollectGraph(D, L, Unloaded) then Exit(False);
end;

{ L's records are not linked: a later import links them anew, with new tables. A namespace holds the cells of the
  tables there were when it was made (GetNamespace), so the ones this link made go too; no code ran that could have
  kept one }
function LinkFail(L: TList<TModRec>): Boolean;
var I: Integer; M: TModRec;
begin
  { (by index: an enumerator is an object, and the system may have no memory left) }
  for I := 0 to L.Count - 1 do
  begin
    M := L[I];
    M.Status := msNew;
    if RootInReach(M, rNS) then SetRoot(M, rNS, VUndefined);
    if RootInReach(M, rDNS) then SetRoot(M, rDNS, VUndefined);
  end;
  Result := False;
end;

procedure ThrowLinkSyntaxError(const AModule: TModRec; const AEntry: TModEntry; const AMessage: UnicodeString);
var Path, Location: UnicodeString;
begin
  ThrowError('SyntaxError', AMessage);
  if AEntry.SourceLine = 0 then Exit;
  Path := DiagnosticSource(AModule);
  Location := Path + ':' + IntToStr(AEntry.SourceLine) + ':' + IntToStr(AEntry.SourceColumn);
  SetEngineErrorStack(Pending, 'SyntaxError: ' + AMessage + #10'    at <module link> (' + Location + ')',
    ProfileStackTraces, Path, AEntry.SourceLine, AEntry.SourceColumn);
end;

function NoSourceFail(L: TList<TModRec>; const AModule: TModRec; const AEntry: TModEntry): Boolean;
begin
  ThrowLinkSyntaxError(AModule, AEntry, NoSourcePhaseRepresentation);
  Result := LinkFail(L);
end;

{ Root's graph loaded to its last module, its records that are not linked yet in L with their status msLinking, which
  LinkFail resets. False with an error pending, or with LoadWaits when a source comes later; L is empty then. }
function LoadWholeGraph(Root: TModRec; L: TList<TModRec>): Boolean;
var M: TModRec;
begin
  { what loads now can be a newer version of Root's file. The caller goes on with Root, so nothing is let go of after
    (LetGo) }
  Inc(Root.Holds);
  try
    while not CollectGraph(Root, L, M) do
    begin
      LinkFail(L);
      L.Clear;
      if M = nil then
        Exit(ThrowTypeError('A module of the graph of ' + StackSourceForDisplay(DiagnosticSource(Root)) +
          ' is still loading its imports'));
      { Root's own requests are loaded, and one of them reaches a module of a cycle through Root whose load failed or
        waited when it was the one asked for: it loads now, or this load fails or waits as that one did }
      if not LinkRequests(M) then Exit(False);
    end;
  finally
    Dec(Root.Holds);
  end;
  Result := True;
end;

type
  { what one link knows of a module it resolves names in: what resolving them on their own has cost so far (Spent),
    the budget the last try at its resolution table passed (Tried), and the table once made (Made; Table stays nil
    when the export * declarations form a cycle) }
  TLinkTarget = class
    Spent, Tried: Int64;
    Made: Boolean;
    Table: TResolutionTable;
    destructor Destroy; override;
  end;

destructor TLinkTarget.Destroy;
begin
  Table.Free;
  inherited Destroy;
end;

{ ResolveExport(D, Name) with a fresh resolveSet, as Resolve answers it. A module with export * declarations is
  resolved name by name, as ResolveExport does, and its resolution table (ResolutionTableOf) is tried with what those
  resolutions have cost as its budget, again each time that cost has doubled since the last try passed its budget.
  Once made, the table answers the rest of the link. So the tries cost at most twice the resolutions, and a table
  costs no more than they did: n names imported through n export * cost the n names and the n modules, not their
  product, and one name from each of k modules that export * one library of n names, or from a module whose k
  export * each name that library, costs a few steps each, as on main, not tables of n names (ADR 0338) }
function ResolveForLink(D: TModRec; const Name: UnicodeString; Targets: THashMap<TModRec, TLinkTarget>): TResolution;
var T: TLinkTarget; Asked: Integer; Over: Boolean;
begin
  if Length(D.Info.StarExports) = 0 then Exit(Resolve(D, Name));
  if not Targets.TryGetValue(D, T) then
  begin
    T := TLinkTarget.Create;
    Targets.Add(D, T);
  end;
  if not T.Made and (T.Spent > 0) and (T.Spent >= 2 * T.Tried) then
  begin
    T.Table := ResolutionTableOf(D, T.Spent, Over);
    if Over then T.Tried := T.Spent else T.Made := True;
  end;
  if T.Table = nil then
  begin
    { not made yet, or the export * declarations form a cycle }
    Result := ResolveCounting(D, Name, Asked);
    if not T.Made then Inc(T.Spent, Asked);
    Exit;
  end;
  CountModuleNameLookup(1);
  if not T.Table.TryGetValue(Name, Result) then
  begin
    Result.Kind := rkNull; Result.Module := nil; Result.Slot := -1;
  end;
end;

function Link(Root: TModRec): Boolean;
var L: TList<TModRec>; M: TModRec; I, J: Integer; Clo, Gen, Tbl: TValue; R: TResolution; D: TModRec; U: PUpval;
  Targets: THashMap<TModRec, TLinkTarget>; Pair: TBaseMap<TModRec, TLinkTarget>.TKeyValuePair; Linked: Boolean;
begin
  Linked := False;
  Targets := nil;
  L := TList<TModRec>.Create;
  try
    Targets := THashMap<TModRec, TLinkTarget>.Create;
    if not LoadWholeGraph(Root, L) then Exit(False);
    { every module's InitializeEnvironment start: its table, then its function run to its first suspension }
    for M in L do
    begin
      Tbl := MkPtr(NewModCells(M.Info.SlotCount));
      SetRoot(M, rTable, Tbl);
      if not MakeScriptClosure(M.Tpl, Clo) then Exit(LinkFail(L));
      PushRoot(Clo);
      Tbl := GetRoot(M, rTable);
      if not CallValue(RootAt(TempTop - 1), VUndefined, @Tbl, 1, Gen) then begin PopRoots(1); Exit(LinkFail(L)); end;
      PopRoots(1);
      SetRoot(M, rGen, Gen);
      { the function made the cell of each local export (opMakeModCell): a namespace and an importer read them as
        cells unchecked. A file whose record names a cell its code does not make is refused here (#3605) }
      if M.Tpl^.Loaded then
        for I := 0 to High(M.Info.LocalExports) do
        begin
          Tbl := ModCellsOf(ObjOf(GetRoot(M, rTable)))^.Data[M.Info.LocalExports[I].Slot];
          if not IsPtr(Tbl) or (PCell(PtrOf(Tbl))^.Kind <> ckUpval) then
          begin
            ThrowError('TypeError', 'Invalid bytecode in ' + StackSourceForDisplay(DiagnosticSource(M)) +
              ': the module''s code makes no cell for its export "' + M.Info.LocalExports[I].ExportName + '"');
            Exit(LinkFail(L));
          end;
        end;
    end;
    { the namespace imports first: a re-export of one (export of the ns binding) is a local export whose cell is the import's
      table slot, which a named import or a namespace elsewhere in the graph may take. Their cells are made
      before any namespace is (a namespace holds the cells of its exports), then given the namespaces }
    for M in L do
      for I := 0 to High(M.Info.Imports) do
        if (M.Info.Imports[I].ImportName = ModNamespace) or (M.Info.Imports[I].ImportName = ModDeferNamespace) then
        begin
          Tbl := ClosedCell(VHole);
          ValueArrayStore(ModCellsOf(ObjOf(GetRoot(M, rTable))), M.Info.Imports[I].Slot, Tbl);
        end;
    for M in L do
      for I := 0 to High(M.Info.Imports) do
        if (M.Info.Imports[I].ImportName = ModNamespace) or (M.Info.Imports[I].ImportName = ModDeferNamespace) then
        begin
          if M.Info.Imports[I].ImportName = ModNamespace then Clo := GetNamespace(DepOf(M, M.Info.Imports[I].Request))
          else Clo := GetDeferredNamespace(DepOf(M, M.Info.Imports[I].Request));
          U := PUpval(PtrOf(ModCellsOf(ObjOf(GetRoot(M, rTable)))^.Data[M.Info.Imports[I].Slot]));
          U^.Value := Clo;
          WriteBarrier(@U^.Hdr, Clo);
        end;
    { the imports and indirect exports resolved }
    for M in L do
    begin
      for I := 0 to High(M.Info.IndirectExports) do
      begin
        if (M.Info.IndirectExports[I].ImportName = ModNamespace) or
          (M.Info.IndirectExports[I].ImportName = ModDeferNamespace) then Continue;
        if M.Info.IndirectExports[I].ImportName = ModSource then
        begin
          if not HasModuleSource(DepOf(M, M.Info.IndirectExports[I].Request)) then
            Exit(NoSourceFail(L, M, M.Info.IndirectExports[I]));
          Continue;
        end;
        R := ResolveForLink(DepOf(M, M.Info.IndirectExports[I].Request), M.Info.IndirectExports[I].ImportName, Targets);
        if not (R.Kind in [rkBinding, rkNamespace, rkDeferNS, rkSource]) then
        begin
          ThrowLinkSyntaxError(M, M.Info.IndirectExports[I], MissingExportMessage(M.Info.IndirectExports[I].Request,
            M.Info.IndirectExports[I].ImportName));
          Exit(LinkFail(L));
        end;
      end;
      for I := 0 to High(M.Info.Imports) do
      begin
        D := DepOf(M, M.Info.Imports[I].Request);
        if (M.Info.Imports[I].ImportName = ModDeferNamespace) or (M.Info.Imports[I].ImportName = ModNamespace) then
          Continue;
        if M.Info.Imports[I].ImportName = ModSource then
        begin
          { GetModuleSource of the module: a SyntaxError when it has no source representation }
          if not HasModuleSource(D) then Exit(NoSourceFail(L, M, M.Info.Imports[I]));
          R.Kind := rkSource; R.Module := D; R.Slot := -1;
        end
        else
        begin
          R := ResolveForLink(D, M.Info.Imports[I].ImportName, Targets);
          if (R.Kind = rkSource) and not HasModuleSource(R.Module) then Exit(NoSourceFail(L, M, M.Info.Imports[I]));
          if not (R.Kind in [rkBinding, rkNamespace, rkDeferNS, rkSource]) then
          begin
            if R.Kind = rkAmbiguous then
              ThrowLinkSyntaxError(M, M.Info.Imports[I],
                MissingExportMessage(M.Info.Imports[I].Request, M.Info.Imports[I].ImportName) +
                ' (its star exports provide conflicting bindings for it)')
            else
              ThrowLinkSyntaxError(M, M.Info.Imports[I],
                MissingExportMessage(M.Info.Imports[I].Request, M.Info.Imports[I].ImportName));
            Exit(LinkFail(L));
          end;
        end;
        J := M.Info.Imports[I].Slot;
        Tbl := CellOf(R);
        ValueArrayStore(ModCellsOf(ObjOf(GetRoot(M, rTable))), J, Tbl);
      end;
    end;
    for M in L do M.Status := msLinked;
    Linked := True;
    Result := True;
  finally
    { also after an exception (the system had no memory), which no exit above has seen }
    if not Linked then LinkFail(L);
    if Targets <> nil then
      for Pair in Targets do Pair.Value.Free;
    Targets.Free;
    L.Free;
  end;
end;

{ ---- 16.2.1.5.3 Evaluate (depth first; a cycle's member already evaluating is skipped) ---- }

{ ---- 16.2.1.6.1.3 Evaluate, with the import defer proposal's changes (GatherAsynchronousTransitiveDependencies,
  ReadyForSyncExecution, EvaluateModuleSync) ---- }

function IsCyclic(M: TModRec): Boolean; inline;
begin
  Result := M.Tpl <> nil;   { a typed module (LoadTypedModule) is a Synthetic Module Record }
end;

function HasCap(M: TModRec): Boolean; inline;
begin
  Result := IsObject(GetRoot(M, rCap));
end;

procedure SetEvalError(M: TModRec; E: TValue);
begin
  M.Errored := True;
  if HostExceptionHeld then M.CutShort := True;
  SetRoot(M, rError, E);
end;

{ IsModuleSCCEvaluated }
function SCCEvaluated(M: TModRec): Boolean;
begin
  if M.CycleRoot <> nil then Exit(M.CycleRoot.Status = msEvaluated);
  Result := M.Status = msEvaluated;
end;

{ GatherAsynchronousTransitiveDependencies: the modules with top-level await a deferred module's evaluation will
  need, gathered depth first and stopping at each. Only the requests evaluation follows (EvalOrder): a source
  phase import loads its module and never evaluates it (Source Phase Imports) }
procedure GatherAsyncDeps(M: TModRec; Seen, Res: TRecordSet);
var I: Integer;
begin
  if not Seen.Add(M) then Exit;
  if not IsCyclic(M) then Exit;
  if (M.Status = msEvaluating) or SCCEvaluated(M) then Exit;
  if M.Info.HasTLA then
  begin
    Res.Add(M);
    Exit;
  end;
  for I := 0 to High(M.Info.EvalOrder) do GatherAsyncDeps(DepOf(M, M.Info.EvalOrder[I].Req), Seen, Res);
end;

function AsyncDepsOf(M: TModRec): TRecordSet;
var Seen: TRecordSet;
begin
  Result := TRecordSet.Create;
  Seen := TRecordSet.Create;
  try
    GatherAsyncDeps(M, Seen, Result);
  finally
    Seen.Free;
  end;
end;

{ ReadyForSyncExecution }
function ReadyForSync(M: TModRec; Seen: TRecordSet): Boolean;
var I: Integer;
begin
  Result := True;
  if not IsCyclic(M) then Exit;
  if not Seen.Add(M) then Exit;
  if SCCEvaluated(M) then Exit;
  if M.Status in [msEvaluating, msEvaluatingAsync] then Exit(False);
  if M.Info.HasTLA then Exit(False);
  { the requests evaluation follows: a source phase import's module is never evaluated }
  for I := 0 to High(M.Info.EvalOrder) do
    if not ReadyForSync(DepOf(M, M.Info.EvalOrder[I].Req), Seen) then Exit(False);
end;

{ ExecuteModule of a module without top-level await: its function run to the end }
function ExecuteSync(M: TModRec): Boolean;
var V: TValue; Done: Boolean;
begin
  Result := GeneratorResume(GetRoot(M, rGen), VUndefined, 0, V, Done);
  if Result and Done and IsCompletionEntry(M) then Completion := V;
end;

procedure ExecuteAsyncModule(M: TModRec); forward;

{ AsyncModuleExecutionRejected }
procedure AsyncRejected(M: TModRec; E: TValue);
var I: Integer;
begin
  if M.Status = msEvaluated then Exit;
  PushRoot(E);
  SetEvalError(M, RootAt(TempTop - 1));
  SetRoot(M, rBody, VUndefined);
  M.Status := msEvaluated;
  M.AsyncOrder := -1;
  if HasCap(M) then RejectPendingPromise(GetRoot(M, rCap), RootAt(TempTop - 1));
  for I := 0 to High(M.AsyncParents) do AsyncRejected(M.AsyncParents[I], RootAt(TempTop - 1));
  PopRoots(1);
end;

{ GatherAvailableAncestors }
procedure GatherAncestors(M: TModRec; L: TRecordSet);
var I: Integer; P, Root: TModRec;
begin
  for I := 0 to High(M.AsyncParents) do
  begin
    P := M.AsyncParents[I];
    Root := P.CycleRoot;
    if Root = nil then Root := P;
    if L.Contains(P) or Root.Errored then Continue;
    Dec(P.PendingAsync);
    if P.PendingAsync = 0 then
    begin
      L.Append(P);
      if not P.Info.HasTLA then GatherAncestors(P, L);
    end;
  end;
end;

{ L sorted by [[AsyncEvaluationOrder]], which no two of its records share: a merge sort }
procedure SortByAsyncOrder(L: TRecordList);
var A, B, Swap: array of TModRec; Width, Lo, Mid, Hi, I, J, K: Integer;
begin
  SetLength(A, L.Count);
  SetLength(B, L.Count);
  for I := 0 to L.Count - 1 do A[I] := L[I];
  Width := 1;
  while Width < L.Count do
  begin
    Lo := 0;
    while Lo < L.Count do
    begin
      Mid := Lo + Width;
      if Mid > L.Count then Mid := L.Count;
      Hi := Lo + 2 * Width;
      if Hi > L.Count then Hi := L.Count;
      I := Lo; J := Mid; K := Lo;
      while K < Hi do
      begin
        if (J >= Hi) or ((I < Mid) and (A[I].AsyncOrder <= A[J].AsyncOrder)) then
        begin
          B[K] := A[I];
          Inc(I);
        end
        else
        begin
          B[K] := A[J];
          Inc(J);
        end;
        Inc(K);
      end;
      Lo := Hi;
    end;
    Swap := A; A := B; B := Swap;
    Width := Width * 2;
  end;
  for I := 0 to L.Count - 1 do L[I] := A[I];
end;

{ AsyncModuleExecutionFulfilled }
procedure AsyncFulfilled(M: TModRec);
var L: TRecordSet; I: Integer; P: TModRec; E: TValue;
begin
  if M.Status = msEvaluated then Exit;
  SetRoot(M, rBody, VUndefined);
  M.AsyncOrder := -1;
  M.Status := msEvaluated;
  if HasCap(M) then ResolvePendingPromise(GetRoot(M, rCap), VUndefined);
  L := TRecordSet.Create;
  try
    GatherAncestors(M, L);
    SortByAsyncOrder(L.Items);
    for I := 0 to L.Items.Count - 1 do
    begin
      P := L.Items[I];
      if P.Status = msEvaluated then Continue;
      if P.Info.HasTLA then ExecuteAsyncModule(P)
      else if not ExecuteSync(P) then
      begin
        E := Pending;
        Pending := VUndefined;
        AsyncRejected(P, E);
      end
      else
      begin
        P.AsyncOrder := -1;
        P.Status := msEvaluated;
        if HasCap(P) then ResolvePendingPromise(GetRoot(P, rCap), VUndefined);
      end;
    end;
  finally
    L.Free;
  end;
end;

function AsyncFulfilledFn(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var V: TValue;
begin
  { the module function's last step, an iterator result: its value is the completion value of an entry compiled
    to keep it }
  if IsCompletionEntry(Mods[NativeData]) and (Argc >= 1) and IsObject(Args[1]) and GetV(Args[1], AtomValue, V) then
    Completion := V;
  Pending := VUndefined;
  AsyncFulfilled(Mods[NativeData]);
  Res := VUndefined;
  Result := True;
end;

function AsyncRejectedFn(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var E: TValue;
begin
  if Argc >= 1 then E := Args[1] else E := VUndefined;
  AsyncRejected(Mods[NativeData], E);
  Res := VUndefined;
  Result := True;
end;

{ ExecuteAsyncModule: the body runs to its first await; the promise its function returns settles when it ends }
procedure ExecuteAsyncModule(M: TModRec);
var P, F: TValue;
begin
  if not CallValue(AsyncGeneratorNext, GetRoot(M, rGen), nil, 0, P) then
  begin
    P := Pending;
    Pending := VUndefined;
    PushRoot(P);
    P := NewPendingPromise;
    RejectPendingPromise(P, RootAt(TempTop - 1));
    PopRoots(1);
  end;
  PushRoot(P);
  SetRoot(M, rBody, P);
  PushRoot(NewNativeFunctionData(AsyncFulfilledFn, '', 0, M.Id));
  F := NewNativeFunctionData(AsyncRejectedFn, '', 1, M.Id);
  PushRoot(F);
  PromiseThenNative(RootAt(TempTop - 3), RootAt(TempTop - 2), RootAt(TempTop - 1), VUndefined);
  PopRoots(3);
end;

{ IncrementModuleAsyncEvaluationCount }
function NextAsyncOrder: Int64; noinline;
begin
  Inc(AsyncEvalCount);
  Result := AsyncEvalCount;
end;

procedure AddAsyncParent(D, M: TModRec);
begin
  SetLength(D.AsyncParents, Length(D.AsyncParents) + 1);
  D.AsyncParents[High(D.AsyncParents)] := M;
end;

{ InnerModuleEvaluation }
function InnerEval(M: TModRec; Stack: TList<TModRec>; var Index: Integer): Boolean;
var L, G: TRecordSet; I, J, ModIndex: Integer; D: TModRec; Done: Boolean;
begin
  Result := True;
  if not IsCyclic(M) then Exit;
  if M.Status in [msEvaluatingAsync, msEvaluated] then
  begin
    if M.Errored then begin Pending := GetRoot(M, rError); Exit(False); end;
    Exit;
  end;
  if M.Status = msEvaluating then Exit;
  { an evaluation that an exception of the host's ends is marked without asking for memory (SupersedeCutShort) }
  if not RootInReach(M, RS - 1) then SetRoot(M, RS - 1, VUndefined);
  M.Status := msEvaluating;
  Inc(EvalStarts);
  M.EvalStart := EvalStarts;
  ModIndex := Index;
  M.DFSAnc := Index;
  M.PendingAsync := 0;
  Inc(Index);
  L := TRecordSet.Create;
  try
    for I := 0 to High(M.Info.EvalOrder) do
    begin
      D := DepOf(M, M.Info.EvalOrder[I].Req);
      if not M.Info.EvalOrder[I].Eager then
      begin
        G := AsyncDepsOf(D);
        try
          for J := 0 to G.Items.Count - 1 do L.Add(G.Items[J]);
        finally
          G.Free;
        end;
      end
      else L.Add(D);
    end;
    Stack.Add(M);
    for I := 0 to L.Items.Count - 1 do
    begin
      D := L.Items[I];
      if not InnerEval(D, Stack, Index) then Exit(False);
      if not IsCyclic(D) then Continue;
      if D.Status = msEvaluating then
      begin
        if D.DFSAnc < M.DFSAnc then M.DFSAnc := D.DFSAnc;
      end
      else
      begin
        if D.CycleRoot <> nil then D := D.CycleRoot;
        if D.Errored then begin Pending := GetRoot(D, rError); Exit(False); end;
      end;
      if D.AsyncOrder > 0 then
      begin
        Inc(M.PendingAsync);
        AddAsyncParent(D, M);
      end;
    end;
  finally
    L.Free;
  end;
  if (M.PendingAsync > 0) or M.Info.HasTLA then
  begin
    M.AsyncOrder := NextAsyncOrder;
    if M.PendingAsync = 0 then ExecuteAsyncModule(M);
  end
  else if not ExecuteSync(M) then Exit(False);
  if M.DFSAnc = ModIndex then
    repeat
      D := Stack[Stack.Count - 1];
      Stack.Delete(Stack.Count - 1);
      if D.AsyncOrder > 0 then D.Status := msEvaluatingAsync else D.Status := msEvaluated;
      Done := D = M;
      D.CycleRoot := M;
    until Done;
end;

{ whether M's evaluation has begun: it has its promise }
function EvaluationBegan(M: TModRec): Boolean;
begin
  if (M.Status in [msEvaluatingAsync, msEvaluated]) and (M.CycleRoot <> nil) then M := M.CycleRoot;
  Result := HasCap(M);
end;

{ Evaluate(): the promise of the module's evaluation (its cycle root's), P when the caller has one for an evaluation that
  has not begun }
function EvaluateModule(M: TModRec; P: TValue = VUndefined): TValue;
var Stack: TList<TModRec>; Index, I: Integer;
begin
  if SupersedeDue <> [] then
  begin
    PushRoot(P);
    FinishSupersede;
    P := RootAt(TempTop - 1);
    PopRoots(1);
  end;
  if (M.Status in [msEvaluatingAsync, msEvaluated]) and (M.CycleRoot <> nil) then M := M.CycleRoot;
  if HasCap(M) then Exit(GetRoot(M, rCap));
  Stack := TList<TModRec>.Create;
  try
    if not IsObject(P) then P := NewPendingPromise;
    SetRoot(M, rCap, P);
    Index := 0;
    if not InnerEval(M, Stack, Index) then
    begin
      PushRoot(Pending);
      Pending := VUndefined;
      for I := 0 to Stack.Count - 1 do
      begin
        Stack[I].Status := msEvaluated;
        SetEvalError(Stack[I], RootAt(TempTop - 1));
      end;
      RejectPendingPromise(GetRoot(M, rCap), RootAt(TempTop - 1));
      PopRoots(1);
    end
    else if M.Status = msEvaluated then ResolvePendingPromise(GetRoot(M, rCap), VUndefined);
  finally
    Stack.Free;
  end;
  Result := GetRoot(M, rCap);
end;

{ NSDeferHook: EnsureDeferredNamespaceEvaluation, EvaluateModuleSync }
function DeferEval(NS: TValue): Boolean;
var M: TModRec; Seen: TRecordSet; Ready: Boolean; P, R: TValue;
begin
  M := Mods[IntOf(ObjOf(NS)^.Aux2)];
  Seen := TRecordSet.Create;
  try
    Ready := ReadyForSync(M, Seen);
  finally
    Seen.Free;
  end;
  if not Ready then
    Exit(ThrowTypeError('A deferred module cannot be evaluated while it or a dependency is evaluating or has top-level await'));
  P := EvaluateModule(M);
  case PromiseStatus(P, R) of
    1: Result := True;
    2:
      begin
        { the reader gets the error thrown: the evaluation's promise is not left rejected without a handler }
        ObjOf(P)^.OFlags := ObjOf(P)^.OFlags or 1;
        Pending := R;
        Result := False;
      end;
  else
    Result := ThrowTypeError('A deferred module''s evaluation did not complete synchronously');
  end;
end;

function LoadAndLink(const Address: TModuleAddress; var M: TModRec;
  const CompanionSource: UnicodeString = ''): Boolean;
begin
  Result := LoadModule(Address, M, CompanionSource);
  if Result and (M.Status = msNew) then Result := Link(M);
end;

type
  { what an attempt to load a graph that can wait changes for its time (BeginAttempt, EndAttempt) }
  TLoadAttempt = record
    HostLoading, Waits: Boolean;
    Rules: TLoadRules;
    Pass: Int64;
  end;

procedure BeginAttempt(out A: TLoadAttempt; ForHost: Boolean; Rules: TLoadRules);
begin
  A.HostLoading := HostLoading;
  A.Rules := LoadRules;
  A.Pass := LoadPass;
  A.Waits := LoadWaits;
  HostLoading := ForHost;
  LoadRules := Rules;
  Inc(LoadPasses);
  LoadPass := LoadPasses;
  LoadWaits := False;
end;

{ whether the attempt ended because a source comes later }
function EndAttempt(const A: TLoadAttempt): Boolean;
begin
  Result := LoadWaits;
  HostLoading := A.HostLoading;
  LoadRules := A.Rules;
  LoadPass := A.Pass;
  LoadWaits := A.Waits;
end;

function LoadBesideWaits(Root: TModRec): Boolean; forward;
procedure ReleaseEarlierEntries; forward;
function WaitForEntry(M: TModRec): TValue; forward;

{ an entry's module (or the one of a Script's imports) loaded and linked. When one of its static imports comes later,
  what is there is loaded and Evaluation is the promise of the evaluation that begins once the rest has come
  (ContinueEntry); else Evaluation is undefined, and the caller evaluates M }
function LoadEntry(const Address: TModuleAddress; const CompanionSource: UnicodeString; out M: TModRec;
  out Evaluation: TValue): Boolean;
var A: TLoadAttempt; Waits: Boolean;
begin
  Evaluation := VUndefined;
  M := nil;
  BeginAttempt(A, HostLoading, LoadRules);
  try
    Result := LoadAndLink(Address, M, CompanionSource);
    if not Result and LoadWaits then LoadBesideWaits(M);
  finally
    Waits := EndAttempt(A);
  end;
  if Result or not Waits then Exit;
  if M = nil then Exit(ThrowTypeError('Cannot find module ' + QuotedStr(StackSourceForDisplay(Address.Path))));
  Evaluation := WaitForEntry(M);
  Result := True;
end;

{ M, under the address of an entry whose code the host gives, is this entry: no run had it as its entry yet, its code is
  the one given, and either the host's set-up loaded it, a globals module's import say, or it has not started and
  another module has it, such as one of a cycle that was preloaded. A second record would run the program twice }
function IsEntryLoadedBefore(M: TModRec; const Entry: TModuleAddress): Boolean;
var Other, D: TModRec; Imported: Boolean; Src: UnicodeString; TextHash: QWord;
begin
  if M.OfRun or (M.Errored and (M.Status = msNew)) then Exit(False);
  if M.Rules = lrEngine then
  begin
    if M.EvalStart <> 0 then Exit(False);
    Imported := False;
    for Other in Mods do
      if (Other <> M) and not Other.Superseded then
        for D in Other.Deps do Imported := Imported or (D = M);
    if not Imported then Exit(False);
  end;
  { bytecode and a source say nothing of each other: the set-up's is then the program too }
  if M.Bytecode <> (ProvidedArtifactPath = Entry.Path) then Exit(True);
  if M.Bytecode then Exit(M.Hash = BytesHashOf(ProvidedArtifactBytes));
  { a host that reads the file as a list of lines gives it with other line ends }
  Result := ReadSource(Entry, Src);
  if Result then SourceHashOf(Src, TextHash);
  Result := Result and (M.TextHash = TextHash);
end;

{ the record an earlier run or import left under the address of an entry whose code the host gives: it goes, so that the
  entry is made from that code, unless it is this entry already. What imported the record keeps it, and an evaluation
  that still waits goes on }
procedure SupersedeEarlierEntry(const Entry: TModuleAddress);
var M: TModRec;
begin
  M := FindForLoad(Entry);
  if M <> nil then
    if IsEntryLoadedBefore(M, Entry) then
    begin
      M.OfRun := True;
      M.Found := True;
    end
    else
    begin
      Supersede(M);
      M.EarlierEntry := True;
    end;
  ReleaseEarlierEntries;
end;

{ the host's entry point: the module loaded, linked and evaluated, its evaluation's jobs run until it settles }
function RunModuleFile(const Path: UnicodeString; var Phase: Integer): Boolean;
var M: TModRec; P, R: TValue; Entry: TModuleAddress; Given: Boolean;
begin
  Phase := 0;
  { a provided entry may have no file for the resolver to find }
  if (ProvidedPath <> '') and (ProvidedPath = Path) then
  begin
    Entry := HostFileAddress(Path);
    if ProvidedArtifactPath = Path then Entry.RealPath := ProvidedArtifactRealPath;
    SupersedeEarlierEntry(Entry);
    Given := True;
  end
  else
  begin
    Entry := ResolvePath(Path, '');
    Given := False;
  end;
  EntryEvalPromise := VUndefined;
  try
    if not LoadEntry(Entry, '', M, P) then Exit(False);
  finally
    ClearParsedEntryModule;
  end;
  M.OfRun := Given;
  if Given then CompletionModule := M.Id;
  Phase := 1;
  if not IsObject(P) then P := EvaluateModule(M);
  PushRoot(P);
  EntryEvalPromise := RootAt(TempTop - 1);
  if PromiseStatus(RootAt(TempTop - 1), R) = 0 then
    if not RunMicrotasks then begin PopRoots(1); Exit(False); end;
  P := RootAt(TempTop - 1);
  PopRoots(1);
  if PromiseStatus(P, R) = 2 then begin Pending := R; Exit(False); end;
  Result := True;
end;

{ a record by the name it was loaded under, for diagnostics and virtual module registration }
function FindModuleByPath(const Path: UnicodeString): TModRec;
var M, Next: TModRec; Probes: Integer;
begin
  Result := nil;
  if (PathTable = nil) or not PathTable.TryGetValue(Path, Next) then Exit;
  Probes := 0;
  while Next <> nil do
  begin
    M := Next;
    Next := M.NextByPath;
    Inc(Probes);
    if (M.Address.Path = Path) and (M.Address.ModuleType = '') and (M.Address.ScriptOrigin = '') and
       (M.Realm = CurRealm) and not M.Superseded then
    begin
      Result := M;
      Break;
    end;
  end;
  CountModuleRecordLookup(Probes);
end;

function ModuleRecordExists(const Key: UnicodeString): Boolean;
begin
  if Mods = nil then Exit(False);
  if FindModuleByPath(Key) <> nil then Exit(True);
  Result := IsAbsoluteFilePath(Key) and (FindModule(HostFileAddress(Key)) <> nil);
end;

{ Goccia.VM's ModSlotNameHook: the import or local export of the module whose cell table is Table at Slot }
function ModSlotName(Table: TValue; Slot: Integer): UnicodeString;
var M: TModRec; I: Integer;
begin
  Result := '';
  if Mods = nil then Exit;
  for M in Mods do
    if (M.Info <> nil) and (GetRoot(M, rTable) = Table) then
    begin
      for I := 0 to High(M.Info.Imports) do
        if (M.Info.Imports[I].Slot = Slot) and (M.Info.Imports[I].LocalName <> '') then
          Exit(M.Info.Imports[I].LocalName);
      for I := 0 to High(M.Info.LocalExports) do
        if M.Info.LocalExports[I].Slot = Slot then Exit(M.Info.LocalExports[I].LocalName);
      Exit;
    end;
end;

function StartScriptImports(const EntryPath, ScriptName: UnicodeString; ScriptId: Integer; const Source: UnicodeString;
  var Evaluation: TValue; out Imports: TObject): Boolean;
var M: TModRec; R: TValue; Address: TModuleAddress;
begin
  Evaluation := VUndefined;
  EntryEvalPromise := VUndefined;
  Imports := nil;
  Inc(ScriptImportRuns);
  Address := Default(TModuleAddress);
  Address.Path := EntryPath + ScriptImportsSuffix;
  if ScriptImportRuns > 1 then Address.Path := Address.Path + UnicodeString(IntToStr(ScriptImportRuns));
  Address.ScriptOrigin := EntryPath;
  Address.ScriptName := ScriptName;
  { its requests resolve from the entry's real file (NewScriptReferrer) }
  Address.ImportBase := ScriptBaseOf(ScriptId);
  if not LoadEntry(Address, Source, M, R) then
  begin
    if M <> nil then Supersede(M);
    Exit(False);
  end;
  Imports := M;
  if not IsObject(R) then R := EvaluateModule(M);
  PushRoot(R);
  EntryEvalPromise := RootAt(TempTop - 1);
  if PromiseStatus(RootAt(TempTop - 1), R) = 0 then
    if not RunMicrotasks then begin PopRoots(1); Exit(False); end;
  Evaluation := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

function FinishScriptImports(Evaluation: TValue; Imports: TObject): Boolean;
var M: TModRec; R: TValue; I: Integer;
begin
  M := TModRec(Imports);
  { its address is this run's, and the globals bound here hold the cells they read: nothing asks for it again }
  if M <> nil then Supersede(M);
  case PromiseStatus(Evaluation, R) of
    1: ;
    2: begin Pending := R; Exit(False); end;
  else
    Exit(ThrowTypeError('await: Promise did not settle'));
  end;
  if (M = nil) or (M.Info = nil) then Exit(ThrowTypeError('The Script entry''s imports did not load'));
  for I := 0 to High(M.Info.Imports) do
    if M.Info.Imports[I].LocalName <> '' then
      if not BindGlobalImport(AtomOf(M.Info.Imports[I].LocalName),
        ModCellsOf(ObjOf(GetRoot(M, rTable)))^.Data[M.Info.Imports[I].Slot]) then Exit(False);
  Result := True;
end;

procedure SetResolveError(V: TValue);
begin
  ResolveErrorV := V;
end;

function TakeEntryEvaluation: TValue;
begin
  Result := EntryEvalPromise;
  EntryEvalPromise := VUndefined;
end;

function EntryEvaluationPending: Boolean;
var R: TValue;
begin
  Result := IsObject(EntryEvalPromise) and (PromiseStatus(EntryEvalPromise, R) = 0);
end;

function EntryEvaluationFailed(out Reason: TValue): Boolean;
begin
  Reason := VUndefined;
  Result := IsObject(EntryEvalPromise) and (PromiseStatus(EntryEvalPromise, Reason) = 2);
end;

function ModuleEvaluationMark: Int64;
begin
  Result := AsyncEvalCount;
end;

function ModuleEvaluationsPendingSince(Mark: Int64): Boolean;
var I: Integer;
begin
  Result := False;
  if Mods = nil then Exit;
  for I := 0 to Mods.Count - 1 do
    if (Mods[I].Status = msEvaluatingAsync) and (Mods[I].AsyncOrder > Mark) then Exit(True);
end;

procedure FailModuleEvaluationsSince(Mark: Int64; E: TValue);
var I: Integer;
begin
  if Mods = nil then Exit;
  PushRoot(E);
  for I := 0 to Mods.Count - 1 do
    if (Mods[I].Status = msEvaluatingAsync) and (Mods[I].AsyncOrder > Mark) then
      AsyncRejected(Mods[I], RootAt(TempTop - 1));
  PopRoots(1);
end;

{ M, the module at Path, evaluated until that ends, and its namespace. It waits for the host's work made since Since
  (ModuleHostTaskHook) }
function EvaluatedNamespace(M: TModRec; const Path: UnicodeString; Since: Integer; var NS: TValue): Boolean;
var P, R: TValue; Ran: Boolean;
begin
  PushRoot(EvaluateModule(M));
  while PromiseStatus(RootAt(TempTop - 1), R) = 0 do
  begin
    if not RunMicrotasks then begin PopRoots(1); Exit(False); end;
    if (PromiseStatus(RootAt(TempTop - 1), R) <> 0) or not Assigned(ModuleHostTaskHook) then Break;
    if not ModuleHostTaskHook(Since, Ran) then begin PopRoots(1); Exit(False); end;
    if not Ran then Break;
  end;
  P := RootAt(TempTop - 1);
  PopRoots(1);
  case PromiseStatus(P, R) of
    1: ;
    2:
      begin
        { the caller reports it, so it is not a rejection without a handler too }
        Pending := R;
        MarkRejectionHandled(P);
        Exit(False);
      end;
  else
    Exit(ThrowTypeError('The module ' + StackSourceForDisplay(Path) + ' did not finish evaluating'));
  end;
  NS := GetNamespace(M);
  Result := True;
end;

function EvaluateModuleNamespace(const Path: UnicodeString; var NS: TValue): Boolean;
var M: TModRec; SavedRules: TLoadRules; Since: Integer;
begin
  { what the script or an earlier step has under way is not this module's to wait for, and a load that a callback of a
    run asks for (lrEngine) holds that run up for no request }
  if (HostLoadRules = lrEngine) or not Assigned(ModuleHostWorkMark) then Since := High(Integer)
  else Since := ModuleHostWorkMark;
  SavedRules := LoadRules;
  LoadRules := HostLoadRules;
  try
    if not LoadAndLink(ResolvePath(Path, ''), M) then Exit(False);
  finally
    { what its evaluation runs, the script's queued jobs among it, imports by the rules of the code that asks
      (ContinueImport) }
    LoadRules := SavedRules;
  end;
  { what it runs may load a newer version of the file meanwhile: this one's namespace is asked for at the end }
  Inc(M.Holds);
  Result := False;
  try
    Result := EvaluatedNamespace(M, Path, Since, NS);
  finally
    if Result then PushRoot(NS);
    LetGo(M);
    if Result then
    begin
      NS := RootAt(TempTop - 1);
      PopRoots(1);
    end;
  end;
end;

{ ---- 13.3.10 import() ---- }

const
  { ImportPhase of import.source() and import.defer() (Goccia.VM), 0 for a plain import() }
  IMPORT_PHASE_SOURCE = 1;
  IMPORT_PHASE_DEFER = 2;
  { the record of an import(), or of an entry that waits, a value array: only the natives of its job and of the
    reactions that settle it name it (their Aux1), so it goes with the last of them, whether they ran or were dropped }
  IMPORT_PROMISE = 0;      { undefined once settled }
  IMPORT_REFERRER = 1;     { the referrer's path, or its module's or Script's id }
  IMPORT_SPECIFIER = 2;
  IMPORT_FLAGS = 3;
  IMPORT_STACK = 4;        { the frames of the call (StackFramesNow): its failure, found in a job, is located there }
  IMPORT_NUMBER = 5;       { which import() of the engine it is (ImportsMade) }
  IMPORT_MODULE = 6;       { the module's id, once it is linked or an import() that waits found it; an entry's, from the
                             start. Undefined again once the import is done with it (DropImportModule) }
  IMPORT_DEPS_LEFT = 7;    { import.defer(): the asynchronous dependencies still evaluating }
  IMPORT_FIELDS = 8;
  { IMPORT_FLAGS }
  IMPORT_SOURCE = 1;       { import.source() }
  IMPORT_DEFER = 2;        { import.defer() }
  IMPORT_COMPUTED = 4;     { a specifier computed at run time }
  IMPORT_PRELOADS = 8;     { a PreloadModule }
  IMPORT_ENTRY = 16;       { an entry whose static imports come later (WaitForEntry): IMPORT_PROMISE is its evaluation's }

function ImportField(Rec, Field: Integer): TValue;
begin
  Result := PValueArray(PtrOf(RootAt(Rec)))^.Data[Field];
end;

procedure SetImportField(Rec, Field: Integer; V: TValue);
begin
  ValueArrayStore(PValueArray(PtrOf(RootAt(Rec))), Field, V);
end;

function ImportHas(Rec, Flag: Integer): Boolean;
begin
  Result := (IntOf(ImportField(Rec, IMPORT_FLAGS)) and Flag) <> 0;
end;

{ an import native's record, rooted until the native pops it; read before anything it does runs another native }
function PushImportRecord: Integer;
begin
  Result := TempTop;
  PushRoot(SelfData);
end;

{ the import whose record is rooted at Rec is done with its module }
procedure DropImportModule(Rec: Integer);
var V: TValue;
begin
  V := ImportField(Rec, IMPORT_MODULE);
  if not IsInt(V) then Exit;
  SetImportField(Rec, IMPORT_MODULE, VUndefined);
  LetGo(Mods[IntOf(V)]);
end;

{ the module of the import record rooted at Rec, held until DropImportModule. An import that is dropped before it
  settles, as at the end of a failed run, keeps it held: it can still be put back (PutBackWaitingImports) }
procedure SetImportModule(Rec: Integer; M: TModRec);
begin
  Inc(M.Holds);
  DropImportModule(Rec);
  SetImportField(Rec, IMPORT_MODULE, MkInt(M.Id));
end;

{ a dynamic import's promise settled (once) }
procedure SettleImport(Rec: Integer; Ok: Boolean; V: TValue);
var P, R: TValue;
begin
  P := ImportField(Rec, IMPORT_PROMISE);
  if not IsObject(P) or (PromiseStatus(P, R) <> 0) then Exit;
  SetImportField(Rec, IMPORT_PROMISE, VUndefined);
  if Ok then ResolvePendingPromise(P, V) else RejectPendingPromise(P, V);
  DropImportModule(Rec);
end;

{ fulfilledClosure: the namespace (deferred for import.defer()), nothing for an entry }
procedure ImportFulfilled(Rec: Integer);
var M: TModRec; NS: TValue;
begin
  if ImportHas(Rec, IMPORT_ENTRY) then
  begin
    SettleImport(Rec, True, VUndefined);
    Exit;
  end;
  M := Mods[IntOf(ImportField(Rec, IMPORT_MODULE))];
  if ImportHas(Rec, IMPORT_DEFER) then NS := GetDeferredNamespace(M) else NS := GetNamespace(M);
  SettleImport(Rec, True, NS);
end;

function ImportFulfilledFn(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  ImportFulfilled(PushImportRecord);
  PopRoots(1);
  Res := VUndefined;
  Result := True;
end;

{ import.defer(): one of the asynchronous dependencies evaluated; the namespace once all are }
function ImportDepFulfilledFn(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Rec, N: Integer;
begin
  Rec := PushImportRecord;
  N := IntOf(ImportField(Rec, IMPORT_DEPS_LEFT)) - 1;
  SetImportField(Rec, IMPORT_DEPS_LEFT, MkInt(N));
  if N = 0 then ImportFulfilled(Rec);
  PopRoots(1);
  Res := VUndefined;
  Result := True;
end;

function ImportRejectedFn(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var E: TValue;
begin
  if Argc >= 1 then E := Args[1] else E := VUndefined;
  SettleImport(PushImportRecord, False, E);
  PopRoots(1);
  Res := VUndefined;
  Result := True;
end;

procedure ThenImport(P: TValue; OnF: TNativeFn; Rec: Integer);
var F: TValue;
begin
  PushRoot(P);
  PushRoot(NewDataNative(OnF, 0, RootAt(Rec)));
  F := NewDataNative(ImportRejectedFn, 1, RootAt(Rec));
  PushRoot(F);
  PromiseThenNative(RootAt(TempTop - 3), RootAt(TempTop - 2), RootAt(TempTop - 1), VUndefined);
  PopRoots(3);
end;

{ the path an import() made by code known only by its source name (eval code) resolves from: the real path of the
  module or file its code is in, Ref itself when it names none }
function ReferrerFilePath(const Ref: UnicodeString): UnicodeString;
var M: TModRec; Found: TModRec; Real: UnicodeString; Probes: Integer;
begin
  Result := Ref;
  if (Ref = '') or (Ref[1] = '<') then Exit;
  { the record of the code's module, the running realm's first: a ShadowRealm's importValue runs in the realm it
    evaluates in, and the address is the same in each }
  Found := nil;
  M := nil;
  if PathTable <> nil then PathTable.TryGetValue(Ref, M);
  Probes := 0;
  while M <> nil do
  begin
    Inc(Probes);
    if (M.Address.Path = Ref) and (M.Address.ModuleType = '') and not M.Superseded then
    begin
      Found := M;
      if M.Realm = CurRealm then Break;
    end;
    M := M.NextByPath;
  end;
  CountModuleRecordLookup(Probes);
  if Found <> nil then Exit(Found.Address.ReferrerPath);
  { a host module's key (goccia:, a URL) is never a file name, and a relative one is the script's as given }
  if not IsAbsoluteFilePath(Ref) and (Pos(':', Ref) > 0) then Exit;
  Real := HostRealFilePath(UnicodeString(ExpandFileName(string(Ref))));
  if Real <> '' then Result := Real;
end;

{ the base an import() resolves from, found when it is made: a module's code its record's, a Script's its
  NewScriptReferrer base, other code (eval code) its source name's (ReferrerFilePath) }
function ImportReferrerBase(const SourceName: UnicodeString; ModuleId: Integer): UnicodeString;
begin
  if (ModuleId > 0) and (ModuleId <= Mods.Count) then Exit(Mods[ModuleId - 1].Address.ReferrerPath);
  Result := ScriptBaseOf(ModuleId);
  if Result = '' then Result := ReferrerFilePath(SourceName);
end;

{ every module that M imports loaded, none of them linked }
function LoadGraphOf(M: TModRec): Boolean;
var L: TList<TModRec>;
begin
  if M.Status <> msNew then Exit(True);
  L := TList<TModRec>.Create;
  try
    Result := LoadWholeGraph(M, L);
  finally
    LinkFail(L);
    L.Free;
  end;
end;

{ the module at Address and every module it imports loaded, none of them linked }
function LoadGraph(const Address: TModuleAddress; var M: TModRec): Boolean;
begin
  Result := LoadModule(Address, M) and LoadGraphOf(M);
end;

{ An attempt that waits has loaded what its walk reached, and that walk stops at a module that is loaded already. One of
  those can be of a cycle whose load failed or waited in an earlier attempt: what it lacks loads here, so that the host is
  asked for it now and an error in it wins over the wait. False with that error pending. }
function LoadBesideWaits(Root: TModRec): Boolean;
var L: TList<TModRec>; M, D: TModRec; I: Integer;
begin
  Result := True;
  if Root = nil then Exit;
  L := TList<TModRec>.Create;
  try
    Root.SeenPass := LoadPass;
    L.Add(Root);
    I := 0;
    while I < L.Count do
    begin
      M := L[I];
      Inc(I);
      LoadWaits := False;
      if RequestsUnloaded(M) and not LinkRequests(M) and not LoadWaits then Exit(False);
      for D in M.Deps do
        if (D <> nil) and (D.Status = msNew) and (D.SeenPass <> LoadPass) then
        begin
          D.SeenPass := LoadPass;
          L.Add(D);
        end;
    end;
  finally
    L.Free;
  end;
  LoadWaits := True;
end;

function ImportJob(Args: PValue; Argc: Integer; var Res: TValue): Boolean; forward;

{ the import whose record is rooted at Rec tries again at ResumeWaitingImports: as it was made, in this realm and async
  context, with this record }
procedure WaitForSource(Rec: Integer);
begin
  PushRoot(NewDataNative(ImportJob, 0, RootAt(Rec)));
  ChainAdd(WaitingImports, RootAt(TempTop - 1));
  ChainAdd(WaitingImports, GetAsyncContext);
  PopRoots(1);
end;

{ the entry's module M waits for its static imports; the promise of its evaluation }
function WaitForEntry(M: TModRec): TValue;
var R: PValueArray; Rec: Integer;
begin
  PushRoot(NewPendingPromise);
  R := NewValueArray(IMPORT_FIELDS);
  R^.Len := IMPORT_FIELDS;
  Rec := TempTop;
  PushRoot(MkPtr(R));
  SetImportField(Rec, IMPORT_PROMISE, RootAt(Rec - 1));
  SetImportField(Rec, IMPORT_FLAGS, MkInt(IMPORT_ENTRY));
  SetImportField(Rec, IMPORT_NUMBER, MkNumber(ImportsMade));
  SetImportModule(Rec, M);
  Inc(ImportsMade);
  WaitForSource(Rec);
  Result := RootAt(Rec - 1);
  PopRoots(2);
end;

{ what M's graph still lacks loaded, and M linked }
function LoadRest(M: TModRec): Boolean;
begin
  Result := (not RequestsUnloaded(M) or LinkRequests(M)) and ((M.Status <> msNew) or Link(M));
end;

{ the entry whose record is rooted at Rec tries again: it evaluates once its static imports are there }
procedure ContinueEntry(Rec: Integer);
var A: TLoadAttempt; M: TModRec; Loaded, Waits: Boolean; P: TValue;
begin
  M := Mods[IntOf(ImportField(Rec, IMPORT_MODULE))];
  { an entry's modules are its own, whatever was loaded since (IsHostOwnedModule) }
  BeginAttempt(A, False, lrEngine);
  try
    ImportComputed := False;
    Loaded := LoadRest(M);
    if not Loaded and LoadWaits then LoadBesideWaits(M);
  finally
    Waits := EndAttempt(A);
  end;
  if not Loaded then
  begin
    if Waits then WaitForSource(Rec)
    else
    begin
      P := Pending;
      Pending := VUndefined;
      SettleImport(Rec, False, P);
    end;
    Exit;
  end;
  { an import() that reached the entry's module first has begun its evaluation }
  if EvaluationBegan(M) then ThenImport(EvaluateModule(M), ImportFulfilledFn, Rec)
  else
  begin
    { its evaluation settles the promise, and M is linked: nothing else asks by this record }
    DropImportModule(Rec);
    P := ImportField(Rec, IMPORT_PROMISE);
    SetImportField(Rec, IMPORT_PROMISE, VUndefined);
    EvaluateModule(M, P);
  end;
end;

{ the earlier run's entry that an import() found before it waited, which it goes on with (EarlierEntry), or nil }
function FoundEarlierEntry(Rec: Integer): TModRec;
var V: TValue;
begin
  V := ImportField(Rec, IMPORT_MODULE);
  if not IsInt(V) then Exit(nil);
  Result := Mods[IntOf(V)];
  if not Result.EarlierEntry then Result := nil;
end;

{ the import's promise rejects with the pending error, or with the run's end }
procedure RejectImport(Rec: Integer);
var R, St: TValue; Text, LinkSource, CallFrames: UnicodeString; LinkLine, LinkColumn: Integer;
begin
  R := Pending;
  Pending := VUndefined;
  { an error made here has no frames of its own: it takes the import() call's }
  if IsString(ImportField(Rec, IMPORT_STACK)) then CallFrames := StrToUnicode(StrOf(ImportField(Rec, IMPORT_STACK)))
  else CallFrames := '';
  if IsObject(R) and (CallFrames <> '') then
  begin
    PushRoot(R);
    { a link error names its declaration in its one frame: the import() call's frames follow it }
    if ErrorSourceLocation(RootAt(TempTop - 1), LinkSource, LinkLine, LinkColumn) and
       ErrorStackProvenance(RootAt(TempTop - 1), Text) then
      SetEngineErrorStack(RootAt(TempTop - 1), Text + CallFrames, ProfileStackTraces, LinkSource, LinkLine,
        LinkColumn)
    else if (not ErrorStackProvenance(RootAt(TempTop - 1), Text) or (Pos(#10'    at ', Text) = 0)) and
       (not GetV(RootAt(TempTop - 1), AtomStack, St) or not IsString(St) or
        (Pos(#10'    at ', StrToUnicode(StrOf(St))) = 0)) then
    begin
      Pending := VUndefined;
      if IsString(St) then Text := StrToUnicode(StrOf(St)) else Text := 'Error';
      SetEngineErrorStack(RootAt(TempTop - 1), Text + CallFrames);
    end;
    R := RootAt(TempTop - 1);
    PopRoots(1);
  end;
  SettleImport(Rec, False, R);
end;

{ loads and links a dynamic import's module, then evaluates it (ContinueDynamicImport), or only loads it and what it
  imports (a PreloadModule); its record is rooted at Rec }
procedure ContinueImport(Rec: Integer);
var J: Integer; M: TModRec; Ref, Spec: UnicodeString; G: TRecordSet; R: TValue;
  Loaded, ForHost, Waits, FromSource, Preloads, Found: Boolean; A: TLoadAttempt;
  Address: TModuleAddress; Rules: TLoadRules;
begin
  if ImportHas(Rec, IMPORT_ENTRY) then
  begin
    ContinueEntry(Rec);
    Exit;
  end;
  { a load meets no call or back edge: a refusal of the memory limit, or a spent limit, stops the import here }
  if not PollDeadlineLimits then
  begin
    RejectImport(Rec);
    Exit;
  end;
  FromSource := ImportHas(Rec, IMPORT_SOURCE);
  Preloads := ImportHas(Rec, IMPORT_PRELOADS);
  R := ImportField(Rec, IMPORT_REFERRER);
  Spec := StrToUnicode(StrOf(ImportField(Rec, IMPORT_SPECIFIER)));
  { a host module's import loads modules for the host }
  Rules := lrEngine;
  if IsString(R) then
  begin
    { a base found when the import was made (#0 first, #1 for one of a host-owned module), or the source name of the
      code that made it }
    Ref := StrToUnicode(StrOf(R));
    ForHost := (Ref <> '') and (Ref[1] = #1);
    if (Ref <> '') and (Ref[1] <= #1) then Delete(Ref, 1, 1) else Ref := ReferrerFilePath(Ref);
  end
  else if IntOf(R) < 0 then
  begin
    Ref := ScriptBaseOf(IntOf(R));
    ForHost := False;
  end
  else
  begin
    M := Mods[IntOf(R) - 1];
    Ref := M.Address.ReferrerPath;
    ForHost := IsHostOwnedModule(M);
    Rules := ImportRulesOf(M);
  end;
  BeginAttempt(A, ForHost, Rules);
  try
    ImportComputed := ImportHas(Rec, IMPORT_COMPUTED);
    M := FoundEarlierEntry(Rec);
    Found := M <> nil;
    { the source phase (Source Phase Imports, ContinueDynamicImport): the module loaded, not linked or evaluated }
    SourcePhaseRequest := FromSource;
    try
      if not Found then Address := ResolveRequest(Spec, Ref);
    finally
      SourcePhaseRequest := False;
    end;
    if Found then
    begin
      if Preloads or FromSource then
        Loaded := (not RequestsUnloaded(M) or LinkRequests(M)) and (FromSource or LoadGraphOf(M))
      else Loaded := LoadRest(M);
    end
    else if Preloads then Loaded := LoadGraph(Address, M)
    else if FromSource then
    begin
      if NativeModuleHasNoSource(Address) then
        Loaded := ThrowError('SyntaxError', 'Module source is not available for "' + RequestSpecifier(Spec) + '"')
      else Loaded := LoadModule(Address, M);
    end
    else Loaded := LoadAndLink(Address, M);
    if not Loaded and LoadWaits and not FromSource then LoadBesideWaits(M);
  finally
    Waits := EndAttempt(A);
  end;
  if not Loaded and Waits then
  begin
    if M <> nil then SetImportModule(Rec, M);
    WaitForSource(Rec);
    Exit;
  end;
  if not Loaded then
  begin
    RejectImport(Rec);
    Exit;
  end;
  if Preloads then
  begin
    SettleImport(Rec, True, VUndefined);
    Exit;
  end;
  if FromSource then
  begin
    { GetModuleSource(): the module's source object, the same one each time; a SyntaxError for a module that has
      none }
    if HasModuleSource(M) then
    begin
      PushRoot(ModuleSourceOf(M));
      SettleImport(Rec, True, RootAt(TempTop - 1));
      PopRoots(1);
    end
    else
    begin
      ThrowError('SyntaxError', 'Module source is not available for "' + RequestSpecifier(Spec) + '"');
      R := Pending;
      Pending := VUndefined;
      SettleImport(Rec, False, R);
    end;
    Exit;
  end;
  SetImportModule(Rec, M);
  if not ImportHas(Rec, IMPORT_DEFER) then
  begin
    ThenImport(EvaluateModule(M), ImportFulfilledFn, Rec);
    Exit;
  end;
  { import.defer(): only the asynchronous modules of its graph evaluated now }
  G := AsyncDepsOf(M);
  try
    if G.Items.Count = 0 then begin ImportFulfilled(Rec); Exit; end;
    SetImportField(Rec, IMPORT_DEPS_LEFT, MkInt(G.Items.Count));
    for J := 0 to G.Items.Count - 1 do ThenImport(EvaluateModule(G.Items[J]), ImportDepFulfilledFn, Rec);
  finally
    G.Free;
  end;
end;

{ the job of an import(), a PreloadModule or a waiting entry }
function ImportJob(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  ContinueImport(PushImportRecord);
  PopRoots(1);
  Res := VUndefined;
  Result := True;
end;

function ImportsWaiting: Boolean;
begin
  Result := not ChainIsEmpty(WaitingImports);
end;

procedure DiscardWaitingImports;
begin
  WaitingImports := VUndefined;
end;

function ImportMark: Int64;
begin
  Result := ImportsMade;
end;

{ the value at At written at Into, which moves on to the next place }
procedure MoveValue(const At: TChainPos; var Into: TChainPos);
begin
  ChainPut(Into, ChainAt(At));
  ChainNext(Into);
end;

{ (the list holds two values for each import: nothing below allocates, so the places in it stay good) }
procedure DiscardWaitingImportsFrom(Mark: Int64);
var Kept: Integer; From, Into: TChainPos; Rec: PValueArray; Keep, More: Boolean;
begin
  if not ChainFirst(WaitingImports, From) then Exit;
  Into := From;
  Kept := 0;
  repeat
    Rec := PValueArray(PtrOf(ObjOf(ChainAt(From))^.Aux1));
    Keep := NumOf(Rec^.Data[IMPORT_NUMBER]) < Mark;
    if Keep then MoveValue(From, Into);
    ChainNext(From);
    if Keep then
    begin
      MoveValue(From, Into);
      Inc(Kept, 2);
    end;
    More := ChainNext(From);
  until not More;
  ChainTruncate(WaitingImports, Kept);
end;

function EndEntryWait: Boolean;
var I, Rec: Integer; M: TModRec; SavedLast, More: Boolean; At, Into: TChainPos;
begin
  Result := False;
  if not EntryEvaluationPending or not ChainFirst(WaitingImports, At) then Exit;
  Rec := TempTop;
  PushRoot(VUndefined);
  repeat
    Into := At;
    TempRoots[Rec] := ObjOf(ChainAt(At))^.Aux1;
    Result := ImportHas(Rec, IMPORT_ENTRY) and (ImportField(Rec, IMPORT_PROMISE) = EntryEvalPromise);
    ChainNext(At);
    More := ChainNext(At);
  until Result or not More;
  if Result then
  begin
    { the entry's two values leave the list, and those after it move up }
    while More do
    begin
      MoveValue(At, Into);
      More := ChainNext(At);
    end;
    for I := 1 to 2 do ChainDropLast(WaitingImports);
    M := Mods[IntOf(ImportField(Rec, IMPORT_MODULE))];
    SavedLast := LastAttempt;
    LastAttempt := True;
    try
      { the module that never came is where this one fails (SourceComesLater) }
      if LoadRest(M) then ThrowTypeError('await: Promise did not settle');
    finally
      LastAttempt := SavedLast;
    end;
    DropImportModule(Rec);
  end;
  PopRoots(1);
end;

{ ResumeWaitingImports starts a new list and leaves this one as it was }
function WaitingImportList: TValue;
begin
  { a chain of its own even while nothing waits, so that an import that waits later joins this one }
  if WaitingImports = VUndefined then WaitingImports := EmptyChain;
  Result := WaitingImports;
end;

procedure PutBackWaitingImports(List: TValue);
begin
  WaitingImports := List;
end;

procedure ResumeWaitingImports;
var At: TChainPos; Job, Context: TValue; More: Boolean;
begin
  if not ChainFirst(WaitingImports, At) then Exit;
  DiscardWaitingImports;
  { the list is left as it was (WaitingImportList), so it is walked, not taken from. A collection moves the segment the
    walk is at: it is read back from its root after each job }
  PushRoot(MkPtr(At.Seg));
  repeat
    Job := ChainAt(At);
    ChainNext(At);
    Context := ChainAt(At);
    More := ChainNext(At);
    TempRoots[TempTop - 1] := MkPtr(At.Seg);
    EnqueueCallbackIn(Job, Context);
    At.Seg := PValueArray(PtrOf(RootAt(TempTop - 1)));
  until not More;
  PopRoots(1);
end;

{ 13.3.10.1 EvaluateImportCall from ToString(specifier) on, in phase Ph, or a PreloadModule: errors reject the promise }
function StartImport(const Referrer: UnicodeString; ModuleId: Integer; Spec, Opts: TValue; Ph: Integer;
  Preloads: Boolean; var Res: TValue): Boolean;
var P, S, W, Keys, V, F: TValue; I, N, Flags, Rec: Integer; R: PValueArray; AType, Key, Frames: UnicodeString;
  Mark: UnicodeChar;
  function Reject: Boolean;
  begin
    V := Pending;
    Pending := VUndefined;
    RejectPendingPromise(RootAt(TempTop - 1), V);
    Res := RootAt(TempTop - 1);
    PopRoots(1);
    Result := True;
  end;
begin
  PushRoot(Opts);
  PushRoot(Spec);
  FinishSupersede;
  P := NewPendingPromise;
  Spec := RootAt(TempTop - 1); Opts := RootAt(TempTop - 2);
  PopRoots(2);
  PushRoot(P);
  PushRoot(Opts);
  if not ToStringV(Spec, S) then begin PopRoots(1); Exit(Reject); end;
  Opts := RootAt(TempTop - 1);
  PopRoots(1);
  PushRoot(S);
  AType := '';
  if Opts <> VUndefined then
  begin
    if not IsObject(Opts) then begin ThrowTypeError('The second argument of import() must be an object'); PopRoots(1); Exit(Reject); end;
    if not GetV(Opts, AtomOf('with'), W) then begin PopRoots(1); Exit(Reject); end;
    if W <> VUndefined then
    begin
      if not IsObject(W) then begin ThrowTypeError('The ''with'' option of import() must be an object'); PopRoots(1); Exit(Reject); end;
      PushRoot(W);
      if not OwnKeys(ObjOf(W), True, Keys) then begin PopRoots(2); Exit(Reject); end;
      PushRoot(Keys);
      N := ArrayLen(ObjOf(Keys));
      for I := 0 to N - 1 do
      begin
        if not GetV(RootAt(TempTop - 2), StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]), V) then begin PopRoots(3); Exit(Reject); end;
        if not IsString(V) then begin ThrowTypeError('import() attribute values must be strings'); PopRoots(3); Exit(Reject); end;
        Key := StrToUnicode(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]));
        if Key = 'type' then AType := StrToUnicode(StrOf(V));
      end;
      { AllImportAttributesSupported: the host supports only type }
      for I := 0 to N - 1 do
        if StrToUnicode(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I])) <> 'type' then
        begin
          ThrowError('SyntaxError', 'Unsupported import attribute ''' +
            StrToUnicode(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I])) + '''');
          PopRoots(3);
          Exit(Reject);
        end;
      PopRoots(2);
    end;
  end;
  { import.source(): the host's source module gives its source object; GetModuleSource of a Source Text Module
    Record throws (it has no source representation) }
  if (Ph = IMPORT_PHASE_SOURCE) and (StrToUnicode(StrOf(RootAt(TempTop - 1))) = HostSourceSpecifier) then
  begin
    PopRoots(1);
    ResolvePendingPromise(RootAt(TempTop - 1), ModuleSourceOf(nil));
    Res := RootAt(TempTop - 1);
    PopRoots(1);
    Exit(True);
  end;
  { an import attribute type the host has no module for: a TypeError, whatever the phase }
  if (AType <> '') and (AType <> 'json') and (AType <> 'text') and (AType <> 'bytes') then
  begin
    ThrowTypeError('Unsupported module type ''' + AType + '''');
    PopRoots(1);
    Exit(Reject);
  end;
  { import.source() of a JavaScript module: loaded in the job, its GetModuleSource is a SyntaxError unless the
    host gives JavaScript modules sources (HasModuleSource), as for a typed module }
  if (Ph = IMPORT_PHASE_SOURCE) and (AType <> '') then
  begin
    ThrowError('SyntaxError', 'Module source is not available for "' + StrToUnicode(StrOf(RootAt(TempTop - 1))) + '"');
    PopRoots(1);
    Exit(Reject);
  end;
  { the loading runs as a job: import() never evaluates synchronously. The record keeps the request as a static
    import's is kept, its specifier and its type apart (ModuleRequestKey). The key is as long as the script's
    specifier: reserved, a refusal rejecting the import as any other error }
  if not StrFromUnicodeChecked(ModuleRequestKey(StrToUnicode(StrOf(RootAt(TempTop - 1))), AType), S) then
  begin
    PopRoots(1);
    Exit(Reject);
  end;
  PopRoots(1);
  PushRoot(S);
  Flags := 0;
  if Ph = IMPORT_PHASE_DEFER then Flags := Flags or IMPORT_DEFER;
  if Ph = IMPORT_PHASE_SOURCE then Flags := Flags or IMPORT_SOURCE;
  { a specifier computed at run time, for the host's read policy (Goccia.VM ImportComputed) }
  if ImportComputed then Flags := Flags or IMPORT_COMPUTED;
  if Preloads then Flags := Flags or IMPORT_PRELOADS;
  R := NewValueArray(IMPORT_FIELDS);
  R^.Len := IMPORT_FIELDS;
  Rec := TempTop;
  PushRoot(MkPtr(R));
  SetImportField(Rec, IMPORT_PROMISE, RootAt(Rec - 2));
  SetImportField(Rec, IMPORT_SPECIFIER, RootAt(Rec - 1));
  SetImportField(Rec, IMPORT_FLAGS, MkInt(Flags));
  SetImportField(Rec, IMPORT_NUMBER, MkNumber(ImportsMade));
  Inc(ImportsMade);
  { a ShadowRealm's importValue (#0 first) and code made from a string (#1 first, Goccia.VM XImport): its caller's
    base, found now, by the caller's module record or Script (ModuleId), loaded by the engine's rules: the caller may
    be a host's module that only called the script's code. What a string's code in a host-owned module imports is
    host-owned as well (HostOwned), which keeps its source out of a script's errors; what importValue imports is not }
  if (Referrer <> '') and (Referrer[1] <= #1) then
  begin
    Mark := #0;
    if (Referrer[1] = #1) and (ModuleId > 0) and (ModuleId <= Mods.Count) and IsHostOwnedModule(Mods[ModuleId - 1]) then
      Mark := #1;
    F := StrFromUnicode(Mark + ImportReferrerBase(Copy(Referrer, 2, MaxInt), ModuleId));
  end
  else if ((ModuleId > 0) and (ModuleId <= Mods.Count)) or (ScriptBaseOf(ModuleId) <> '') then F := MkInt(ModuleId)
  else F := StrFromUnicode(Referrer);
  SetImportField(Rec, IMPORT_REFERRER, F);
  Frames := StackFramesNow;
  if Frames <> '' then
  begin
    F := StrFromUnicode(Frames);
    SetImportField(Rec, IMPORT_STACK, F);
  end;
  F := NewDataNative(ImportJob, 0, RootAt(Rec));
  PopRoots(1);
  EnqueueCallback(F);
  PopRoots(1);
  Res := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

{ ImportHook }
function DoImport(const Referrer: UnicodeString; ModuleId: Integer; Spec, Opts: TValue; var Res: TValue): Boolean;
var Ph: Integer;
begin
  { the phase read before ToString(specifier) can run code with an import() of its own }
  Ph := ImportPhase;
  ImportPhase := 0;
  Result := StartImport(Referrer, ModuleId, Spec, Opts, Ph, False, Res);
end;

function PreloadModule(const Specifier: UnicodeString): TValue;
var Computed: Boolean;
begin
  Result := VUndefined;
  { the host's own specifier, whatever import() of a script is being evaluated around this }
  Computed := ImportComputed;
  ImportComputed := False;
  { (an error rejects the promise, so that this never fails) }
  StartImport('', 0, StrFromUnicode(Specifier), VUndefined, 0, True, Result);
  ImportComputed := Computed;
end;

{ 13.3.12.1 import.meta: an object with a null prototype, made once per module }
function DoImportMeta(ModuleId: Integer; var Res: TValue): Boolean;
var M: TModRec;
begin
  if (ModuleId < 1) or (ModuleId > Mods.Count) then Exit(ThrowError('SyntaxError', 'import.meta outside a module'));
  M := Mods[ModuleId - 1];
  Res := GetRoot(M, rMeta);
  if not IsObject(Res) then
  begin
    Res := MkPtr(NewPlainObject(VNull, 4));
    SetRoot(M, rMeta, Res);
    if Assigned(ImportMetaInitHook) then
    begin
      if not ImportMetaInitHook(Res, M.Address.ReferrerPath, ModuleId) then
      begin
        { not kept half filled: the next read makes it again }
        SetRoot(M, rMeta, VUndefined);
        Exit(False);
      end;
      Res := GetRoot(M, rMeta);
    end;
  end;
  Result := True;
end;

{ 28.1.1.1 AbstractModuleSource(): always a TypeError (it is abstract) }
function AMS_Ctor(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := ThrowTypeError('AbstractModuleSource is an abstract class and cannot be constructed');
end;

{ 28.1.3.2 get %AbstractModuleSource%.prototype [ @@toStringTag ]: the [[ModuleSourceClassName]] of a module
  source, else undefined. A module source is told by its own mark (JSModSourceKey), never by one it inherits: an
  object that only inherits from a source is not one, and a lookup along the prototype chain would hand the key to a
  Proxy's get trap there, which could then add the mark to any object or delete it from a source }
function AMS_ToStringTag(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if IsObject(Args[0]) and (JSModSourceKey <> nil) and (ObjOf(Args[0])^.OKind <> okProxy) and
    (GetOwnSlot(ObjOf(Args[0]), JSModSourceKey) >= 0) then
    Res := StrFromUnicode('ModuleSource')
  else Res := VUndefined;
  Result := True;
end;

function AbstractModuleSourceIntrinsic: TValue;
var Base: Integer;
begin
  if IsObject(AMSCtor) then Exit(AMSCtor);
  Base := TempTop;
  PushRoot(NewNativeFunction(AMS_Ctor, 'AbstractModuleSource', 0));
  ObjOf(RootAt(Base))^.OFlags := ObjOf(RootAt(Base))^.OFlags or 32;   { a constructor }
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 4)));
  DefineOwn(RootAt(Base), AtomPrototype, RootAt(Base + 1), 0);
  DefineOwn(RootAt(Base + 1), AtomConstructor, RootAt(Base), pfHidden);
  DefineNativeGetterKey(RootAt(Base + 1), SymKey(SymToStringTagW), 'get [Symbol.toStringTag]', AMS_ToStringTag);
  AMSCtor := RootAt(Base);
  Result := RootAt(Base);
  PopRoots(2);
end;

{ ESM Phase Imports (tc39/proposal-esm-phase-imports, spec.emu at 20189c7b), sec-modulesource: ModuleSource()
  throws a TypeError, called or constructed }
function MS_Ctor(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Result := ThrowTypeError('ModuleSource cannot be called or constructed: import source makes module sources');
end;

{ the realm's %ModuleSource% and %ModuleSource.prototype%, which every source text module's source object in the
  realm inherits from (ESM Phase Imports, sec-module-source-object and
  sec-properties-of-the-%modulesource%-prototype-object): the function is no global. The proposal's text gives it no
  [[Prototype]] or length of its own, so it has ECMA-262's for a built-in (clause 18,
  sec-ecmascript-standard-built-in-objects): %Function.prototype%, and 0 from "ModuleSource ( )". Its README calls
  ModuleSource a class "extending AbstractModuleSource", which would make the [[Prototype]] %AbstractModuleSource%;
  the text does not say so. Its prototype property is fixed, as on %AbstractModuleSource% and every ECMA-262
  constructor with one }
procedure MakeModuleSourceIntrinsic;
var Base: Integer; P: TValue;
begin
  Base := TempTop;
  PushRoot(AbstractModuleSourceIntrinsic);
  GetV(RootAt(Base), AtomPrototype, P);
  PushRoot(P);
  PushRoot(NewNativeFunction(MS_Ctor, 'ModuleSource', 0));
  ObjOf(RootAt(Base + 2))^.OFlags := ObjOf(RootAt(Base + 2))^.OFlags or 32;   { a constructor }
  PushRoot(MkPtr(NewPlainObject(RootAt(Base + 1), 4)));
  DefineOwn(RootAt(Base + 2), AtomPrototype, RootAt(Base + 3), 0);
  DefineOwn(RootAt(Base + 3), AtomConstructor, RootAt(Base + 2), pfHidden);
  JSModSourceProto := RootAt(Base + 3);
  PopRoots(4);
end;

{ M's source object in the realm: a source text module's own, an instance of %ModuleSource%; else the host's source
  module's, an object whose prototype inherits from %AbstractModuleSource%.prototype (a WebAssembly.Module, say, in a
  host that has those) }
function ModuleSourceOf(M: TModRec): TValue;
var C, P: TValue; E: PValueArray;
begin
  if (M <> nil) and (M.Address.Path <> HostSourceSpecifier) then
  begin
    { a source text module's own source object, made once }
    E := ObjOf(JSModSources)^.Elements;
    if (E <> nil) and (E^.Len > M.Id) and IsObject(E^.Data[M.Id]) then Exit(E^.Data[M.Id]);
    if not IsObject(JSModSourceProto) then MakeModuleSourceIntrinsic;
    PushRoot(MkPtr(NewPlainObject(JSModSourceProto, 2)));
    DefineOwn(RootAt(TempTop - 1), JSModSourceKey, VTrue, pfHidden);
    while (ObjOf(JSModSources)^.Elements = nil) or (ObjOf(JSModSources)^.Elements^.Len <= M.Id) do
      ArrayPush(ObjOf(JSModSources), VUndefined);
    ValueArrayStore(ObjOf(JSModSources)^.Elements, M.Id, RootAt(TempTop - 1));
    Result := RootAt(TempTop - 1);
    PopRoots(1);
    Exit;
  end;
  if IsObject(HostModSource) then Exit(HostModSource);
  C := AbstractModuleSourceIntrinsic;
  PushRoot(C);
  GetV(RootAt(TempTop - 1), AtomPrototype, P);
  PushRoot(MkPtr(NewPlainObject(P, 4)));
  HostModSource := MkPtr(NewPlainObject(RootAt(TempTop - 1), 4));
  DefineOwn(HostModSource, JSModSourceKey, VTrue, pfHidden);
  PopRoots(2);
  Result := HostModSource;
end;

function ModuleTemplateAt(I: Integer; out Path: UnicodeString; out T: PFuncTemplate; out Hash: QWord): Boolean;
begin
  Path := '';
  T := nil;
  Hash := 0;
  if (Mods = nil) or (I < 0) or (I >= Mods.Count) then Exit(False);
  Path := Mods[I].Address.Path;
  T := Mods[I].Tpl;
  Hash := Mods[I].Hash;
  Result := True;
end;

function LoadModuleTemplate(const Path: UnicodeString; out T: PFuncTemplate; out Hash: QWord): Boolean;
var M: TModRec; Address: TModuleAddress; IsHostKey: THostModuleKeyHook;
begin
  T := nil;
  Hash := 0;
  { The snapshot stores a resolved address. Check the registry without applying import maps again. }
  IsHostKey := HostModuleKey;
  if (Path <> ProvidedPath) and Assigned(IsHostKey) and IsHostKey(Path) then
  begin
    Address := Default(TModuleAddress);
    Address.Path := Path;
    Address.VirtualKey := True;
  end
  else Address := HostFileAddress(Path);
  Result := LoadModule(Address, M);
  if Result then
  begin
    T := M.Tpl;
    Hash := M.Hash;
  end;
end;

function ModuleCount: Integer;
begin
  if Mods = nil then Result := 0 else Result := Mods.Count;
end;

function ModuleEvaluationStartMark: Int64;
begin
  Result := EvalStarts;
end;

function CodeReadsImportMeta(T: PFuncTemplate): Boolean;
var I: Integer;
begin
  Result := T^.Lazy <> nil;
  if Result then Exit;
  for I := 0 to T^.CodeLen - 1 do
    if InsOp(T^.Code[I]) = opImportMeta then Exit(True);
end;

{ whether a function T's code made, or one inside it, can still read import.meta once its module's top level is gone:
  compiled code with an opImportMeta (a word of inline data that looks like one counts too), or a function not compiled
  yet whose source has "meta" in it or is not at hand. Answering True keeps the module's import.meta object. }
function NestedMayReadImportMeta(T: PFuncTemplate): Boolean;
var I: Integer; C: PFuncTemplate; Stub: PLazyStub; R: TLazyRec;
begin
  Result := False;
  if T = nil then Exit;
  for I := 0 to High(T^.Children) do
  begin
    C := T^.Children[I];
    if C = nil then Continue;
    if C^.Lazy <> nil then
    begin
      Stub := PLazyStub(C^.Lazy);
      if (Stub^.Src = nil) or (Stub^.Id < 0) or (Stub^.Id > High(Stub^.Src.Recs)) then Exit(True);
      R := Stub^.Src.Recs[Stub^.Id];
      if Pos('meta', Copy(Stub^.Src.Text, R.Start + 1, R.Stop - R.Start)) > 0 then Exit(True);
      Continue;
    end;
    { a class's field initializer is the constructor's FieldInit and a child of the constructor's parent too (the
      compiler makes its closure there), so it is visited once, among the children: following FieldInit as well
      would visit each nesting level twice }
    if CodeReadsImportMeta(C) or NestedMayReadImportMeta(C) then Exit(True);
  end;
end;

{ ModRoots as long as every record's roots, so that SetRoot asks for no memory }
procedure ReachAllRoots;
var M: TModRec;
begin
  if Mods.Count = 0 then Exit;
  M := Mods[Mods.Count - 1];
  if not RootInReach(M, RS - 1) then SetRoot(M, RS - 1, VUndefined);
end;

{ what a superseded record held that evaluated, or that is not linked and needed no longer (ReleaseReplaced): it never
  runs again. One an abort ended returns its error (InnerModuleEvaluation), and a cycle member that finished before its
  root went defers to that root. So its environment, its generator, its namespaces and its promise go, and what nothing
  else references, such as the values it exported, is collected. A namespace, a deferred namespace or a closure taken
  from it keeps the cells it reads; the error stays while a deferred namespace may still read it (KeepError), and
  import.meta while a function of the module may and expects the same object (KeepMeta: NestedMayReadImportMeta). It
  asks for no memory once ReachAllRoots has }
procedure ReleaseEvaluated(M: TModRec; KeepError, KeepMeta: Boolean);
begin
  M.Released := True;
  if not KeepError then SetRoot(M, rError, VUndefined);
  SetRoot(M, rTable, VUndefined);
  SetRoot(M, rGen, VUndefined);
  SetRoot(M, rNS, VUndefined);
  SetRoot(M, rDNS, VUndefined);
  SetRoot(M, rCap, VUndefined);
  SetRoot(M, rBody, VUndefined);
  if not KeepMeta then SetRoot(M, rMeta, VUndefined);
end;

{ the entries of earlier runs that have ended let go of what they held when nothing but their own run ever asked for
  them. One that was imported stays as it is: what linked with it, or waits to, reads its cells. One that still waited
  when a later run took its address is looked at again at each run after it }
procedure ReleaseEarlierEntries;
var M: TModRec; KeepMeta: Boolean;
begin
  if Mods = nil then Exit;
  ReachAllRoots;
  for M in Mods do
    if M.OfRun and not M.Found and M.Superseded and (M.Status = msEvaluated) then
    begin
      KeepMeta := NestedMayReadImportMeta(M.Tpl);
      M.OfRun := False;
      ReleaseEvaluated(M, False, KeepMeta);
    end;
end;

{ by record, whether a deferred namespace may still be held and read, and its evaluation then rejects with the error: the
  namespace is the record's own, or that of a member of its cycle, whose evaluation is the root's }
function DeferredErrors: TArray<Boolean>;
var M: TModRec;
begin
  Result := nil;
  SetLength(Result, Mods.Count);
  for M in Mods do
    if RootInReach(M, rDNS) and IsObject(GetRoot(M, rDNS)) then
    begin
      Result[M.Id] := True;
      if M.CycleRoot <> nil then Result[M.CycleRoot.Id] := True;
    end;
end;

{ the records Which says let go of what they held (ReleaseEvaluated): all of them, or none when the system has no memory
  for it. What one still keeps depends on the others, and so has to be known before the first goes }
procedure ReleaseAllOf(const Which: TArray<Boolean>);
var I: Integer; KeepError, KeepMeta: TArray<Boolean>;
begin
  KeepError := DeferredErrors;
  KeepMeta := nil;
  SetLength(KeepMeta, Mods.Count);
  for I := 0 to Mods.Count - 1 do
    if Which[I] then KeepMeta[I] := NestedMayReadImportMeta(Mods[I].Tpl);
  ReachAllRoots;
  for I := 0 to Mods.Count - 1 do
    if Which[I] then ReleaseEvaluated(Mods[I], KeepError[I], KeepMeta[I]);
end;

{ the records that newer files superseded let go of what they held once nothing needs them, so that a program that loads
  a changed file again and again does not keep each version (ADR 0139). A record is needed while an import that found it
  has not settled (Holds) or its requests are loading, and while a record that is itself needed, or was not superseded
  so, has it among its requests: that one's namespace may be made later, and an export passed on is looked up in the
  module it comes from. What a script holds, a namespace or a function say, keeps the cells it reads by itself
  (ReleaseEvaluated). The imports of a Script that ran, and an earlier run's entry that did not link, go likewise; an
  entry that evaluated is ReleaseEarlierEntries' }
procedure ReleaseReplaced;

  function Replaced(M: TModRec): Boolean;
  begin
    case M.Status of
      msNew: Result := M.Superseded and (M.RequestsState <> 1);
      msEvaluated:
        Result := M.Superseded and ((M.HasModified and not M.EarlierEntry) or (M.Address.ScriptOrigin <> ''));
    else
      Result := False;
    end;
  end;

var M, D: TModRec; Needed: TList<TModRec>; IsNeeded, Goes: TArray<Boolean>; I: Integer;
begin
  IsNeeded := nil;
  SetLength(IsNeeded, Mods.Count);
  Needed := TList<TModRec>.Create;
  try
    for M in Mods do
      if not M.Released and ((M.Holds > 0) or not Replaced(M)) then
      begin
        IsNeeded[M.Id] := True;
        Needed.Add(M);
      end;
    I := 0;
    while I < Needed.Count do
    begin
      for D in Needed[I].Deps do
        if (D <> nil) and not IsNeeded[D.Id] then
        begin
          IsNeeded[D.Id] := True;
          Needed.Add(D);
        end;
      Inc(I);
    end;
  finally
    Needed.Free;
  end;
  Goes := nil;
  SetLength(Goes, Mods.Count);
  for M in Mods do Goes[M.Id] := not M.Released and not IsNeeded[M.Id];
  ReleaseAllOf(Goes);
end;

{ the records that SupersedeCut marked are superseded, with those that go with them, and let go of what all of them held.
  The marks stay until all of it is done: when the system has no memory for it, FinishSupersede goes on from them }
procedure SupersedeWithThem;
var I: Integer; M, D: TModRec; Changed: Boolean; Goes: TArray<Boolean>;

  procedure Take(R: TModRec);
  begin
    R.Cut := True;
    Supersede(R);
    Changed := True;
  end;

begin
  { what the caller marked, and what follows from it until neither rule adds a record: a record only loaded (a
    source phase import's) or linked and never started ran nothing, so it stays, and with it the identity of its
    source, unless a record it links went; a cycle member that finished but waits on a cycle root that went (an async
    cycle the abort left) goes too.
    A root superseded before, by a file that changed (ADR 0139), keeps its members. }
  for I := 0 to Mods.Count - 1 do
    if Mods[I].Cut then Supersede(Mods[I]);
  repeat
    Changed := False;
    for I := 0 to Mods.Count - 1 do
    begin
      M := Mods[I];
      if M.Superseded then Continue;
      if (M.CycleRoot <> nil) and M.CycleRoot.Cut then Take(M)
      else if M.Status in [msNew, msLinked] then
        { a record this recovery superseded: one an ordinary reload superseded before (a changed file) is not the
          abort's. An older record counts too: the aborted run may have linked its requests anew (a source phase
          import that failed earlier for a missing dependency) }
        for D in M.Deps do
          if (D <> nil) and D.Cut then
          begin
            Take(M);
            Break;
          end;
    end;
  until not Changed;
  { an evaluated record lets go of what it held, but for an error that is still read (DeferredErrors). One that never
    started keeps all of it: a deferred namespace may still start it }
  Goes := nil;
  SetLength(Goes, Mods.Count);
  for I := 0 to Mods.Count - 1 do Goes[I] := Mods[I].Cut and (Mods[I].Status = msEvaluated);
  ReleaseAllOf(Goes);
  for I := 0 to Mods.Count - 1 do Mods[I].Cut := False;
end;

{ M goes, as an abort cut it short: SupersedeWithThem supersedes it. An earlier run's entry had gone already, but goes
  only now for its importers, which kept it }
procedure SupersedeCut(M: TModRec);
begin
  M.EarlierEntry := False;
  M.Cut := True;
end;

{ whether SupersedeCut marked a record that SupersedeWithThem has not come to its end with }
function AnyCut: Boolean;
var M: TModRec;
begin
  for M in Mods do
    if M.Cut then Exit(True);
  Result := False;
end;

{ (ReactionStopped) the record whose evaluation the job was to go on with, if any }
procedure MarkStopped(Target: TValue);
var I: Integer; M: TModRec;
begin
  if (Mods = nil) or not IsObject(Target) then Exit;
  if (ObjOf(Target)^.OKind = okNative) and ((ObjOf(Target)^.Native = @AsyncFulfilledFn) or
    (ObjOf(Target)^.Native = @AsyncRejectedFn)) then
  begin
    Mods[ObjOf(Target)^.Pad and MAX_NATIVE_DATA].Stopped := True;
    Exit;
  end;
  if ObjOf(Target)^.OKind <> okAsyncGen then Exit;
  for I := 0 to Mods.Count - 1 do
  begin
    M := Mods[I];
    if (M.Status = msEvaluatingAsync) and RootInReach(M, rGen) and (GetRoot(M, rGen) = Target) then
    begin
      M.Stopped := True;
      Exit;
    end;
  end;
end;

{ whether M's evaluation has a promise that nothing settled }
function CapPending(M: TModRec): Boolean;
var V: TValue;
begin
  Result := RootInReach(M, rCap) and HasCap(M) and (PromiseStatus(GetRoot(M, rCap), V) = 0);
end;

procedure SupersedeStopped(EvalMark: Int64);
var I, Next: Integer; M: TModRec; L: TRecordSet;

  { the records that wait for those of L from Next on }
  procedure AddWaiting;
  var J: Integer; Waited: TModRec;
  begin
    while Next < L.Items.Count do
    begin
      Waited := L.Items[Next];
      for J := 0 to High(Waited.AsyncParents) do L.Add(Waited.AsyncParents[J]);
      Inc(Next);
    end;
  end;

begin
  L := TRecordSet.Create;
  try
    for I := 0 to Mods.Count - 1 do
    begin
      M := Mods[I];
      { (evaluated with its promise pending: the exception came in between) }
      if M.Stopped or ((M.Status = msEvaluating) and (M.EvalStart > EvalMark)) or
        ((M.Status = msEvaluated) and CapPending(M)) then L.Add(M);
    end;
    if L.Items.Count = 0 then
    begin
      { a clean-up that was refused memory had marked all of its records: it goes on from there }
      if AnyCut then SupersedeWithThem;
      Exit;
    end;
    Next := 0;
    AddWaiting;
    { an async cycle goes as a whole }
    for I := 0 to Mods.Count - 1 do
    begin
      M := Mods[I];
      if (M.Status = msEvaluatingAsync) and (M.CycleRoot <> nil) and L.Contains(M.CycleRoot) then L.Add(M);
    end;
    AddWaiting;
    { all that asks for memory has to come before the first record changes: what makes one of L shows in the record, and
      the rest would be left waiting for it }
    ReachAllRoots;
    { what a deferred namespace that is still held throws from now on }
    PushRoot(MakeError(ErrorProto, SErrorModuleEvaluationStopped));
    for I := 0 to L.Items.Count - 1 do
    begin
      M := L.Items[I];
      M.Stopped := False;
      { one that ended before }
      if not (M.Status in [msEvaluating, msEvaluatingAsync]) and not CapPending(M) then Continue;
      { as AsyncModuleExecutionRejected leaves it: a module it waited for passes it over }
      M.Status := msEvaluated;
      M.AsyncOrder := -1;
      SetEvalError(M, RootAt(TempTop - 1));
      { an await of its body may still be queued, or be settled later }
      if M.Info.HasTLA and IsObject(GetRoot(M, rGen)) then SetKindFlags(ObjOf(GetRoot(M, rGen)), GEN_DONE);
      if CapPending(M) then CutPromiseShort(GetRoot(M, rCap));
      if not M.Superseded or M.EarlierEntry then SupersedeCut(M);
    end;
    PopRoots(1);
    SupersedeWithThem;
  finally
    L.Free;
  end;
end;

procedure SupersedeAborted(RecordMark: Integer; EvalMark: Int64);
var I: Integer; M: TModRec;
begin
  SupersedeStopped(EvalMark);
  if RecordMark < 0 then RecordMark := 0;
  if RecordMark > Mods.Count then RecordMark := Mods.Count;
  for I := 0 to Mods.Count - 1 do
  begin
    M := Mods[I];
    if M.Superseded and not M.EarlierEntry then Continue;
    { what the aborted work made: msLinked is linked but never started (an import.defer namespace nobody read), so it
      stays as a loaded one does }
    if I >= RecordMark then
    begin
      if M.Errored or not (M.Status in [msNew, msLinked, msEvaluated]) or ((M.Status = msNew) and (M.RequestsState = 1))
      then SupersedeCut(M);
    end
    { an earlier run's record: a link the aborted work left halfway (no finished operation leaves these states), or an
      evaluation it started (a deferred namespace's, a record an earlier run linked) that did not finish, which the
      abort ended with its error or left waiting. One an earlier run left waiting is not this abort's. }
    else if (M.Status = msLinking) or ((M.Status = msNew) and (M.RequestsState = 1)) or ((M.EvalStart > EvalMark) and
      ((M.Status in [msEvaluating, msEvaluatingAsync]) or (M.Errored and (M.Status = msEvaluated)))) then
      SupersedeCut(M);
  end;
  SupersedeWithThem;
end;

procedure SupersedeCutShort;
var I: Integer; M: TModRec; Any: Boolean;
begin
  { a body with top-level await, whose promise stays pending, and the modules that wait for it. None of this asks for
    memory (InnerEval), so all of them are marked while the exception is held }
  for I := 0 to Mods.Count - 1 do
  begin
    M := Mods[I];
    if (M.Status = msEvaluatingAsync) and IsObject(GetRoot(M, rBody)) and PromiseCutShort(GetRoot(M, rBody)) then
      AsyncRejected(M, VUndefined);
  end;
  Any := AnyCut;
  for I := 0 to Mods.Count - 1 do
  begin
    M := Mods[I];
    Any := Any or (M.CutShort and (not M.Superseded or M.EarlierEntry));
  end;
  if not Any then Exit;
  ReachAllRoots;
  { what a deferred namespace that is still held throws from now on }
  PushRoot(MakeError(ErrorProto, SHostCallbackRaised));
  for I := 0 to Mods.Count - 1 do
  begin
    M := Mods[I];
    if not M.CutShort or (M.Superseded and not M.EarlierEntry) then Continue;
    SetRoot(M, rError, RootAt(TempTop - 1));
    SupersedeCut(M);
  end;
  PopRoots(1);
  SupersedeWithThem;
end;

{ a clean-up with these marks begins, which takes along what one before it left undone }
procedure BeginSupersede(Kind: TSupersedeKind; RecordMark: Integer; EvalMark: Int64);
begin
  if (SupersedeDue = []) or (RecordMark < SupersedeDueRecords) then SupersedeDueRecords := RecordMark;
  if (SupersedeDue = []) or (EvalMark < SupersedeDueEvals) then SupersedeDueEvals := EvalMark;
  Include(SupersedeDue, Kind);
end;

procedure FinishSupersede;
var Base: Integer;
begin
  if SupersedeDue = [] then Exit;
  Base := TempTop;
  try
    if Mods <> nil then
    begin
      if skCutShort in SupersedeDue then SupersedeCutShort;
      Exclude(SupersedeDue, skCutShort);
      if skAborted in SupersedeDue then SupersedeAborted(SupersedeDueRecords, SupersedeDueEvals)
      else if skStopped in SupersedeDue then SupersedeStopped(SupersedeDueEvals);
    end;
    SupersedeDue := [];
  finally
    PopRoots(TempTop - Base);
  end;
end;

{ the clean-up of Kind, or what the system has memory for of it: the rest stays due }
procedure SupersedeNow(Kind: TSupersedeKind; RecordMark: Integer; EvalMark: Int64);
begin
  if Mods = nil then Exit;
  BeginSupersede(Kind, RecordMark, EvalMark);
  try
    FinishSupersede;
  except
    on EOutOfMemory do;
  end;
end;

procedure SupersedeAbortedModules(RecordMark: Integer; EvalMark: Int64);
begin
  SupersedeNow(skAborted, RecordMark, EvalMark);
end;

procedure SupersedeStoppedModules(EvalMark: Int64);
begin
  SupersedeNow(skStopped, High(Integer), EvalMark);
end;

procedure SupersedeCutShortModules;
begin
  { the run may go on, and what it evaluates has not stopped }
  SupersedeNow(skCutShort, High(Integer), High(Int64));
end;

function ModuleSourcePathSince(const Path: UnicodeString; Mark: Integer): UnicodeString;
var M, Candidate: TModRec;
begin
  Result := '';
  M := FindModuleByPath(Path);
  { a frame names a host file by its real path (DiagnosticPathOf) }
  if (M = nil) and (Mods <> nil) then
    for Candidate in Mods do
      if (Candidate.Address.RealPath = Path) and (Candidate.DiagPath = Path) and
         (Candidate.Address.ModuleType = '') and (Candidate.Address.ScriptOrigin = '') and
         (Candidate.Realm = CurRealm) and not Candidate.Superseded then
      begin
        M := Candidate;
        Break;
      end;
  if (M = nil) or (M.Id < Mark) or M.HostOwned or M.Address.VirtualKey then Exit;
  { Use the stored load path for the frame. The diagnostic spelling may now name a different file. }
  if M.Address.RealPath <> '' then
  begin
    if (CanonicalHostPath(string(M.Address.RealPath)) = string(M.Address.RealPath)) and
       not SameFileAsHostModule(M.Address) then Result := M.Address.RealPath;
  end
  else if not SameFileAsHostModule(HostFileAddress(Path)) then Result := Path;
end;

procedure SetEntryModuleMark(Mark: Integer);
begin
  EntryModuleMark := Mark;
  EntryStarted := True;
  { the entry before it, which may have failed }
  EntryEvalPromise := VUndefined;
end;

function HasModuleSource(M: TModRec): Boolean;
begin
  { the host's source module, and with experimental JavaScript module sources every source text module except a host
    module that has none (a native or provided module, even once an evaluation request loaded it) }
  Result := Assigned(M) and ((M.Address.Path = HostSourceSpecifier) or
    (JSModuleSourcesOn and (M.Tpl <> nil) and not NativeModuleHasNoSource(M.Address)));
end;

procedure SetJSModuleSources(On: Boolean);
begin
  JSModuleSourcesOn := On;
end;

function JSModuleSourcesEnabled: Boolean;
begin
  Result := JSModuleSourcesOn;
end;

procedure ModulesDone;
var I: Integer;
begin
  FreeRecordTables;
  if Mods <> nil then
    for I := 0 to Mods.Count - 1 do Mods[I].Free;
  FreeAndNil(Mods);
  ScriptBases := nil;
  HeldReads := nil;
  HostLoads := 0;
  SupersedeDue := [];
  EntryStarted := False;
  SetHostModuleHook(nil);
  SetModuleCache(nil, nil);
end;

procedure InitModules;
begin
  NSDeferHook := @DeferEval;
  AddRoot(@AMSCtor); AddRoot(@HostModSource); AddRoot(@JSModSourceProto);
  RealmVals([@AMSCtor, @HostModSource, @JSModSourceProto]);
  { one per agent: a source object made before a ShadowRealm keeps its mark after the realm is made }
  if not RealmInit then JSModSourceKey := NewKeyAtom('%moduleSource', kfInternal or kfBuiltinSlot);
  { the module map and the pending dynamic imports belong to the agent's first realm }
  if RealmInit then Exit;
  Mods := TList<TModRec>.Create;
  AddRoot(@ModRoots);
  AddRoot(@EntryEvalPromise);
  EntryEvalPromise := VUndefined;
  AddRoot(@ResolveErrorV);
  ResolveErrorV := VUndefined;
  { a valid root before the allocation below (the slot is assigned here, at the engine's set-up) }
  LoadFailureTable := VUndefined;
  AddRoot(@LoadFailureTable);
  if not TableNewNative(nil, 0, LoadFailureTable) then LoadFailureTable := VUndefined;
  AddRoot(@JSModSources);
  JSModSources := MkPtr(NewArray(0, 0));
  WaitingImports := VUndefined;
  AddRoot(@WaitingImports);
  ModRoots := MkPtr(NewArray(0, 64));
  ImportsMade := 0;
  ImportHook := @DoImport;
  ImportMetaHook := @DoImportMeta;
  ModSlotNameHook := @ModSlotName;
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaModulesThreadvarCleanup;
begin
  ProvidedArtifactBytes := '';
  ModulesDone;
  ProvidedPath := '';
  ProvidedSrc := '';
  ProvidedName := '';
  SitePath := '';
  ProvidedArtifactPath := '';
  ProvidedArtifactRealPath := '';
  HostSourceDiagPath := '';
  HostSourceImportBase := '';
end;

initialization
  {$I Goccia.Modules.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaModulesThreadvarCleanup);
  HostExceptionLeaves := @SupersedeCutShortModules;
  ReactionStopped := @MarkStopped;
  InitCriticalSection(StoredArtifactsLock);
  StoredArtifacts := TDictionary<RawByteString, Byte>.Create(TSeededRawByteStringComparer.Create);
  StoredArtifactOrder := TQueue<RawByteString>.Create;

finalization
  StoredArtifactOrder.Free;
  StoredArtifacts.Free;
  DoneCriticalSection(StoredArtifactsLock);
end.
