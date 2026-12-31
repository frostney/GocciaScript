unit Goccia.Sandbox.Host;

{ Runs programs over a file system in memory, for any host (docs/sandbox-host.md): owns the file system, gives each
  program an engine of its own, nests the ones that runScript and the shell's goccia start, says how a run ended and
  what it changed.

  Everything happens on the calling thread, which can hold several engines (ADR 0387): a nested run is carried out
  inside the call of the engine that asked for it, and so are the host's callbacks for it. Values belong to their
  engine, so a nested run's completion value comes back as text (Goccia.Sandbox EncodeSandboxValue) that the caller
  decodes.

  What an engine may do is not decided here. The host configures each engine through OnConfigureEngine and formats a
  failed run's error through OnFormatFailure; a nested run starts with its caller's settings and capability set, so it
  never reaches more than its caller. }

{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

uses
  Classes,
  Math,
  SysUtils,

  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostEnvironment,
  Goccia.InstructionBudget,
  Goccia.Packages.Address,
  Goccia.Sandbox.Context,
  Goccia.SandboxHostInputs,
  Goccia.SandboxVirtualFileSystem,
  Goccia.UnicodeStringList,
  Goccia.VM;

const
  { Each nesting level holds an engine and maybe a file system, so the depth a script may ask for is a resource
    ceiling. }
  MAX_RUN_SCRIPT_DEPTH = 32;
  { What a caller keeps for itself of the time and the instructions it has left, so that it can report a nested run
    that spent the rest (ADR 0400): one part in so many, and at most so much. }
  CALLERS_PART_OF_TIME = 5;
  CALLERS_MOST_TIME_MS = 250;
  CALLERS_PART_OF_INSTRUCTIONS = 10;
  CALLERS_MOST_INSTRUCTIONS = 100000;

type
  TGocciaSandboxHost = class;

  { what OnConfigureEngine raises when a set-up step of the run's engine (TGocciaEngine.InjectModuleGlobals and the
    others) spent a limit (TGocciaEngine.SetupAborted, or the memory limit's first refusal left uncaught): the run ends
    as the same limit spent by its code ends it. Location, for the root run only, is the line that names the file that
    spent it, which a nested run's caller does not see (it names a host path) }
  EGocciaSandboxSetUpAbort = class(Exception)
  public
    Aborted: TGocciaAbort;
    Location: string;
  end;

  { One program's run: its context, entry and engine, the run that asked for it (nil for the root), and the console
    lines it printed. }
  TGocciaSandboxRun = class
  private
    FHost: TGocciaSandboxHost;
    FResolver: TObject;
    FPreviousClamp: TSandboxRootClampCallback;
    FOuterStop: IRunAbortSignal;
    FRandomRoot: IGocciaHostRandom;
    FText: string;
    FFromTemplate: Boolean;
    FConfigured: Boolean;
    { the program runs, or a callback after it: an exception is a host callback's }
    FRunning: Boolean;
    { while FRunning: the process had no memory for what the engine itself needed, which is no callback's exception }
    FOutOfMemory: Boolean;
    { how the run ended }
    FResult: TGocciaSandboxRunResult;
    FAuditFailed: Boolean;
    FHostFailed: Boolean;
    { of a nested run: when the time its caller gave it is over (a tick of GetTickMilliseconds, 0 none), the
      instructions that its caller gave it (nil no limit), how many of them the caller set aside, and its share of the
      memory limit. FCallersShare is the caller's own, when it got that for this run }
    FEndsBy: QWord;
    FAllowance: IGocciaInstructionBudget;
    FSetAside: Int64;
    FHeapShare, FCallersShare: THeapShare;
    { of a nested run: how far its script's clocks were ahead when it started, as its caller's are, and what its timers
      waited, in nanoseconds }
    FClockStart, FTimePassed: Int64;
    procedure TakeCallersLimits;
    procedure GiveBackLimits;
    procedure EndShares;
    procedure AuditRootClamp(const APath, ABase, ACanonicalPath: string);
    procedure TakeCallersSettings;
    procedure TakeHostsSettings;
    procedure Configure;
    procedure Perform;
    procedure PerformInterpreted;
    procedure Classify(const AResult: TGocciaRunResult);
    procedure EndOnAbort(const AKind: TGocciaAbort; const AErrorText: string);
    procedure EndAs(const AKind: TGocciaSandboxFailureKind; const AMessage: string);
    procedure Execute;
    procedure ExecuteNested;
    procedure MarkAttached;
  public
    Context: TGocciaSandboxContext;
    EntryPath: string;
    Source: TStringList;
    Engine: TGocciaEngine;
    Parent: TGocciaSandboxRun;
    { 0 for the root, else the nested runs under way with this one }
    Depth: Integer;
    { what the engine starts with; a nested run's are its caller's }
    Capabilities: TGocciaCapabilities;
    Output: TStringList;
    { the run's timeout in milliseconds (0 none): the host's, or what the caller gives of its own time when that is
      less }
    TimeoutMilliseconds: Int64;
    Deterministic: Boolean;
    { the root run's; a nested run's stream is a fork of its caller's }
    DeterministicSeed: Int64;
    { Silent: Output gets no console line; LogLine gets each one, whatever Silent says }
    Silent: Boolean;
    LogLine: procedure(const AMethod, ALine: string) of object;
    { the host's own, for its callbacks }
    Data: Pointer;
    constructor Create;
    destructor Destroy; override;
    procedure CaptureConsole(const AMethod, ALine: UnicodeString);
    { What ends each line of the run's texts: a nested run's go to a script, which gets the same ones on every
      system. The root's are the host's, with the system's line break. }
    function LineBreak: string;
    property Host: TGocciaSandboxHost read FHost;
  end;

  { The clock of a sandbox's files for a host whose runs have TGocciaEngine.VirtualTimers: AClock's epoch time (nil: the
    system's) with what the timers of the run under way waited, so that a file is as old as the script's Date says. }
  TGocciaSandboxTimersClock = class(TSandboxFsClock)
  private
    FClock: IGocciaHostClock;
  public
    constructor Create(const AClock: IGocciaHostClock);
    function Now: TDateTime; override;
  end;

  { Configures the engine ARun.Engine, which is the thread's current one, before the program runs. An exception is the
    run's result, as a host error. }
  TGocciaSandboxEngineConfigurator = procedure(const ARun: TGocciaSandboxRun) of object;
  { The engine template ARun's engine comes from (TGocciaEngineTemplate.NewEngine, ADR 0274), or nil for a built
    engine. The template's settings are the engine's once OnConfigureEngine has run: timers hidden unless it exposes
    them, and the run's deterministic profile; an engine whose settings end up otherwise is built after all. The
    embedder owns the template and frees it after every run. }
  TGocciaSandboxEngineTemplateSource = function(const ARun: TGocciaSandboxRun): TGocciaEngineTemplate of object;
  { The error text of a run that failed with a script error. }
  TGocciaSandboxFailureFormatter = function(const ARun: TGocciaSandboxRun;
    const AResult: TGocciaRunResult): string of object;

  TGocciaSandboxHost = class
  private
    FContext: TGocciaSandboxContext;
    FInputs: TSandboxHostInputs;
    FTimeoutMilliseconds: Integer;
    FMaxInstructions: Int64;
    FInspectDepth: Integer;
    FImportMapPath: string;
    { The alias specs. Not a TStringList, which keeps each string as an
      AnsiString and loses a lone surrogate. }
    FAliases: TUnicodeStringList;
    FRootCapabilities: TGocciaCapabilities;
    FOnConfigureEngine: TGocciaSandboxEngineConfigurator;
    FOnRunEnded: TGocciaSandboxEngineConfigurator;
    FOnEngineTemplate: TGocciaSandboxEngineTemplateSource;
    FOnFormatFailure: TGocciaSandboxFailureFormatter;
    FPrintRootResult: Boolean;
    FCopyRootResult: Boolean;
    FDeterministic: Boolean;
    FDeterministicSeed: Int64;
    FCompileRuns: Boolean;
    { the runs under way, an attached engine left out }
    FRunsUnderWay: Integer;
    FAttached: TGocciaSandboxRun;
    procedure NeedNoEngine;
    function ExecuteInContext(const AContext: TGocciaSandboxContext;
      const AEntryPath: string; const AParent: TGocciaSandboxRun): TGocciaSandboxRunResult;
    function ExecuteNested(const AContext: TGocciaSandboxContext;
      const AEntryPath: string; const AOptions: TGocciaSandboxRunOptions):
      TGocciaSandboxRunResult;
    function ExecuteIsolated(const AContext: TGocciaSandboxContext;
      const AEntryPath: string; const AOptions: TGocciaSandboxRunOptions;
      const AParent: TGocciaSandboxRun): TGocciaSandboxRunResult;
    procedure CopyNestedInputs(const AParentContext,
      AChildContext: TGocciaSandboxContext;
      const AOptions: TGocciaSandboxRunOptions);
  public
    { AQuotaBytes and ANodeQuota limit what the file system holds, 0 for no limit. AClock stamps the files of the
      host's file system and of every isolated nested run's; nil reads the wall clock. Not owned. }
    constructor Create(const AQuotaBytes: Int64; const ANodeQuota: Integer;
      const AClock: TSandboxFsClock = nil);
    destructor Destroy; override;
    function CopyIn(const AHostPath, ASandboxPath: string;
      const AReadWrite: Boolean): string; overload;
    function CopyIn(const AHostPath, ASandboxPath: string;
      const AReadWrite: Boolean; const APin: TSandboxHostPin): string;
      overload;
    { What Context.Changes, DiffText and the other diffs compare with: the files as they are now. }
    procedure CaptureBaseline;
    { Runs AEntryPath, a sandbox path, as the root program, on this thread. A failure of the run is returned, classified;
      only a capability audit the sink could not take is raised (EGocciaCapabilityAuditDeliveryError). A call that is a
      mistake raises: a path that is none (ESandboxFsError), or Run after Attach (EInvalidOperation). }
    function Run(const AEntryPath: string): TGocciaSandboxRunResult;
    { Gives AEngine, a new engine of the host's that it goes on using itself, this file system in place of the machine's
      files, with fs, goccia and goccia:search. What its scripts start with runScript are nested runs of this host. Call
      it before AEngine's host is prepared, for one engine, and free the engine before this host. }
    procedure Attach(const AEngine: TGocciaEngine);
    { Where the root run's relative paths start. Raises ESandboxFsNotFound when there is no such directory. }
    procedure SetWorkingDirectory(const APath: string);
    function DiffText(const AFormat: TGocciaSandboxDiffFormat): string;
    { the resolver's import map and aliases, for a run's module resolver }
    procedure ConfigureResolver(const AResolver: TObject);
    { sandbox mode never grants a provider package: the refusal is the PermissionDenied a missing import
      capability is (TGocciaSandboxModuleResolver asks before it refuses) }
    procedure RefuseProvider(const ASpecifier: string; const AAddress: TGocciaProviderAddress);

    property Context: TGocciaSandboxContext read FContext;
    property Inputs: TSandboxHostInputs read FInputs;
    { each run's limits, 0 for none. A nested run gets no more time than its caller has left. An attached engine's own
      limits hold instead for it and what it starts }
    property TimeoutMilliseconds: Integer read FTimeoutMilliseconds
      write FTimeoutMilliseconds;
    property MaxInstructions: Int64 read FMaxInstructions
      write FMaxInstructions;
    { console output's inspection depth in each run, 0 for the default }
    property InspectDepth: Integer read FInspectDepth write FInspectDepth;
    property ImportMapPath: string read FImportMapPath write FImportMapPath;
    { each as key=value }
    property Aliases: TUnicodeStringList read FAliases;
    property RootCapabilities: TGocciaCapabilities read FRootCapabilities
      write FRootCapabilities;
    { the deterministic profile for every run }
    property Deterministic: Boolean read FDeterministic write FDeterministic;
    { TGocciaEngine.DeterministicSeed of the root run; the streams of the runs it starts follow from it }
    property DeterministicSeed: Int64 read FDeterministicSeed write FDeterministicSeed;
    { a root run's hot code and that of its nested runs runs compiled, on as many threads at a time as the host has.
      Default False: a run too short to earn its compiling back is faster in the interpreter. What an attached engine
      starts runs as the engine's own code does. Compiled code keeps every limit the interpreter keeps. }
    property CompileRuns: Boolean read FCompileRuns write FCompileRuns;
    property OnConfigureEngine: TGocciaSandboxEngineConfigurator
      read FOnConfigureEngine write FOnConfigureEngine;
    { called once for each run that OnConfigureEngine was called for, however the run ended, when its engine is freed
      (ARun.Engine is nil): what the host made for the run in ARun.Data can go }
    property OnRunEnded: TGocciaSandboxEngineConfigurator
      read FOnRunEnded write FOnRunEnded;
    property OnEngineTemplate: TGocciaSandboxEngineTemplateSource
      read FOnEngineTemplate write FOnEngineTemplate;
    property OnFormatFailure: TGocciaSandboxFailureFormatter
      read FOnFormatFailure write FOnFormatFailure;
    { the root run's completion value as String gives it (ResultText) }
    property PrintRootResult: Boolean read FPrintRootResult
      write FPrintRootResult;
    { the root run's completion value as a nested run's comes back (ResultEncoded), for a host that takes it out of the
      engine. PrintRootResult goes first. OnConfigureEngine may still set either }
    property CopyRootResult: Boolean read FCopyRootResult
      write FCopyRootResult;
  end;

implementation

uses
  Goccia.CapabilityAudit,
  Goccia.Handles,
  Goccia.EngineFault,
  Goccia.Error.Messages,
  Goccia.Error.Suggestions,
  {$IFDEF GOCCIA_FAULT_INJECTION}
  Goccia.FaultInjection,
  {$ENDIF}
  Goccia.HostAPI,
  Goccia.Sandbox,
  Goccia.Sandbox.Modules,
  Goccia.TextEncoding,
  Goccia.TextSemantics,
  Goccia.TimingUtils;

const
  SANDBOX_ROOT = '/';
  { the native stack that a nested run has at least, above the engine's guards: its engine's set-up takes about 70 KB on
    64-bit Linux }
  NESTED_RUN_STACK = 72 * 1024;

procedure ImportVirtualFile(const ASourceFs,
  ADestinationFs: TSandboxVirtualFileSystem; const ASourcePath,
  ADestinationPath: string; const ADestinationIsDirectory: Boolean);
var
  SourceStat: TSandboxFsStat;
  TargetPath: string;
begin
  SourceStat := ASourceFs.Stat(ASourcePath);
  TargetPath := ADestinationFs.Normalize(EnsureSandboxAbsolute(
    ADestinationPath));
  if ADestinationIsDirectory or (TargetPath = SANDBOX_ROOT) or
     SandboxPathHasTrailingSeparator(ADestinationPath) or
     ADestinationFs.IsDirectory(TargetPath) then
    TargetPath := ADestinationFs.Normalize(SandboxJoinPath(TargetPath,
      SourceStat.Name));
  ADestinationFs.StoreAllBytes(TargetPath, ASourceFs.ReadAllBytes(
    ASourcePath));
end;

procedure ImportVirtualDirectoryContents(const ASourceFs,
  ADestinationFs: TSandboxVirtualFileSystem; const ASourceDirectory,
  ADestinationDirectory: string);
type
  TLevel = record
    Entries: TSandboxFsStatArray;
    Next: Integer;
    TargetDirectory: string;
  end;
const
  { how many levels there is room for at first; it doubles when they are used }
  FIRST_LEVELS = 16;
var
  { The directories on the way down, rather than a call for each: a deep tree
    would run out of the native stack. }
  Levels: array of TLevel;
  Entry: TSandboxFsStat;
  TargetChild: string;
  Depth: Integer;

  procedure Enter(const ASource, ATarget: string);
  begin
    if Depth = Length(Levels) then
      SetLength(Levels, 2 * Depth);
    Levels[Depth].TargetDirectory := ADestinationFs.Normalize(
      EnsureSandboxAbsolute(ATarget));
    ADestinationFs.MakeDirectory(Levels[Depth].TargetDirectory, True);
    Levels[Depth].Entries := ASourceFs.List(ASource);
    Levels[Depth].Next := 0;
    Inc(Depth);
  end;

begin
  Depth := 0;
  SetLength(Levels, FIRST_LEVELS);
  Enter(ASourceDirectory, ADestinationDirectory);
  while Depth > 0 do
  begin
    if Levels[Depth - 1].Next = Length(Levels[Depth - 1].Entries) then
    begin
      Dec(Depth);
      Continue;
    end;
    Entry := Levels[Depth - 1].Entries[Levels[Depth - 1].Next];
    Inc(Levels[Depth - 1].Next);
    TargetChild := SandboxJoinPath(Levels[Depth - 1].TargetDirectory,
      Entry.Name);
    if Entry.Kind = nkDirectory then
      Enter(Entry.Path, TargetChild)
    else
      ImportVirtualFile(ASourceFs, ADestinationFs, Entry.Path, TargetChild,
        False);
  end;
end;

procedure ImportVirtualPath(const ASourceFs,
  ADestinationFs: TSandboxVirtualFileSystem; const ASourcePath,
  ADestinationPath: string; const ADestinationIsDirectory: Boolean);
var
  SourceStat: TSandboxFsStat;
  TargetPath: string;
begin
  SourceStat := ASourceFs.Stat(ASourcePath);
  TargetPath := ADestinationFs.Normalize(EnsureSandboxAbsolute(
    ADestinationPath));
  if SourceStat.Kind = nkDirectory then
    ImportVirtualDirectoryContents(ASourceFs, ADestinationFs, ASourcePath,
      TargetPath)
  else
    ImportVirtualFile(ASourceFs, ADestinationFs, ASourcePath, TargetPath,
      ADestinationIsDirectory);
end;

{ TGocciaSandboxRun }

constructor TGocciaSandboxRun.Create;
begin
  inherited Create;
  Output := TStringList.Create;
  EndAs(sfkHostError, '');
end;

destructor TGocciaSandboxRun.Destroy;
begin
  Output.Free;
  Source.Free;
  FResolver.Free;
  EndShares;
  inherited Destroy;
end;

function TGocciaSandboxRun.LineBreak: string;
begin
  if Parent = nil then
    Result := sLineBreak
  else
    Result := #10;
end;

procedure TGocciaSandboxRun.CaptureConsole(const AMethod, ALine: UnicodeString);
const
  RECORD_BYTES = 64;
begin
  { first, because it can set Silent, or raise: then the line is not kept }
  if Assigned(LogLine) then
    LogLine(AMethod, ALine);
  if Silent then
    Exit;
  { UTF-8 twice: in the list, and in the text that is made of it at the end }
  Engine.ChargeHostMemory(2 * Int64(UTF8CharsLength(PWideChar(ALine), Length(ALine))) + RECORD_BYTES);
  try
    Output.Add(ALine);
  except
    on EOutOfMemory do
    begin
      FOutOfMemory := True;
      raise;
    end;
  end;
end;

{ a path that left the sandbox root was clamped back into it: audited as a
  denial at the script's call site, by the engine whose script it is. The host's own use of the files, from outside
  every run or after an attached engine was freed, is nobody's decision }
procedure TGocciaSandboxRun.AuditRootClamp(const APath, ABase,
  ACanonicalPath: string);
var
  Asking: TGocciaSandboxRun;
begin
  Asking := TGocciaSandboxRun(CurrentSandboxRun);
  { no engine: it is being freed, and this is a host function's clean-up }
  if Assigned(Asking) and Assigned(Asking.Engine) and Asking.Engine.Running then
    Asking.Engine.Audit(gckSandboxFileSystem, False, APath,
      Format('path from %s escaped the sandbox root and was clamped to %s',
        [ABase, ACanonicalPath]));
end;

procedure TGocciaSandboxRun.EndAs(const AKind: TGocciaSandboxFailureKind;
  const AMessage: string);
begin
  FResult.Ok := False;
  FResult.ExitCode := 1;
  FResult.FailureKind := AKind;
  FResult.ErrorMessage := AMessage;
end;

{ the run ended by a spent limit or a host abort (AKind), whose error text is AErrorText; the run's engine is current }
procedure TGocciaSandboxRun.EndOnAbort(const AKind: TGocciaAbort;
  const AErrorText: string);
begin
  case AKind of
    gaTimeout:
      { the limit the host set, not what was left of it for a nested run }
      if (FHost.FAttached = nil) and (FHost.TimeoutMilliseconds > 0) then
        EndAs(sfkTimeout, Format('file timed out after %dms',
          [FHost.TimeoutMilliseconds]))
      else
        EndAs(sfkTimeout, AErrorText);
    gaInstructionLimit:
      if (FHost.FAttached = nil) and (FHost.MaxInstructions > 0) then
        EndAs(sfkResourceLimit, Format(
          'Execution exceeded instruction limit of %d',
          [FHost.MaxInstructions]))
      else
        EndAs(sfkResourceLimit, AErrorText);
    gaMemoryLimit:
      EndAs(sfkResourceLimit, 'memory limit exceeded: ' + AErrorText);
    gaHostAbort:
      { a ceiling of the sandbox's or the embedder's natives, a capability audit (this run's or a nested
        run's) that could not be delivered, or else the embedder's own abort }
      if TakeSandboxCeiling then
        EndAs(sfkResourceLimit, AErrorText)
      else
      begin
        FAuditFailed := TakeSandboxAuditFailure or Engine.AuditDeliveryFailed;
        { an audit the sink could not take is the host's failure, raised in the caller. The embedder's own abort (an
          abort handle, this run's or its caller's) ends the run, as the embedder asked, and the embedder knows why }
        EndAs(sfkHostError, AErrorText);
      end;
  end;
end;

{ what is left of a limit, without the part that the caller keeps; at least 1, as 0 is no limit }
function GivenOf(ALeft, APart, AMost: Int64): Int64;
begin
  Result := Max(1, ALeft - Min(Max(1, ALeft div APart), AMost));
end;

{ the limits of a nested run, read from its caller's engine, which is the thread's current one. The caller's clock
  goes on while the nested run executes, and the caller pays for its instructions, so that the limits of the run that
  the host started hold for all of them together. Their memory limits hold for what they hold at the same time, so the
  caller has the nested run's again when its engine is gone. A caller with a budget pays as the nested run spends, also
  when that budget only counts, and whatever budget the nested run's engine is given; one with a limit of its own sets
  the instructions aside, as a callback of the nested run may call back into the caller }
procedure TGocciaSandboxRun.TakeCallersLimits;
var
  Left: Int64;
  Budget: IGocciaInstructionBudget;
begin
  Left := LimitRemainingMs;
  if Left > 0 then
  begin
    Left := GivenOf(Left, CALLERS_PART_OF_TIME, CALLERS_MOST_TIME_MS);
    FEndsBy := GetTickMilliseconds + QWord(Left);
    if (TimeoutMilliseconds = 0) or (Left < TimeoutMilliseconds) then
      TimeoutMilliseconds := Left;
  end;
  if HeapShare = nil then
  begin
    FCallersShare := THeapShare.Create(nil);
    SetHeapShare(FCallersShare);
  end;
  FHeapShare := THeapShare.Create(HeapShare);
  Left := LimitInstructionsLeft;
  Budget := LimitBudget;
  if (Left < 0) and (Budget = nil) then
    Exit;
  { a budget's limit of 0 is none }
  if Left < 0 then
    Left := 0
  else
    Left := GivenOf(Left, CALLERS_PART_OF_INSTRUCTIONS, CALLERS_MOST_INSTRUCTIONS);
  if Budget <> nil then
  begin
    FAllowance := NewInstructionBudgetWithin(Left, [Budget]);
    Exit;
  end;
  FAllowance := NewInstructionBudget(Left);
  FSetAside := Left;
  LimitSetAside(Left);
end;

{ the nested run's engine is gone, and its caller's is current }
procedure TGocciaSandboxRun.EndShares;
begin
  if FHeapShare <> nil then
  begin
    FreeAndNil(FHeapShare);
    HeapReturns;
  end;
  if FCallersShare = nil then
    Exit;
  SetHeapShare(nil);
  FreeAndNil(FCallersShare);
end;

{ after the nested run's engine is gone, which held some of them in reserve: the caller has all of them again }
procedure TGocciaSandboxRun.GiveBackLimits;
begin
  EndShares;
  if FSetAside > 0 then
    LimitGiveBack(InstructionBudgetLeft(FAllowance));
  FSetAside := 0;
end;

{ a nested run's engine as its caller's is: OnConfigureEngine then changes what the host wants otherwise. A template's
  engine keeps what the template fixes. A transport for fetch() is not passed on: the host gives it to each run it is
  for }
procedure TGocciaSandboxRun.TakeCallersSettings;
var
  Caller: TGocciaEngine;
begin
  Caller := Parent.Engine;
  if not FFromTemplate then
  begin
    Engine.Profile := Caller.Profile;
    Engine.ConfigJson := Caller.ConfigJson;
    Engine.ExposeTimers := Caller.ExposeTimers;
  end;
  { one time for both: the nested run starts at its caller's, and its caller goes on at the end of the nested run's }
  Engine.VirtualTimers := Caller.VirtualTimers;
  FClockStart := Caller.ClockAhead;
  Engine.StartClockAhead(FClockStart);
  Engine.JSModuleSources := Caller.JSModuleSources;
  Engine.FetchMaxResponseBytes := Caller.FetchMaxResponseBytes;
  Engine.InspectDepth := Caller.InspectDepth;
  Engine.AuditSink := Caller.AuditSink;
  if (FAllowance <> nil) and (FAllowance.Limit > 0) then
    Engine.MaxInstructions := FAllowance.Limit
  else
    Engine.MaxInstructions := Caller.MaxInstructions;
  Engine.InstructionBudget := Caller.InstructionBudget;
  Engine.MaxMemory := Caller.MaxMemory;
  Engine.MaxFrames := Caller.MaxFrames;
  Engine.NativeStackReserve := Caller.NativeStackReserve;
  Engine.ResultForm := grfSandbox;
  { a stop request for the caller's entry is one for the program that runs in it }
  Engine.FollowStop(FOuterStop);
  { whatever OnConfigureEngine does with the limits above }
  Engine.LimitWithin(FEndsBy, FAllowance, FHeapShare);
end;

procedure TGocciaSandboxRun.TakeHostsSettings;
begin
  Engine.ExposeTimers := False;
  Engine.MaxInstructions := FHost.MaxInstructions;
  Engine.InspectDepth := FHost.InspectDepth;
end;

procedure TGocciaSandboxRun.Configure;
begin
  Engine.Sandbox := Context;
  SetSandboxRun(Self);
  Engine.Resolver := TGocciaSandboxModuleResolver(FResolver);
  Engine.Capabilities := Capabilities;
  Engine.Deterministic := Deterministic;
  Engine.DeterministicSeed := DeterministicSeed;
  if FRandomRoot <> nil then
    Engine.RandomRoot := FRandomRoot;
  Engine.OnConsole := CaptureConsole;
  Engine.FailOnUnhandledRejection := True;
  Engine.TimeoutMs := TimeoutMilliseconds;
  if Parent <> nil then
    TakeCallersSettings
  else
    TakeHostsSettings;
  if Assigned(FHost.OnConfigureEngine) then
  begin
    FConfigured := True;
    FHost.OnConfigureEngine(Self);
  end;
  if Parent <> nil then
    Exit;
  if FHost.PrintRootResult then
    Engine.ResultForm := grfString
  else if FHost.CopyRootResult then
    Engine.ResultForm := grfSandbox;
end;

procedure TGocciaSandboxRun.Classify(const AResult: TGocciaRunResult);
begin
  if AResult.Ok then
  begin
    FResult.Ok := True;
    FResult.ExitCode := 0;
    FResult.FailureKind := sfkNone;
    if Engine.ResultForm = grfSandbox then
    begin
      FResult.ResultEncoded := AResult.ResultText;
      FResult.HasResultEncoded := AResult.HasResult;
    end
    else if AResult.HasResult then
    begin
      FResult.ResultText := AResult.ResultText;
      FResult.HasResultText := True;
    end;
    Exit;
  end;
  { each kind the guest can steer is named before the script error }
  if AResult.Aborted <> gaNone then
    EndOnAbort(AResult.Aborted, AResult.ErrorText)
  else if (AResult.ErrorSuggestion = SSuggestMemoryLimitExceeded) or
    (AResult.ErrorSuggestion = SSuggestStackMemoryLimitExceeded) then
    { the memory limit's refusal (ADR 0185: a catchable RangeError, which the engine marks with its suggestion
      in a slot the script cannot set) left uncaught: the host's ceiling, as the run the limit ends }
    EndAs(sfkResourceLimit, 'memory limit exceeded: ' + AResult.ErrorText)
  else if Assigned(FHost.OnFormatFailure) then
  begin
    FRunning := True;
    EndAs(sfkScriptError, FHost.OnFormatFailure(Self, AResult));
    FRunning := False;
  end
  else
    EndAs(sfkScriptError, AResult.ErrorMessage);
end;

{ the program in its engine, which is the thread's current one }
procedure TGocciaSandboxRun.Perform;
var
  EngineResult: TGocciaRunResult;
begin
  try
    Configure;
    FPreviousClamp := Context.Fs.RootClampCallback;
    Context.Fs.RootClampCallback := AuditRootClamp;
    FRunning := True;
    try
      try
        EngineResult := Engine.Run(EntryPath, UnicodeString(FText));
      except
        on E: EOutOfMemory do
        begin
          if not CameFromHost(E) then
            FOutOfMemory := True;
          raise;
        end;
      end;
    finally
      Context.Fs.RootClampCallback := FPreviousClamp;
    end;
    FRunning := False;
    Classify(EngineResult);
  except
    on E: EGocciaSandboxSetUpAbort do
    begin
      { a set-up step spent the limit before the entry ran: the run's own abort }
      EndOnAbort(E.Aborted, E.Message);
      if (E.Location <> '') and (FResult.ErrorMessage <> '') then
        FResult.ErrorMessage := FResult.ErrorMessage + LineBreak + E.Location;
    end;
    on E: EGocciaValueError do
    begin
      { the host's use of the engine's values while it configured the run met a limit }
      if FRunning then
        raise;
      case E.Status of
        gvsTimeout:
          EndOnAbort(gaTimeout, E.ErrorText);
        gvsInstructionLimit:
          EndOnAbort(gaInstructionLimit, E.ErrorText);
        gvsMemoryLimit:
          EndOnAbort(gaMemoryLimit, E.ErrorText);
      else
        raise;
      end;
    end;
  end;
end;

{ the same in the interpreter: the thread's own setting is put back while the run's engine is still the current one }
procedure TGocciaSandboxRun.PerformInterpreted;
var
  Interpreted: Boolean;
begin
  Interpreted := JitInterpretThread(True);
  try
    Perform;
  finally
    JitInterpretThread(Interpreted);
  end;
end;

procedure TGocciaSandboxRun.Execute;
var
  Template: TGocciaEngineTemplate;
  Started, Spent: Boolean;
begin
  try
    try
      FResolver := TGocciaSandboxModuleResolver.Create(Context.Fs, SANDBOX_ROOT);
      FHost.ConfigureResolver(FResolver);
      Template := nil;
      if Assigned(FHost.OnEngineTemplate) then
        Template := FHost.OnEngineTemplate(Self);
      FFromTemplate := Template <> nil;
      {$IFDEF GOCCIA_FAULT_INJECTION}
      if Parent <> nil then InjectFaultAt('nested-engine');
      {$ENDIF}
      if FFromTemplate then
        Engine := Template.NewEngine
      else
        Engine := TGocciaEngine.Create;
      if (Parent = nil) and not FHost.CompileRuns then
        Engine.Within(PerformInterpreted)
      else
        Engine.Within(Perform);
    finally
      { however the run ended. Its caller's engine, when it has one, is current again }
      try
        if (Parent <> nil) and (Engine <> nil) then
          FTimePassed := Engine.ClockAhead - FClockStart;
        FreeAndNil(Engine);
      finally
        { before OnRunEnded, which may use the caller's engine }
        GiveBackLimits;
        if FTimePassed > 0 then
          Parent.Engine.PassTime(FTimePassed);
        FreeAndNil(FResolver);
        if FConfigured and Assigned(FHost.OnRunEnded) then
        begin
          Started := FRunning;
          Spent := FOutOfMemory;
          FRunning := True;
          FOutOfMemory := False;
          FHost.OnRunEnded(Self);
          FRunning := Started;
          FOutOfMemory := Spent;
        end;
      end;
    end;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        AbortOnEngineFault(EntryPath, E);
      EndAs(sfkHostError, E.Message);
      if (Parent <> nil) and (E is EOutOfMemory) and (FOutOfMemory or not FRunning) then
        { a nested run's engine the process has no memory for (on a 32-bit build the nesting limit's engines,
          each with its register stack and frames, fill the address space first): the host's ceiling, which a
          guest reaches by nesting, as the nesting depth is }
        EndAs(sfkResourceLimit, SErrorNoMemoryForNestedWork)
      else if (Parent <> nil) and FRunning then
      begin
        { a callback of the host's raised it, which ends the scripts of both engines (docs/several-engines.md) }
        FHostFailed := True;
        CarryHostException;
      end;
    end;
  end;
  Output.LineBreak := LineBreak;
  FResult.Output := Output.Text;
  if FResult.ErrorMessage <> '' then
    FResult.ErrorOutput := FResult.ErrorMessage + LineBreak;
end;

{ inside the caller's engine, which counts as in use: one that is idle, when the host starts a nested run, would
  otherwise be put aside for the new engine and not be the thread's again when that is gone }
procedure TGocciaSandboxRun.ExecuteNested;
begin
  TakeCallersLimits;
  Execute;
end;

procedure TGocciaSandboxRun.MarkAttached;
begin
  SetSandboxRun(Self);
end;

{ TGocciaSandboxTimersClock }

constructor TGocciaSandboxTimersClock.Create(const AClock: IGocciaHostClock);
begin
  inherited Create;
  FClock := AClock;
  if FClock = nil then
    FClock := TGocciaSystemHostClock.Create;
end;

function TGocciaSandboxTimersClock.Now: TDateTime;
begin
  Result := SandboxUnixNanosecondsToDateTime(AheadOf(FClock.EpochNanoseconds));
end;

{ TGocciaSandboxHost }

constructor TGocciaSandboxHost.Create(const AQuotaBytes: Int64;
  const ANodeQuota: Integer; const AClock: TSandboxFsClock);
begin
  inherited Create;
  FContext := TGocciaSandboxContext.Create(AQuotaBytes, ANodeQuota, AClock);
  FContext.RunScriptCallback := ExecuteNested;
  FInputs := TSandboxHostInputs.Create(FContext.Fs);
  FAliases := TUnicodeStringList.Create;
  FRootCapabilities := TGocciaCapabilities.None;
end;

destructor TGocciaSandboxHost.Destroy;
begin
  FAttached.Free;
  FAliases.Free;
  FInputs.Free;
  FContext.Free;
  inherited Destroy;
end;

function TGocciaSandboxHost.CopyIn(const AHostPath, ASandboxPath: string;
  const AReadWrite: Boolean): string;
begin
  Result := FInputs.CopyIn(AHostPath, ASandboxPath, AReadWrite);
end;

function TGocciaSandboxHost.CopyIn(const AHostPath, ASandboxPath: string;
  const AReadWrite: Boolean; const APin: TSandboxHostPin): string;
begin
  Result := FInputs.CopyIn(AHostPath, ASandboxPath, AReadWrite, APin);
end;

procedure TGocciaSandboxHost.SetWorkingDirectory(const APath: string);
var
  Path: string;
begin
  Path := FContext.Fs.Normalize(APath);
  if not FContext.Fs.IsDirectory(Path) then
    raise ESandboxFsNotFound.CreateFmt('%s: no such directory', [Path]);
  FContext.Shell.WorkingDirectory := Path;
end;

procedure TGocciaSandboxHost.CaptureBaseline;
begin
  FContext.CaptureBaseline;
end;

function TGocciaSandboxHost.DiffText(
  const AFormat: TGocciaSandboxDiffFormat): string;
begin
  if AFormat = sdfUnified then
    Result := FContext.DiffUnified(False)
  else
    Result := FContext.DiffJson(True, AFormat = sdfJsonContents);
end;

procedure TGocciaSandboxHost.RefuseProvider(const ASpecifier: string; const AAddress: TGocciaProviderAddress);
begin
  raise EGocciaPermissionDenied.CreateDenied(CapabilityName(gcImport), AAddress.PackageKey, '');
end;

procedure TGocciaSandboxHost.ConfigureResolver(const AResolver: TObject);
var
  Resolver: TGocciaSandboxModuleResolver;
  AliasSpec, AliasKey, AliasValue: string;
  I, SeparatorIndex: Integer;
begin
  Resolver := AResolver as TGocciaSandboxModuleResolver;
  Resolver.ProviderGrant := RefuseProvider;
  if FImportMapPath <> '' then
    Resolver.LoadImportMap(FImportMapPath);
  for I := 0 to FAliases.Count - 1 do
  begin
    AliasSpec := FAliases[I];
    SeparatorIndex := Pos('=', AliasSpec);
    if SeparatorIndex <= 1 then
      raise Exception.Create('Invalid --alias argument. Use --alias key=value.');
    AliasKey := Copy(AliasSpec, 1, SeparatorIndex - 1);
    AliasValue := Copy(AliasSpec, SeparatorIndex + 1, MaxInt);
    if AliasValue = '' then
      raise Exception.Create('Invalid --alias argument. Use --alias key=value.');
    Resolver.AddAlias(AliasKey, AliasValue);
  end;
end;

procedure TGocciaSandboxHost.CopyNestedInputs(const AParentContext,
  AChildContext: TGocciaSandboxContext;
  const AOptions: TGocciaSandboxRunOptions);
var
  CopySpec: TGocciaSandboxCopySpec;
begin
  for CopySpec in AOptions.Copies do
    case CopySpec.Kind of
      sckParentPath:
        ImportVirtualPath(AParentContext.Fs, AChildContext.Fs,
          CopySpec.FromPath, CopySpec.ToPath, CopySpec.ToDirectory);
      sckText:
        AChildContext.StoreFile(CopySpec.Path, EncodeUTF8WithReplacement(CopySpec.Text));
      sckBytes:
        AChildContext.StoreFile(CopySpec.Path, CopySpec.Bytes);
    end;
end;

procedure TGocciaSandboxHost.NeedNoEngine;
begin
  if FAttached <> nil then
    raise EInvalidOperation.Create('This sandbox host belongs to an engine (Attach): give another run or engine a host of its own');
end;

function TGocciaSandboxHost.Run(const AEntryPath: string): TGocciaSandboxRunResult;
begin
  NeedNoEngine;
  Result := ExecuteInContext(FContext, FContext.Fs.Normalize(AEntryPath), nil);
end;

procedure TGocciaSandboxHost.Attach(const AEngine: TGocciaEngine);
var
  Attached: TGocciaSandboxRun;
begin
  NeedNoEngine;
  if FRunsUnderWay > 0 then
    raise EInvalidOperation.Create('This sandbox host is running a program');
  Attached := TGocciaSandboxRun.Create;
  try
    Attached.FHost := Self;
    Attached.Context := FContext;
    Attached.Engine := AEngine;
    Attached.FResolver := TGocciaSandboxModuleResolver.Create(FContext.Fs, SANDBOX_ROOT);
    ConfigureResolver(Attached.FResolver);
    { refused, with nothing changed, once the engine's host is prepared }
    AEngine.Sandbox := FContext;
    AEngine.Resolver := TGocciaSandboxModuleResolver(Attached.FResolver);
    AEngine.Within(Attached.MarkAttached);
  except
    Attached.Free;
    raise;
  end;
  FAttached := Attached;
  FContext.Fs.RootClampCallback := Attached.AuditRootClamp;
end;

function TGocciaSandboxHost.ExecuteInContext(
  const AContext: TGocciaSandboxContext; const AEntryPath: string;
  const AParent: TGocciaSandboxRun): TGocciaSandboxRunResult;
var
  Run: TGocciaSandboxRun;
begin
  Run := TGocciaSandboxRun.Create;
  try
    Run.Parent := AParent;
    if not AContext.Fs.IsFile(AEntryPath) then
    begin
      { the entry is an argument, and for a nested run the guest chose it }
      Run.EndAs(sfkScriptError, 'sandbox entry file not found: ' + AEntryPath);
      Run.FResult.ErrorOutput := Run.FResult.ErrorMessage + Run.LineBreak;
      Exit(Run.FResult);
    end;
    Run.FHost := Self;
    Run.Context := AContext;
    Run.EntryPath := AEntryPath;
    {$IFDEF GOCCIA_FAULT_INJECTION}
    if AParent <> nil then InjectFaultAt('nested-files');
    {$ENDIF}
    Run.FText := AContext.Fs.SnapshotReadAllText(AEntryPath);
    Run.Source := CreateFileTextLines(Run.FText);
    if FAttached = nil then
      Run.TimeoutMilliseconds := FTimeoutMilliseconds;
    if AParent = nil then
    begin
      Run.Capabilities := FRootCapabilities;
      Run.Deterministic := FDeterministic;
      Run.DeterministicSeed := FDeterministicSeed;
    end
    else
    begin
      { on another path of the host's than its caller's native, each is the caller's: a nested run has its caller's
        capabilities, and a part of the time and the instructions its caller has left }
      Run.Depth := FRunsUnderWay + Ord(FAttached <> nil);
      Run.Capabilities := AParent.Engine.Capabilities;
      Run.Deterministic := AParent.Engine.Deterministic;
      Run.FOuterStop := RunAbortSignal;
      { a deterministic child draws a stream forked from its caller's }
      Run.FRandomRoot := AParent.Engine.ForkRandom;
    end;
    Inc(FRunsUnderWay);
    try
      if AParent <> nil then
        AParent.Engine.Within(Run.ExecuteNested)
      else
        Run.Execute;
    finally
      Dec(FRunsUnderWay);
    end;
    if Run.FHostFailed then
      raise EGocciaSandboxHostException.Create(Run.FResult.ErrorMessage);
    if Run.FAuditFailed then
      raise EGocciaCapabilityAuditDeliveryError.Create(Run.FResult.ErrorMessage);
    Result := Run.FResult;
  finally
    Run.Free;
  end;
end;

{ the result of a nested run that did not come to run }
function EndedBefore(const AKind: TGocciaSandboxFailureKind; const AMessage: string): TGocciaSandboxRunResult;
begin
  Result := Default(TGocciaSandboxRunResult);
  Result.ExitCode := 1;
  Result.FailureKind := AKind;
  Result.ErrorMessage := AMessage;
  Result.ErrorOutput := AMessage + #10;
end;

function TGocciaSandboxHost.ExecuteNested(const AContext: TGocciaSandboxContext;
  const AEntryPath: string; const AOptions: TGocciaSandboxRunOptions):
  TGocciaSandboxRunResult;
var
  Parent: TGocciaSandboxRun;
begin
  { the engine whose script asks is the thread's current one }
  Parent := TGocciaSandboxRun(CurrentSandboxRun);
  if Parent = nil then
    raise EInvalidOperation.Create('This engine has the files of a sandbox host that it is not attached to (TGocciaSandboxHost.Attach)');
  if FRunsUnderWay + Ord(FAttached <> nil) > MAX_RUN_SCRIPT_DEPTH then
    raise EGocciaSandboxNestingLimitExceeded.Create(
      'sandbox runScript nesting limit exceeded');
  if not NativeStackHolds(NESTED_RUN_STACK) then
    raise EGocciaSandboxStackLow.Create('Maximum call stack size exceeded');
  try
    if AOptions.Isolated then
      Result := ExecuteIsolated(AContext, AEntryPath, AOptions, Parent)
    else
      Result := ExecuteInContext(AContext, AEntryPath, Parent);
  except
    { for its files or its result, as Execute has it for its engine }
    on EOutOfMemory do
      Result := EndedBefore(sfkResourceLimit, SErrorNoMemoryForNestedWork);
  end;
end;

{ what is left of a quota for an isolated run, 0 when there is none }
function RemainingQuota(const AQuota, AUsed: Int64; const AWhat: string): Int64;
begin
  if AQuota <= 0 then
    Exit(0);
  Result := AQuota - AUsed;
  if Result <= 0 then
    raise ESandboxFsQuotaExceeded.CreateFmt('sandbox %s quota exhausted', [AWhat]);
end;

function TGocciaSandboxHost.ExecuteIsolated(const AContext: TGocciaSandboxContext;
  const AEntryPath: string; const AOptions: TGocciaSandboxRunOptions;
  const AParent: TGocciaSandboxRun): TGocciaSandboxRunResult;
var
  ChildContext: TGocciaSandboxContext;
  RemainingBytes: Int64;
  RemainingNodes: Integer;
begin
  RemainingBytes := RemainingQuota(AContext.Fs.QuotaBytes, AContext.Fs.UsedBytes, 'byte');
  RemainingNodes := Integer(RemainingQuota(AContext.Fs.NodeQuota, AContext.Fs.NodeCount, 'node'));
  { the child's filesystem keeps its parent's clock, as its quotas are
    inherited }
  ChildContext := TGocciaSandboxContext.Create(RemainingBytes,
    RemainingNodes, AContext.Clock);
  try
    try
      ChildContext.RunScriptCallback := ExecuteNested;
      {$IFDEF GOCCIA_FAULT_INJECTION}
      InjectFaultAt('nested-files');
      {$ENDIF}
      CopyNestedInputs(AContext, ChildContext, AOptions);
      ChildContext.CaptureBaseline;
      Result := ExecuteInContext(ChildContext,
        ChildContext.Fs.Normalize(AEntryPath), AParent);
      if AOptions.IncludeDiff then
      begin
        Result.DiffRequested := True;
        if AOptions.DiffFormat = SANDBOX_DIFF_FORMAT_UNIFIED then
          Result.Diff := ChildContext.DiffUnified(False, #10)
        else
          Result.Diff := ChildContext.DiffJson(True, False, #10);
      end;
    except
      { these end the calling run too }
      on E: EGocciaCapabilityAuditDeliveryError do
        raise;
      on E: EGocciaSandboxHostException do
        raise;
      on EOutOfMemory do
        raise;   { ExecuteNested has the result }
      on E: ESandboxFsQuotaExceeded do
        Result := EndedBefore(sfkResourceLimit, E.Message);
      on E: ESandboxFsError do
        Result := EndedBefore(sfkScriptError, E.Message);
      on E: Exception do
      begin
        if IsEngineFault(E) then
          AbortOnEngineFault(AEntryPath, E);
        Result := EndedBefore(sfkHostError, E.Message);
      end;
    end;
  finally
    ChildContext.Free;
  end;
end;

end.
