program SandboxHostNestingTest;

{ TGocciaSandboxHost as a host uses it (docs/sandbox-host.md): every run, nested runScript runs included, is on the
  thread that called Run, in an engine of its own, and so are the host's callbacks for it. A stop request from another
  thread and each limit reach the nested run that executes, and the time and the instructions of nested runs are their
  caller's, however many and however deep they are; nesting and recursion end in an error the script can catch
  on small stacks too; every engine is freed however its run ends; an exception of a host callback ends the caller's run
  with it; an engine of the host's own works over the same files (Attach); the host reads back what a run changed; and
  it gets the root run's last value when it asks for it.

  It links no unit of the command line, which the engine workflow checks. Compile it with scripts/engine/unit-fpc.sh:
  it needs -dPRODUCTION, because code with stack checking would refuse the stack that the engine uses.
  Prints "Sandbox host nesting: passed". Arguments name the parts to run, all without one. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  Math,
  SysUtils,

  Goccia.Capabilities,
  Goccia.CapabilityAudit,
  Goccia.Core,
  Goccia.Embed,
  Goccia.EngineSwitch,
  Goccia.Handles,
  Goccia.InstructionBudget,
  Goccia.Sandbox,
  Goccia.Sandbox.Context,
  Goccia.Sandbox.Host,
  Goccia.SandboxShell,
  Goccia.SandboxVirtualFileSystem,
  Goccia.VM,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

const
  { how long another thread is waited for, on a machine busy with other work }
  MEET_MS = 60000;
  SHORT_MS = 300;
  { what a caller needs, and more, to say what ended its nested run }
  TELL_MS = 100;
  NEST = 'import { runScript } from "goccia"; ';
  LOOP = 'while (true) {}';

{ each collection looks at the whole heap, however small the nursery: a heap of 64 MB takes minutes }
function Verified: Boolean;
begin
  Result := GetEnvironmentVariable('GOCCIA_GC_VERIFY') <> '';
end;

procedure Check(ACondition: Boolean; const AWhat: string);
begin
  if not ACondition then raise Exception.Create(AWhat);
end;

type
  { asks for a stop once a script says it is there }
  TStopper = class(TThread)
  protected
    procedure Execute; override;
  public
    Handle: IGocciaAbortHandle;
    There: LongInt;
  end;

  { work of the host's that never comes, or not before AForMs }
  TNeverWork = class(TGocciaEmbedderWork)
  private
    FStarted: QWord;
    FForMs: QWord;
  public
    constructor Create(AForMs: QWord);
    function HasPending: Boolean; override;
    function Pump(ATimeoutMs: Cardinal): Boolean; override;
    procedure Discard; override;
    function Mark: QWord; override;
    procedure DiscardFrom(AMark: QWord); override;
  end;

  { the host's side of a sandbox: what it is asked for, and on which thread }
  TBox = class
  public
    Host: TGocciaSandboxHost;
    Thread: TThreadID;
    Configured, Ended, Calls, Deepest, Found: Integer;
    Looks: string;
    { the lines that the runs printed, in order, each with its run's depth }
    Lines: TStringList;
    { the depth of the runs whose engine gets the action, -1 for none }
    At: Integer;
    Stopper: TStopper;
    StopSelf, StopRootFirst: Boolean;
    MaxMemory: Int64;
    { the limit that each nested run gets from OnConfigureEngine, below 0 for none and 0 to leave it as it is, and the
      most that the engines held together when a script called host("held") }
    NestedMemory, Most: Int64;
    { Together's sum }
    Counted: Int64;
    { the runs whose engines are alive }
    Alive: TList;
    { the memory limit that an engine of the host's own had, made for a call of host("other") }
    OtherLimit: Int64;
    { the run At gets no limits of time and instructions from OnConfigureEngine: both are set to NoLimit }
    Unlimited: Boolean;
    NoLimit: Int64;
    { the instruction budgets that the root run and the run At get, nil for none; Unbudgeted: the run At loses the one
      it has from its caller }
    RootBudget, Budget: IGocciaInstructionBudget;
    Unbudgeted: Boolean;
    { a nested run's call of host() calls the root run's function spin() }
    CallsBack: Boolean;
    RootEngine: TGocciaEngine;
    Root: IGocciaAbortHandle;
    { where a callback raises an exception: line, room (a long line, for lack of memory), function, memory (a function's own allocation), format, configure,
      ended, or audit }
    Raises: string;
    Template: TGocciaEngineTemplate;
    { the timeout that the run At gets, 0 to leave it as it is }
    Short: Int64;
    { modules of globals that the run At is given, after PauseMs, and how many of them ended }
    Globals: TArray<UnicodeString>;
    PauseMs: LongWord;
    GlobalsDone: Integer;
    { how the set-up steps of the run At ended }
    SetUpEnded: TGocciaAbort;
    { what the host does with the engine of the run At before its program: timer (waits for one), work (waits for the
      host's own) or calls (functions of its own, after PauseMs), and how that ended }
    Does: string;
    DoneAs: TGocciaAbort;
    { the runs that used up the time they had, and one that did so although it had TELL_MS or more left when a nested
      run of its own had }
    Spent: Integer;
    Mute: string;
    { the run At asks for limits of its own from its engine (LimitWithin) }
    Relimits: Boolean;
    { the runs keep no text (Silent) }
    Quiet: Boolean;
    { the instructions that the run At reports, as its failure is formatted }
    Reported: QWord;
    { where the host starts /needs.js itself, inside a run: sink or line, once, and how it ended; and what it makes with
      the caller's engine when a nested run has ended: an ArrayBuffer of this many bytes, and a call of its spin() }
    Starts, Started: string;
    MakesAtEnd: Integer;
    MadeAtEnd: string;
    constructor Create;
    destructor Destroy; override;
    procedure Here(const AWhat: string);
    procedure Count;
    procedure Configure(const ARun: TGocciaSandboxRun);
    procedure Act(const ARun: TGocciaSandboxRun);
    procedure StartOwn(const AWhere: string);
    procedure MakeAtEnd(AEngine: TGocciaEngine);
    procedure RunEnded(const ARun: TGocciaSandboxRun);
    function TemplateFor(const ARun: TGocciaSandboxRun): TGocciaEngineTemplate;
    function FormatFailure(const ARun: TGocciaSandboxRun; const AResult: TGocciaRunResult): string;
    procedure Line(const AMethod, ALine: string);
    procedure Sink(const AEvent: TGocciaCapabilityAuditEvent);
    procedure Write(const APath, AText: string);
    function Run(const AText: string): TGocciaSandboxRunResult;
    procedure Released(const AWhat: string);
  end;

  { the host's own record for one run }
  TRunData = class
    Run: TGocciaSandboxRun;
    { a path that the function's clean-up looks for among the files, '' for none }
    Looks: string;
    Box: TBox;
    Depth: Integer;
    { when the run's time is over, 0 for never, and when a nested run of its own had used up what it got: tick counts }
    EndsAt, NestedSpentAt: QWord;
  end;

  TTest = procedure;
  TTestThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Test: TTest;
    Error: string;
  end;

procedure TStopper.Execute;
var
  Started: QWord;
begin
  Started := GetTickCount64;
  while (InterlockedCompareExchange(There, 0, 0) = 0) and (GetTickCount64 - Started < MEET_MS) do Sleep(1);
  Handle.Request;
end;

procedure TTestThread.Execute;
begin
  try
    Test();
  except
    on E: Exception do Error := E.ClassName + ': ' + E.Message;
  end;
end;

{ ATest on a thread with a stack of AStack bytes }
procedure OnThread(ATest: TTest; AStack: SizeUInt; const AWhat: string);
var
  T: TTestThread;
begin
  T := TTestThread.Create(True, AStack);
  try
    T.Test := ATest;
    T.Start;
    T.WaitFor;
    Check(T.Error = '', AWhat + ': ' + T.Error);
  finally
    T.Free;
  end;
end;

constructor TNeverWork.Create(AForMs: QWord);
begin
  inherited Create;
  FStarted := GetTickCount64;
  FForMs := AForMs;
end;

function TNeverWork.HasPending: Boolean;
begin
  Result := GetTickCount64 - FStarted < FForMs;
end;

function TNeverWork.Pump(ATimeoutMs: Cardinal): Boolean;
begin
  Sleep(ATimeoutMs);
  Result := True;
end;

procedure TNeverWork.Discard;
begin
end;

function TNeverWork.Mark: QWord;
begin
  Result := 0;
end;

procedure TNeverWork.DiscardFrom(AMark: QWord);
begin
end;

{ adds what the current engine holds of its limit; a block that engines share is none's }
procedure TBox.Count;
begin
  Inc(Counted, HeapUsedBytes + HeapChargedExternalBytes - HeapExternalBytes);
end;

{ what the engines of ABox's runs hold, and an attached one }
function Together(ABox: TBox; ARun: TGocciaSandboxRun): Int64;
var
  I: Integer;
begin
  ABox.Counted := 0;
  for I := 0 to ABox.Alive.Count - 1 do
    TGocciaSandboxRun(ABox.Alive[I]).Engine.Within(ABox.Count);
  while ARun.Parent <> nil do ARun := ARun.Parent;
  if ABox.Alive.IndexOf(ARun) < 0 then ARun.Engine.Within(ABox.Count);
  Result := ABox.Counted;
end;

{ an engine that has nothing to do with the sandbox, made, used and freed inside a call of a nested run's: more memory
  than the sandbox's programs have together }
procedure UseOther(ABox: TBox);
const
  OTHER_BYTES = 48 * 1024 * 1024;
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.MaxMemory := OTHER_BYTES;
    R := Engine.Run('/other.js', 'globalThis.kept = new Array(5000000).fill(1);');
    Check(R.Ok, 'an engine of the host''s own: ' + string(R.ErrorMessage));
    ABox.OtherLimit := Engine.Memory.LimitBytes;
    Check(ABox.OtherLimit = OTHER_BYTES, 'an engine of the host''s own has its own limit');
  finally
    Engine.Free;
  end;
end;

{ host(text): the function each run gets; its data is the run's own record }
procedure HostFunction(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var AResult: TGocciaHandle);
var
  D: TRunData;
  Root: IGocciaValues;
begin
  D := TRunData(AData);
  D.Box.Here('a host function');
  Inc(D.Box.Calls);
  if AValues.ToText(AArgs[0]) = 'other' then UseOther(D.Box);
  if AValues.ToText(AArgs[0]) = 'held' then D.Box.Most := Max(D.Box.Most, Together(D.Box, D.Run));
  if D.Box.CallsBack and (D.Depth > 0) then
  begin
    Root := D.Box.RootEngine.Values;
    Root.Release(Root.Call(Root.GetProperty(Root.GlobalObject, 'spin'), Root.Undefined, []));
  end;
  if (D.Box.Stopper <> nil) and (AValues.ToText(AArgs[0]) = 'there') then InterlockedExchange(D.Box.Stopper.There, 1);
  if (D.Box.Raises = 'function') and (D.Depth = D.Box.At) then raise EArgumentException.Create('the host function failed');
  if (D.Box.Raises = 'memory') and (D.Depth = D.Box.At) then raise EOutOfMemory.Create('the host has no memory');
  AResult := AValues.NewString(UnicodeString(IntToStr(D.Depth)));
end;

{ the function's engine is being freed: what it asks of the files is the host's own }
procedure FunctionGone(AData: Pointer);
var
  D: TRunData;
begin
  D := TRunData(AData);
  D.Box.Here('a clean-up');
  if D.Looks <> '' then
    Inc(D.Box.Found, Ord(D.Box.Host.Context.Fs.Exists(D.Looks)));
end;

constructor TBox.Create;
begin
  inherited Create;
  Lines := TStringList.Create;
  Alive := TList.Create;
  At := -1;
  Thread := GetCurrentThreadId;
  Host := TGocciaSandboxHost.Create(0, 0);
  Host.OnConfigureEngine := Configure;
  Host.OnRunEnded := RunEnded;
  Host.OnFormatFailure := FormatFailure;
  Write('/value.js', '({ a: [1, 2, { b: "c" }] });');
  Write('/loop.js', 'console.log("there"); ' + LOOP);
  Write('/throws.js', 'console.log("throwing"); throw new TypeError("from the script");');
end;

destructor TBox.Destroy;
begin
  Host.Free;
  Alive.Free;
  Lines.Free;
  Stopper.Free;
  inherited Destroy;
end;

procedure TBox.Here(const AWhat: string);
begin
  Check(GetCurrentThreadId = Thread, AWhat + ' is on another thread');
end;

procedure TBox.Configure(const ARun: TGocciaSandboxRun);
var
  Data: TRunData;
  F: TGocciaHandle;
  Profile: TLangProfile;
  Err: UnicodeString;
  Spent: EGocciaSandboxSetUpAbort;
  Module: UnicodeString;
begin
  Here('OnConfigureEngine');
  Inc(Configured);
  if ARun.Depth > Deepest then Deepest := ARun.Depth;
  Data := TRunData.Create;
  Data.Box := Self;
  Data.Run := ARun;
  Alive.Add(ARun);
  Data.Depth := ARun.Depth;
  Data.Looks := Looks;
  if ARun.TimeoutMilliseconds > 0 then Data.EndsAt := GetTickCount64 + QWord(ARun.TimeoutMilliseconds);
  ARun.Data := Data;
  ARun.LogLine := Line;
  ARun.Silent := Quiet;
  if (ARun.Parent = nil) and (Template = nil) then
  begin
    Profile := ARun.Engine.Profile;
    Profile.WhileLoop := True;
    ARun.Engine.Profile := Profile;
  end;
  { whenever it started, it has less time than its caller had, by the part that the caller keeps }
  if (ARun.Parent <> nil) and (ARun.Parent.TimeoutMilliseconds > 0) then
    Check((ARun.TimeoutMilliseconds > 0) and (ARun.Parent.TimeoutMilliseconds - ARun.TimeoutMilliseconds >=
      Min(250, ARun.Parent.TimeoutMilliseconds div 5)), Format('a run with %d ms gave its nested run %d ms',
      [ARun.Parent.TimeoutMilliseconds, ARun.TimeoutMilliseconds]));
  if ARun.Parent = nil then
  begin
    Root := ARun.Engine.CaptureAbortHandle;
    RootEngine := ARun.Engine;
    ARun.Engine.InstructionBudget := RootBudget;
    if (Raises = 'audit') or (Starts = 'sink') then ARun.Engine.AuditSink := Sink;
  end;
  if (NestedMemory <> 0) and (ARun.Depth > 0) then ARun.Engine.MaxMemory := Max(0, NestedMemory);
  if ARun.Depth = At then
  begin
    if MaxMemory > 0 then ARun.Engine.MaxMemory := MaxMemory;
    if Unlimited then
    begin
      ARun.Engine.TimeoutMs := NoLimit;
      ARun.Engine.MaxInstructions := NoLimit;
    end;
    if Short > 0 then ARun.Engine.TimeoutMs := Short;
    if (Budget <> nil) or Unbudgeted then ARun.Engine.InstructionBudget := Budget;
    if Relimits then ARun.Engine.LimitWithin(0, nil, nil);
    if Does = 'timer' then ARun.Engine.ExposeTimers := True;
    if StopSelf then Stopper.Handle := ARun.Engine.CaptureAbortHandle;
    if StopRootFirst then Root.Request;
    if Raises = 'configure' then raise EArgumentException.Create('the set-up failed');
  end;
  if Stopper <> nil then
  begin
    if Stopper.Handle = nil then Stopper.Handle := Root;
    if Stopper.Suspended and (ARun.Depth = At) then Stopper.Start;
  end;
  { values of the nested run's own engine, inside a call of its caller's }
  F := ARun.Engine.Values.NewFunction('host', 1, HostFunction, Data, FunctionGone);
  ARun.Engine.Values.DefineGlobal('host', F);
  ARun.Engine.Values.Release(F);
  if ARun.Depth <> At then Exit;
  if Does <> '' then Act(ARun);
  if Globals = nil then Exit;
  { a file of the machine's }
  SandboxHostReads(True);
  try
    if PauseMs > 0 then Sleep(PauseMs);
    for Module in Globals do
    begin
      if not ARun.Engine.InjectModuleGlobals(Module, Err) then Break;
      Inc(GlobalsDone);
    end;
    SetUpEnded := ARun.Engine.SetupAborted;
    if (SetUpEnded = gaNone) and (Err = '') then Exit;
    if ARun.Engine.SetupAborted = gaNone then raise Exception.Create('the globals: ' + string(Err));
    Spent := EGocciaSandboxSetUpAbort.Create(string(Err));
    Spent.Aborted := ARun.Engine.SetupAborted;
    raise Spent;
  finally
    SandboxHostReads(False);
  end;
end;

procedure TBox.Act(const ARun: TGocciaSandboxRun);
var
  R: TGocciaRunResult;
  Never: TNeverWork;
  Values: IGocciaValues;
  F: TGocciaHandle;
  Err: UnicodeString;
  Status: TGocciaValueStatus;
begin
  if PauseMs > 0 then Sleep(PauseMs);
  if Does = 'timer' then
  begin
    R := ARun.Engine.Start('/timer.js', 'setTimeout(() => host("fired"), 5000);');
    Check(R.Ok, 'a program with a timer: ' + string(R.ErrorMessage));
    DoneAs := ARun.Engine.RunPending(-1).Aborted;
    Exit;
  end;
  if Does = 'work' then
  begin
    Never := TNeverWork.Create(5000);
    try
      ARun.Engine.SetHostWork(Never);
      DoneAs := ARun.Engine.RunPending(-1).Aborted;
      ARun.Engine.SetHostWork(nil);
    finally
      Never.Free;
    end;
    Exit;
  end;
  { functions of the host's, which look at no limit of their own }
  Values := ARun.Engine.Values;
  F := Values.NewFunction('late', 0, HostFunction, ARun.Data);
  DoneAs := ARun.Engine.Call(F, Values.Undefined, []).Aborted;
  Status := gvsRefused;
  try
    Values.Call(F, Values.Undefined, []);
  except
    on E: EGocciaValueError do Status := E.Status;
  end;
  Check(Status = gvsTimeout, 'a call through the values after the time was over');
  Values.Release(F);
  Check(not ARun.Engine.InjectInlineGlobal('late', '1', Err) and (ARun.Engine.SetupAborted = gaTimeout),
    'a global was set after the time was over');
end;

{ a nested run that no script asked for: the caller is in the middle of whatever built-in led here }
procedure TBox.StartOwn(const AWhere: string);
var
  R: TExecResult;
begin
  if Starts <> AWhere then Exit;
  Starts := '';
  R := Host.Context.Shell.Exec('goccia /needs.js');
  Started := Trim(R.Output + R.ErrorOutput);
end;

{ what a run held is its caller's again when the host hears of its end }
procedure TBox.MakeAtEnd(AEngine: TGocciaEngine);
var
  V: IGocciaValues;
  F, Global: TGocciaHandle;
begin
  V := AEngine.Values;
  try
    F := V.NewNumber(MakesAtEnd);
    Global := V.GlobalObject;
    MadeAtEnd := string(V.ToText(V.Call(V.GetProperty(Global, 'spin'), V.Undefined, [F])));
  except
    on E: EGocciaValueError do MadeAtEnd := E.Message;
  end;
end;

procedure TBox.RunEnded(const ARun: TGocciaSandboxRun);
var
  D, Caller: TRunData;
  Now_: QWord;
begin
  Here('OnRunEnded');
  Alive.Remove(ARun);
  Check((ARun.Data <> nil) and (ARun.Engine = nil), 'a run ends after its engine is freed');
  Inc(Ended);
  D := TRunData(ARun.Data);
  Now_ := GetTickCount64;
  { its time began a little before it was configured }
  if (D.EndsAt > 0) and (Now_ + TELL_MS >= D.EndsAt) then
  begin
    Inc(Spent);
    if (D.NestedSpentAt > 0) and (D.EndsAt >= D.NestedSpentAt + TELL_MS) then
      Mute := Format('the run %d deep had %d ms to tell it', [D.Depth, D.EndsAt - D.NestedSpentAt]);
    if ARun.Parent <> nil then
    begin
      Caller := TRunData(ARun.Parent.Data);
      if Caller <> nil then Caller.NestedSpentAt := Now_;
    end;
  end;
  D.Free;
  if (MakesAtEnd > 0) and (ARun.Parent <> nil) then MakeAtEnd(ARun.Parent.Engine);
  if (Raises = 'ended') and (ARun.Depth = At) then raise EArgumentException.Create('the end failed');
end;

function TBox.TemplateFor(const ARun: TGocciaSandboxRun): TGocciaEngineTemplate;
begin
  Here('OnEngineTemplate');
  if (Raises = 'template') and (ARun.Depth = At) then raise EOutOfMemory.Create('no memory for the engine');
  Result := Template;
end;

function TBox.FormatFailure(const ARun: TGocciaSandboxRun; const AResult: TGocciaRunResult): string;
begin
  Here('OnFormatFailure');
  if (ARun.Depth = At) and AResult.HasInstructionCount then Reported := AResult.InstructionCount;
  if (Raises = 'format') and (ARun.Depth = At) then raise EArgumentException.Create('the format failed');
  Result := Format('%d: %s', [ARun.Depth, string(AResult.ErrorMessage)]);
end;

procedure TBox.Line(const AMethod, ALine: string);
begin
  Here('LogLine');
  Lines.Add(ALine);
  if (ALine = 'there') and (Stopper <> nil) then InterlockedExchange(Stopper.There, 1);
  if ALine = 'throwing' then StartOwn('line');
  if (Raises = 'line') and (ALine = 'throwing') then raise EArgumentException.Create('the console failed');
  if (Raises = 'values') and (ALine = 'asks') then
    TGocciaSandboxRun(Alive[0]).Engine.Values.ThrowError('TypeError', 'of the outermost run');
  if (Raises = 'room') and (Length(ALine) > 1000) then raise EHeapExternalMemoryLimit.Create('no room');
  if ALine = 'quiet from here' then TGocciaSandboxRun(Alive[Alive.Count - 1]).Silent := True;
end;

procedure TBox.Sink(const AEvent: TGocciaCapabilityAuditEvent);
begin
  Here('the audit sink');
  if Raises <> 'audit' then
  begin
    StartOwn('sink');
    Exit;
  end;
  raise Exception.Create('the sink is full');
end;

procedure TBox.Write(const APath, AText: string);
begin
  Host.Context.StoreFile(APath, TEncoding.UTF8.GetBytes(UnicodeString(AText)));
end;

function TBox.Run(const AText: string): TGocciaSandboxRunResult;
begin
  Configured := 0;
  Ended := 0;
  Spent := 0;
  Mute := '';
  Lines.Clear;
  Write('/main.js', AText);
  Result := Host.Run('/main.js');
end;

{ a file of the machine's with a module's text, by its path }
function ModuleFile(const ADir, AName, AText: string): UnicodeString;
var
  F: TStringList;
begin
  F := TStringList.Create;
  try
    F.Text := AText;
    F.SaveToFile(ADir + AName);
  finally
    F.Free;
  end;
  Result := UnicodeString(ADir + AName);
end;

function ModuleDir: string;
begin
  Result := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-sandbox-nesting-'));
end;

{ every engine is gone, and the host was told of each one that it configured }
procedure TBox.Released(const AWhat: string);
begin
  Check(Ended = Configured, Format('%s: %d of %d runs ended', [AWhat, Ended, Configured]));
  Check(EnginesOnThread = 0, Format('%s: %d engines are left', [AWhat, EnginesOnThread]));
end;

procedure Expect(ABox: TBox; const AText, AWant, AWhat: string);
var
  R: TGocciaSandboxRunResult;
begin
  R := ABox.Run(AText);
  Check(R.Ok, AWhat + ': ' + R.ErrorMessage);
  Check(TrimRight(R.Output) = AWant, AWhat + ': ' + TrimRight(R.Output) + ', not ' + AWant);
  ABox.Released(AWhat);
end;

{ ends as AKind with AMessage in its message ('': any), and the caller did not go on after its nested run }
procedure Ends(ABox: TBox; const AText: string; AKind: TGocciaSandboxFailureKind; const AMessage, AWhat: string);
var
  R: TGocciaSandboxRunResult;
begin
  R := ABox.Run(AText);
  Check(not R.Ok and (R.FailureKind = AKind), Format('%s: %s, %s', [AWhat, SandboxFailureKindName(R.FailureKind),
    R.ErrorMessage]));
  Check((AMessage = '') or (Pos(AMessage, R.ErrorMessage) > 0), AWhat + ': ' + R.ErrorMessage);
  Check(ABox.Lines.IndexOf('after') < 0, AWhat + ': the caller went on');
  ABox.Released(AWhat);
end;

{ ---- the runs ---- }

var
  GTemplate: TGocciaEngineTemplate;

procedure CheckRuns;
var
  Box: TBox;
  R: TGocciaSandboxRunResult;
begin
  Box := TBox.Create;
  try
    Box.Template := GTemplate;
    if GTemplate <> nil then Box.Host.OnEngineTemplate := Box.TemplateFor;
    Expect(Box, NEST + 'console.log(JSON.stringify(runScript("/value.js").result), host("x"));', '{"a":[1,2,{"b":"c"}]} 0',
      'a nested run''s value');
    Check(Box.Configured = 2, 'two engines');
    { the caller's own objects, built-ins and host function are as they were }
    Box.Write('/changes.js', 'Array.prototype.mine = "nested"; globalThis.kept = 1; console.log(host("x"));');
    Expect(Box, 'import { runScript } from "goccia"; const text = Array.from({ length: 5000 }, (_, i) => "t" + i); ' +
      'const all = text.join(); let out = ""; for (const i of [1, 2, 3]) out += runScript("/changes.js").stdout.trim(); ' +
      'console.log(out, [].mine, typeof kept, text.join() === all, host("x"));', '111 undefined undefined true 0',
      'the caller''s engine after nested runs');
    { a nested run that awaits, and files that both see }
    Box.Write('/writes.js', 'import fs from "fs"; const t = await Promise.resolve("later"); fs.writeFileSync("/out/t.txt", t); ' +
      'console.log(await Promise.all([1, 2].map(async (n) => n * 2)));');
    Expect(Box, NEST + 'import fs from "fs"; fs.mkdirSync("/out"); const r = runScript("/writes.js"); ' +
      'console.log(r.stdout.trim(), fs.readFileSync("/out/t.txt", "utf8"));', '[ 2, 4 ] later', 'an async nested run');
    { its error and its own error object }
    Expect(Box, NEST + 'const r = runScript("/throws.js"); console.log(r.ok, r.failureKind, r.stdout.trim());',
      'false script-error throwing', 'a nested run''s error');
    { 32 deep, and the one that asks for more ends at the limit, past its handlers }
    Box.Write('/deep.js', NEST + 'let r; try { r = runScript("/deep.js"); } catch { console.log("caught"); } ' +
      'console.log(r.failureKind, r.stderr.trim());');
    Box.Deepest := 0;
    R := Box.Run(NEST + 'console.log(runScript("/deep.js").ok);');
    Check(R.Ok and (TrimRight(R.Output) = 'true'), 'the nesting limit: ' + R.Output + R.ErrorMessage);
    {$IFDEF CPU32}
    { or, if that comes first, once the process has no address space for another engine's stacks: a limit too }
    Check((Box.Deepest >= 8) and (Box.Deepest <= MAX_RUN_SCRIPT_DEPTH), Format('nested %d deep', [Box.Deepest]));
    Check(Copy(Box.Lines[0], 1, 15) = 'resource-limit ', 'the nesting limit: ' + Box.Lines[0]);
    {$ELSE}
    Check(Box.Deepest = MAX_RUN_SCRIPT_DEPTH, Format('nested %d deep', [Box.Deepest]));
    Check(Box.Lines[0] = 'resource-limit sandbox runScript nesting limit exceeded', 'the nesting limit: ' + Box.Lines[0]);
    {$ENDIF}
    Box.Released('the nesting limit');
  finally
    Box.Free;
  end;
end;

{ ---- stops and limits ---- }

procedure CheckStops;
var
  Box: TBox;
  Depth: Integer;
  R: TGocciaSandboxRunResult;
  Dir: string;

  procedure NewStopper;
  begin
    FreeAndNil(Box.Stopper);
    Box.Stopper := TStopper.Create(True);
  end;

begin
  Box := TBox.Create;
  try
    Box.Write('/1.js', NEST + 'runScript("/loop.js"); console.log("after");');
    Box.Write('/2.js', NEST + 'runScript("/1.js"); console.log("after");');
    { the root's handle, while a run 1 to 3 deep executes }
    for Depth := 1 to 3 do
    begin
      NewStopper;
      Box.At := Depth;
      Ends(Box, NEST + 'runScript("' + Format('/%d.js', [Depth - 1]).Replace('/0.js', '/loop.js') + '"); console.log("after");',
        sfkHostError, '', Format('a stop %d deep', [Depth]));
      Check(Box.Lines.IndexOf('there') = 0, 'the nested run was there');
      Box.Stopper.WaitFor;
    end;
    { while a nested run's module of globals is evaluated }
    NewStopper;
    Box.At := 1;
    Dir := ModuleDir;
    try
      Box.Globals := [ModuleFile(Dir, 'given.js', 'host("there"); ' + LOOP + ' export const given = 1;')];
      Ends(Box, NEST + 'runScript("/value.js"); console.log("after");', sfkHostError, '', 'a stop during a nested set-up');
    finally
      RemoveTempTree(Dir);
    end;
    Check(Box.Stopper.There = 1, 'the nested set-up was there');
    Box.Stopper.WaitFor;
    Box.Globals := nil;
    { a nested run's own handle ends that run alone }
    NewStopper;
    Box.StopSelf := True;
    Box.At := 1;
    Expect(Box, NEST + 'const r = runScript("/loop.js"); console.log(r.ok, r.failureKind);', 'false host-error',
      'a nested run''s own stop');
    Box.Stopper.WaitFor;
    FreeAndNil(Box.Stopper);
    Box.StopSelf := False;
    { a stop asked for before the nested program starts }
    Box.StopRootFirst := True;
    Ends(Box, NEST + 'runScript("/loop.js"); console.log("after");', sfkHostError, '', 'a stop before the nested run');
    Check(Box.Lines.Count = 0, 'the nested run did not start');
    Box.StopRootFirst := False;
    { the next run is stopped by nothing }
    Expect(Box, NEST + 'console.log(runScript("/value.js").ok);', 'true', 'a run after the stops');

    { the limits: each ends the nested run, and what the caller may still do is its own }
    Box.Host.TimeoutMilliseconds := SHORT_MS;
    R := Box.Run(NEST + 'const r = runScript("/loop.js"); console.log(r.failureKind);');
    Check((Pos('timeout', R.Output) > 0) or (R.FailureKind = sfkTimeout), 'the nested deadline: ' + R.Output + R.ErrorMessage);
    Box.Released('the nested deadline');
    Box.Host.TimeoutMilliseconds := 0;
    Box.Host.MaxInstructions := 5000000;
    Expect(Box, NEST + 'const r = runScript("/loop.js"); console.log(r.failureKind);', 'resource-limit',
      'the nested instruction limit');
    Box.Host.MaxInstructions := 0;
    Box.MaxMemory := 32 * 1024 * 1024;
    Box.Write('/grows.js', 'const a = []; while (true) try { a.push(new Array(1000).fill(a.length)); } catch {}');
    Expect(Box, NEST + 'const mine = Array.from({ length: 1000 }, (_, i) => ({ i })); const r = runScript("/grows.js"); ' +
      'console.log(r.failureKind, mine.every((o, i) => o.i === i));', 'resource-limit true', 'the nested memory limit');
    Box.MaxMemory := 0;
  finally
    Box.Free;
  end;
end;

{ ---- the memory limit of a program holds for it and its nested runs together ---- }

procedure CheckMemory;
const
  MB = 1024 * 1024;
  { what an engine may hold past its limit: the least room of its nursery }
  NURSERY = 64 * 1024;
  { a list that grows: until the engine refuses, or to half of what the run may hold }
  FULL = 'let held = []; try { while (true) held.push(new Array(1000).fill(held.length)); } catch {} ';
  HALF = 'let held = []; while (Goccia.gc.bytesAllocated < Goccia.gc.maxBytes / 2) held.push(new Array(1000).fill(1)); ';
var
  Box: TBox;
  Engine: TGocciaEngine;
  E: TGocciaRunResult;
  Limit: Int64;
  Megabytes, Times, I: Integer;
  Profile: TLangProfile;
  F: TGocciaHandle;
  Settings: TGocciaHostSettings;
  Compiled: Boolean;

  { a nested run of the attached engine ends by AHow, and the engine has its whole limit again }
  procedure Restores(const AHow, AFile: string);
  var
    Ended: string;
  begin
    Box.Raises := AHow;
    Box.Configured := 0;
    if AHow = 'stop' then
    begin
      Box.Stopper := TStopper.Create(True);
      Box.StopSelf := True;
    end;
    if AHow = 'timeout' then Engine.TimeoutMs := SHORT_MS;
    if AHow = 'instructions' then Engine.MaxInstructions := 1000000;
    try
      { a name of its own each: the engine has the module of a name that ran }
      E := Engine.Run('/ends by ' + AHow + '.js', NEST + 'runScript("' + AFile + '");');
      Ended := string(E.ErrorMessage);
    except
      on X: Exception do Ended := X.Message;
    end;
    Check(Box.Configured = Ord((AFile <> '/none.js') and (AHow <> 'template')), Format('a nested run that ends by %s: %d runs, %s',
      [AHow, Box.Configured, Ended]));
    if Box.Stopper <> nil then Box.Stopper.WaitFor;
    FreeAndNil(Box.Stopper);
    Box.StopSelf := False;
    Box.Raises := '';
    Engine.TimeoutMs := 0;
    Engine.MaxInstructions := 0;
    E := Engine.Run('/limit after ' + AHow + '.js', UnicodeString(Format('if (Goccia.gc.maxBytes !== %d) throw new Error(Goccia.gc.maxBytes);',
      [Limit])));
    Check(E.Ok and (Engine.Memory.LimitBytes = Limit) and (Box.Alive.Count = 0),
      Format('the limit after a nested run that ended by %s: %s', [AHow, string(E.ErrorMessage)]));
  end;

  procedure Within(const AWhat: string);
  begin
    WriteLn(Format('  %s: %d runs, %d KB of %d KB together', [AWhat, Box.Configured, Box.Most div 1024, Limit div 1024]));
    Check((Box.Most > Limit div 2) and (Box.Most <= Limit + (Box.Deepest + 1) * NURSERY),
      Format('%s: %d of %d bytes together at depth %d', [AWhat, Box.Most, Limit, Box.Deepest]));
    Box.Most := 0;
    Box.Deepest := 0;
  end;

begin
  Times := IfThen(Verified, 2, 12);
  Box := TBox.Create;
  Engine := nil;
  try
    Box.At := 0;
    { each run takes half of what it was given, calls the next one, and holds what it has until that has returned }
    Box.Write('/half.js', NEST + HALF + 'host("held"); const r = runScript("/half.js"); ' +
      'console.log(r.failureKind, held.length > 0);');
    { what a program reads no more is garbage: each reads what it holds after the call that shall not have the room }
    Box.Write('/full.js', NEST + FULL + 'host("held");');
    Box.Write('/pass.js', NEST + 'const r = runScript("/pass.js"); if (r.failureKind !== "none") console.log(r.failureKind);');
    Box.Write('/buffer.js', 'console.log(new ArrayBuffer(15 * 1024 * 1024).byteLength);');
    Box.Write('/one.js', 'host("held");');
    for Megabytes in TArray<Integer>.Create(16, 64) do
    begin
      if Verified and (Megabytes > 16) then Break;
      Limit := Int64(Megabytes) * MB;
      Box.MaxMemory := Limit;
      { how deep programs go that hold nothing: beyond the depths that programs use }
      Box.Run(NEST + 'runScript("/pass.js");');
      WriteLn(Format('  %d MB: %d runs inside each other', [Limit div MB, Box.Configured]));
      Check((Box.Configured > 5) and (Trim(Box.Lines.Text) = 'resource-limit'), Format('%d MB: %d runs inside each other, %s',
        [Limit div MB, Box.Configured, Box.Lines.CommaText]));
      Box.Released('empty runs');
      Box.Deepest := 0;
      Expect(Box, NEST + HALF + 'console.log(runScript("/half.js").failureKind, held.length > 0);', 'none true', 'each run holds half');
      { the last one has no room, and its caller says so }
      Check((Box.Configured > 2) and (Box.Lines[0] = 'resource-limit true'), Format('%d runs that hold half: %s',
        [Box.Configured, Box.Lines.CommaText]));
      Within('each run holds half');
      { less is left than an engine needs: the caller learns it, frees what it holds and goes on }
      Expect(Box, NEST + FULL + 'held.length -= 50; host("held"); const first = runScript("/one.js").failureKind; ' +
        'const holds = held.length > 0; held = null; console.log(first, holds, runScript("/value.js").ok);',
        'resource-limit true true', 'nothing is left');
      Within('nothing is left');
      { one after another, each has all that its caller does not hold, and the caller has it again }
      Expect(Box, NEST + 'const kinds = new Set(); for (const n of Array(' + IntToStr(Times) + ').keys()) kinds.add(runScript("/full.js").failureKind); ' +
        HALF + 'host("held"); console.log([...kinds].join(), held.length > 0);', 'none true', 'runs that fill the memory');
      Within('runs that fill the memory');
    end;
    Limit := 32 * MB;
    Box.MaxMemory := Limit;
    { an engine that the host makes during a nested run is under none of its limits, nor counted there }
    Box.Write('/other.js', 'const before = Goccia.gc.maxBytes; host("other"); console.log(before === Goccia.gc.maxBytes, ' +
      'new ArrayBuffer(24 * 1024 * 1024).byteLength);');
    Expect(Box, NEST + 'console.log(runScript("/other.js").stdout.trim());', 'true 25165824', 'an engine beside the sandbox');
    Check(Box.OtherLimit > Limit, 'the host''s own engine did not run');
    { OnConfigureEngine can lower what a nested run gets, and not raise it }
    Box.NestedMemory := 1024 * MB;
    Expect(Box, NEST + HALF + 'console.log(runScript("/full.js").failureKind);', 'none', 'a nested run with a higher limit');
    Within('a nested run with a higher limit');
    { 0 stands for the default, which is far above }
    Box.NestedMemory := -1;
    Expect(Box, NEST + HALF + 'console.log(runScript("/full.js").failureKind);', 'none', 'a nested run without a limit');
    Within('a nested run without a limit');
    Box.NestedMemory := 4 * MB;
    Expect(Box, NEST + 'console.log(runScript("/buffer.js").ok);', 'false', 'a nested run with a lower limit');
    Box.NestedMemory := 0;
    { a block that engines share counts once }
    Expect(Box, NEST + 'const shared = new SharedArrayBuffer(12 * 1024 * 1024); ' +
      'console.log(runScript("/buffer.js").stdout.trim(), shared.byteLength);', '15728640 12582912', 'a shared block');
    { a function of the caller's that the nested run calls through the host has all that is free, a program that it
      starts too, and what it keeps is taken off the nested run's memory }
    for Compiled := False to True do
    begin
      Box.Host.CompileRuns := Compiled;
      Box.CallsBack := True;
      Box.Write('/back.js', NEST + 'host("back"); host("held"); const kind = (() => { try { return new ArrayBuffer(22 * 1024 * 1024) && ' +
        '"fits"; } catch (e) { return e.name; } })(); console.log(kind, new ArrayBuffer(10 * 1024 * 1024).byteLength);');
      Expect(Box, NEST + 'let kept = null; globalThis.spin = () => { kept ??= [new Array(1200000).fill(1), ' +
        'runScript("/buffer.js", { sandbox: true, copy: ["/buffer.js"] }).stdout.trim()]; }; ' +
        'console.log(runScript("/back.js").stdout.trim(), kept[0].length, kept[1]);', 'RangeError 10485760 1200000 ' +
        '15728640', 'a call back into the caller');
      Box.Most := 0;
      { and nothing when the nested run holds the rest }
      Box.Write('/full-back.js', NEST + FULL + 'host("held"); console.log(held.length);');
      Expect(Box, NEST + 'const kept = []; globalThis.spin = () => { try { for (const n of Array(200).keys()) ' +
        'kept.push(new Array(10000).fill(n)); } catch {} host("held"); }; runScript("/full-back.js"); ' +
        'console.log(kept.length < 40);', 'true', 'a call back into the caller with nothing left');
      Within('a call back into the caller with nothing left');
      Box.CallsBack := False;
    end;
    Box.Host.CompileRuns := False;
    { the text that a run prints counts for as long as it runs, and is its caller's then: what fits is kept }
    Box.Write('/prints.js', 'const line = "x".repeat(500000); for (const n of Array(12).keys()) console.log(line);');
    Expect(Box, NEST + FULL + 'held.length -= 800; const r = runScript("/prints.js"); const holds = held.length > 0; ' +
      'held = null; console.log(r.failureKind, r.stdout.length > 500000, r.stdout.length < 6000000, holds, ' +
      'runScript("/prints.js").stdout.length > 6000000);', 'resource-limit true true true true', 'a text that does not fit');
    { an engine from a template shares the limit, with what it has from the template }
    Settings := DefaultHostSettings;
    Settings.ExposeTimers := False;
    Settings.Sandbox := True;
    Box.Write('/block.js', NEST + 'const held = new Array(Math.floor(Goccia.gc.maxBytes / 20)).fill(1); host("held"); ' +
      'const r = runScript("/block.js"); if (r.failureKind !== "none") console.log(r.failureKind, held.length > 0);');
    Box.Host.OnEngineTemplate := Box.TemplateFor;
    Box.Template := TGocciaEngineTemplate.Create(Settings);
    try
      Expect(Box, NEST + 'console.log(runScript("/block.js").failureKind);', 'none', 'runs from a template');
      Check((Box.Configured > 2) and (Box.Lines[0] = 'resource-limit true'), Format('%d runs from a template: %s',
        [Box.Configured, Box.Lines.CommaText]));
      Within('runs from a template');
    finally
      Box.Host.OnEngineTemplate := nil;
      FreeAndNil(Box.Template);
    end;

    { an engine of the host's: its limit is that of its scripts and of the runs that they start }
    Engine := TGocciaEngine.Create;
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    Engine.MaxMemory := Limit;
    Box.Host.Attach(Engine);
    E := Engine.Run('/entry.js', NEST + HALF + 'const r = runScript("/half.js"); ' +
      'if (r.failureKind !== "none") throw new Error(r.failureKind); const kind = () => runScript("/full.js").failureKind; ' +
      'globalThis.fills = () => { if (kind() !== "none") throw new Error(kind()); };');
    Check(E.Ok, 'an attached engine: ' + string(E.ErrorMessage));
    Within('an attached engine');
    F := Engine.Values.GetProperty(Engine.Values.GlobalObject, 'fills');
    for I := 1 to Min(5, Times) do
    begin
      E := Engine.Call(F, Engine.Values.Undefined, []);
      Check(E.Ok, 'a call of an attached engine: ' + string(E.ErrorMessage));
      Within('a call of an attached engine');
    end;
    Engine.Values.Release(F);
    { however a nested run ends }
    Box.At := 1;
    Box.Write('/calls.js', 'host("x");');
    Box.Write('/leaves.js', 'import fs from "fs"; fs.existsSync("../../../value.js");');
    Restores('its script''s error', '/throws.js');
    Restores('a file that is not there', '/none.js');
    Restores('line', '/throws.js');
    Restores('function', '/calls.js');
    Restores('memory', '/calls.js');
    Restores('configure', '/value.js');
    Restores('ended', '/value.js');
    Restores('stop', '/loop.js');
    Restores('timeout', '/loop.js');
    Restores('instructions', '/loop.js');
    Restores('the memory limit', '/full.js');
    Engine.AuditSink := Box.Sink;
    Restores('audit', '/leaves.js');
    Engine.AuditSink := nil;
    Box.Host.OnEngineTemplate := Box.TemplateFor;
    Restores('template', '/value.js');
  finally
    Engine.Free;
    Box.Free;
  end;
end;

{ the limit holds for cells of any size: arrays of 130 elements take 1,032 bytes in the nursery and 2,048 in old space,
  so what an engine holds grows when a collection moves them while it waits. The engine that has the thread may not have
  taken those bytes by then, and gets all that is left. How full the nursery of the one that waits is depends on the
  limit, so the programs run under many }
procedure CheckRounding;
const
  FIRST_LIMIT = 12 * 1024 * 1024;
  { no multiple of a page or of the nursery }
  LIMIT_STEP = 1013 * 1024;
  { what the cells in the least room of a nursery (NURSERY_MIN_ROOM) can take in old space }
  NURSERY = 128 * 1024;
  KEEP = 'let kept = null; const keep = () => { kept = { kept, values: new Array(130).fill(0) }; }; ';
  THIRD = 'while (Goccia.gc.bytesAllocated < Goccia.gc.maxBytes / 3) keep(); ';
  FILL = 'try { while (true) keep(); } catch {} host("held"); ';
  READ = 'console.log(kept !== null);';
var
  Box: TBox;
  Back: Boolean;
  I, Failed: Integer;
  Limit, Room, Least, Highest: Int64;
  What: string;
begin
  Box := TBox.Create;
  try
    Box.At := 0;
    for Back := False to True do
    begin
      Box.CallsBack := Back;
      Failed := 0;
      Least := High(Int64);
      Highest := Low(Int64);
      if Back then
        { the nested run waits for its caller's function, which takes the rest, and goes on }
        Box.Write('/odd.js', KEEP + THIRD + 'host("x"); ' + FILL + READ)
      else
        Box.Write('/odd.js', KEEP + FILL + READ);
      What := BoolToStr(Back, 'a call back into the caller', 'a nested run') + ' beside arrays of 130 elements';
      for I := 0 to IfThen(Verified, 1, 15) do
      begin
        Limit := FIRST_LIMIT + Int64(I) * LIMIT_STEP;
        Box.MaxMemory := Limit;
        Box.Most := 0;
        Box.Deepest := 0;
        if Back then
          Expect(Box, NEST + KEEP + 'globalThis.spin = () => { ' + FILL + '}; runScript("/odd.js"); ' + READ, 'true', What)
        else
          Expect(Box, NEST + KEEP + THIRD + 'runScript("/odd.js"); ' + READ, 'true', What);
        Room := Limit - Box.Most;
        Least := Min(Least, Room);
        Highest := Max(Highest, Room);
        if Abs(Room) > (Box.Deepest + 1) * NURSERY then Inc(Failed);
      end;
      WriteLn(Format('  %s: from %d to %d bytes left of the limit', [What, Least, Highest]));
      Check(Failed = 0, Format('%s: %d limits passed, or refused with room left: from %d to %d bytes left', [What, Failed,
        Least, Highest]));
    end;
  finally
    Box.Free;
  end;
end;

type
  { a host that keeps what its engine's scripts print, and what they give its function }
  TKeeper = class
  public
    Engine: TGocciaEngine;
    Kept: TStringList;
    procedure Line(const AMethod, ALine: UnicodeString);
  end;

procedure TKeeper.Line(const AMethod, ALine: UnicodeString);
begin
  Engine.ChargeHostMemory(Length(ALine) * SizeOf(WideChar));
  Kept.Add(ALine);
end;

procedure KeepText(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var AResult: TGocciaHandle);
begin
  TKeeper(AData).Line('keep', AValues.ToText(AArgs[0]));
end;

{ text that is kept until a run ends counts against the run's memory limit }
procedure CheckPrinted;
const
  MB = 1024 * 1024;
  LONG = 'const s = "x".repeat(500000); ';
  LOOPED = 'for (const n of Array(100).keys()) console.log(s); console.log("after");';
  { 1 MB each: no more than 16 fit }
  CAUGHT = 'let n = 0; try { while (true) { console.log(s); n++; } } catch (e) { console.log(e.name, n > 5 && n < 17); }';
var
  Box: TBox;
  Keeper: TKeeper;
  Compiled: Boolean;
  R: TGocciaSandboxRunResult;
  E: TGocciaRunResult;
  Profile: TLangProfile;
  F: TGocciaHandle;

  procedure Refuses(ABytes: Int64; const AWhen: string);
  var
    Refused: Boolean;
  begin
    Refused := False;
    try
      Keeper.Engine.ChargeHostMemory(ABytes);
    except
      on EHeapExternalMemoryLimit do
        Refused := True;
    end;
    Check(Refused, 'a charge over the limit, ' + AWhen);
  end;

begin
  Box := TBox.Create;
  Keeper := TKeeper.Create;
  try
    Box.At := 0;
    Box.MaxMemory := 16 * MB;
    for Compiled := False to True do
    begin
      Box.Host.CompileRuns := Compiled;
      { the program that the host started, whose text up to there is in the result }
      R := Box.Run(LONG + LOOPED);
      Check(not R.Ok and (R.FailureKind = sfkResourceLimit), 'text without end: ' + SandboxFailureKindName(R.FailureKind));
      Check((Length(R.Output) > 2500000) and (Length(R.Output) < 8 * MB) and (Copy(R.Output, 1, 3) = 'xxx'),
        Format('text without end: %d characters', [Length(R.Output)]));
      Check(Box.Lines.IndexOf('after') < 0, 'text without end: the program went on');
      Box.Released('text without end');
      R := Box.Run(LONG + CAUGHT);
      Check(R.Ok and (Copy(R.Output, Length(TrimRight(R.Output)) - 14, 15) = 'RangeError true'), 'a refused line that is caught: ' +
        R.ErrorMessage + Copy(R.Output, Length(R.Output) - 40, 41));
      { characters that take three bytes each where they are kept }
      R := Box.Run('const s = "\u20ac".repeat(500000); ' + LOOPED);
      Check((R.FailureKind = sfkResourceLimit) and (Length(R.Output) > 2000000) and (Length(R.Output) < 8 * MB),
        Format('text outside ASCII without end: %d bytes', [Length(R.Output)]));
      { short lines, and empty ones }
      Ends(Box, 'while (true) console.log("");', sfkResourceLimit, 'memory limit exceeded', 'empty lines without end');
      { a nested run, with what its caller holds, and the caller's room again after it }
      Box.Write('/prints.js', LONG + LOOPED);
      Expect(Box, NEST + 'const held = new Array(500000).fill(1); const [a, b] = [1, 2].map(() => { ' +
        'const r = runScript("/prints.js"); return r.failureKind + " " + (r.stdout.length > 1000000 && r.stdout.length < 6000000); }); ' +
        'console.log(a, b, held.length);', 'resource-limit true resource-limit true 500000', 'text of a nested run');
      Box.Write('/prints.js', LONG + CAUGHT);
      Expect(Box, NEST + 'console.log(runScript("/prints.js").stdout.trim().slice(-15));', 'RangeError true',
        'a refused line that a nested run catches');
      { no text is kept }
      Box.Quiet := True;
      Expect(Box, LONG + 'for (const n of Array(100).keys()) console.log(s);', '', 'text that is not kept');
      Box.Quiet := False;
      { nothing is counted for a line that the host's own LogLine refuses, nor kept once it has set Silent }
      Box.Raises := 'room';
      Expect(Box, LONG + 'let refused = 0; for (const n of Array(100).keys()) { try { console.log(s); } catch (e) { ' +
        'if (e.name === "RangeError") refused++; } } console.log(refused);', '100', 'lines that LogLine refuses');
      Box.Raises := '';
      Expect(Box, LONG + 'console.log("kept"); console.log("quiet from here"); for (const n of Array(100).keys()) ' +
        'console.log(s);', 'kept', 'a host that wants no more text');
      { an error of the outermost engine's that LogLine lets out: thrown as it is there, and in a nested run as one of
        that run's own }
      Box.Raises := 'values';
      Box.Write('/asks.js', 'try { console.log("asks"); } catch (e) { ' +
        'console.log(e.name, e.message, e instanceof Error, e instanceof TypeError); }');
      Expect(Box, 'try { console.log("asks"); } catch (e) { console.log(e.name, e.message, e instanceof TypeError); }',
        'TypeError of the outermost run true', 'an error of the engine''s that LogLine raises');
      Expect(Box, NEST + 'console.log(runScript("/asks.js").stdout.trim());', 'Error TypeError: of the outermost run true false',
        'an error of the caller''s that LogLine raises for a nested run');
      Box.Raises := '';
    end;
    { a host of its own }
    Keeper.Kept := TStringList.Create;
    Keeper.Engine := TGocciaEngine.Create;
    Keeper.Engine.MaxMemory := 16 * MB;
    Keeper.Engine.OnConsole := Keeper.Line;
    { before the first run, and between runs, the limit is the one that is set then }
    Refuses(17 * MB, 'before the first run');
    Keeper.Engine.MaxMemory := 32 * MB;
    Keeper.Engine.ChargeHostMemory(17 * MB);
    Refuses(17 * MB, 'before the first run, under twice the limit');
    Keeper.Engine.Free;
    Keeper.Engine := TGocciaEngine.Create;
    Keeper.Engine.MaxMemory := 16 * MB;
    Keeper.Engine.OnConsole := Keeper.Line;
    Profile := Keeper.Engine.Profile;
    Profile.WhileLoop := True;
    Keeper.Engine.Profile := Profile;
    E := Keeper.Engine.Run('/prints.js', LONG + CAUGHT);
    Check(E.Ok and (Keeper.Kept[Keeper.Kept.Count - 1] = 'RangeError true'), 'a host that keeps the lines: ' +
      string(E.ErrorMessage));
    F := Keeper.Engine.Values.NewFunction('keep', 1, KeepText, Keeper);
    Keeper.Engine.Values.DefineGlobal('keep', F);
    Keeper.Engine.Values.Release(F);
    E := Keeper.Engine.Run('/keeps.js', 'try { while (true) keep(s); } catch (e) { keep(e.name); }');
    Check(E.Ok and (Keeper.Kept[Keeper.Kept.Count - 1] = 'RangeError'), 'a function of the host''s that keeps text: ' +
      string(E.ErrorMessage));
    { a lower limit from now on }
    Keeper.Engine.MaxMemory := 8 * MB;
    Refuses(1, 'between runs');
  finally
    Keeper.Engine.Free;
    Keeper.Kept.Free;
    Keeper.Free;
    Box.Free;
  end;
end;

type
  { what a host's callback does between a charge that is refused and its end }
  TAfterwards = (awNothing, awString, awBytes, awGlobal, awCharge, awOwnError, awDrop, awDropAndRefuse,
    awDropAndMake);

  TCharger = class
  public
    Engine: TGocciaEngine;
    Afterwards: TAfterwards;
    Bytes: Integer;
    procedure Line(const AMethod, ALine: UnicodeString);
  end;

procedure TCharger.Line(const AMethod, ALine: UnicodeString);
var
  V: IGocciaValues;
  Large: TBytes;
begin
  try
    Engine.ChargeHostMemory(Bytes);
  except
    on E: EHeapExternalMemoryLimit do
    begin
      V := Engine.Values;
      case Afterwards of
        awString: V.Release(V.NewString(UnicodeString(StringOfChar('l', 2500))));
        awBytes: V.Release(V.NewBytes(TBytes.Create(1, 2, 3)));
        awGlobal: V.DefineGlobal('logged', V.NewNumber(1));
        awCharge: Engine.ChargeHostMemory(10);
        awOwnError:
        begin
          V.Release(V.NewString(UnicodeString(StringOfChar('l', 2500))));
          { the run ends: nothing is thrown }
          if CountHostRefusal(E.Refusal) then Exit;
          V.ThrowError('RangeError', 'the shelf is full');
        end;
        awDrop: Exit;
        awDropAndRefuse: raise EHeapExternalMemoryLimit.Create('no room');
        awDropAndMake:
        begin
          { a value that does not fit either, whose error the callback drops too }
          try
            SetLength(Large, Bytes);
            V.Release(V.NewBytes(Large));
          except
          end;
          Exit;
        end;
      end;
      raise;
    end;
  end;
end;

procedure ChargeText(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var AResult: TGocciaHandle);
begin
  TCharger(AData).Line('keepText', AValues.ToText(AArgs[0]));
end;

{ a refused charge that reaches the script is one of the eight that end its run (ADR 0423), whatever the callback did
  before it let the error out; one that the callback handles itself is none, neither then nor at a later error. A value
  that the engine refuses to make for the callback is one, whoever drops its error }
procedure CheckRefusedCharges;
const
  { with charges of 50,000 bytes, and room for what a callback makes itself: 40,000 to 90,000 bytes are left }
  FULL = 'globalThis.room = new ArrayBuffer(40000); for (const i of Array(1000).keys()) { try { keepText(""); } ' +
    'catch { break; } } globalThis.room = null;';
  CALLS: array[0..4] of string = ('console.log("a")', 'keepText("a")', 'console.log("x".repeat(i % 2 ? 1000 : 200))',
    'keepText("x".repeat(i % 2 ? 1000 : 200))', '[1].map(() => keepText("a"))');
var
  Charger: TCharger;
  After: TAfterwards;
  Call, Rounds: Integer;
  Collect, What: string;
  R: TGocciaRunResult;
  F: TGocciaHandle;
begin
  Charger := TCharger.Create;
  try
    for Call := 0 to High(CALLS) do
    begin
      for After := Low(TAfterwards) to High(TAfterwards) do
      begin
        { console.log's host has no error of its own to throw }
        if (After = awOwnError) and (Pos('console', CALLS[Call]) = 1) then Continue;
        for Rounds := 0 to 3 do
        begin
          { that seven leave the run going does not depend on what the callback does }
          if (Rounds < 2) and not (After in [awNothing, awDrop, awDropAndRefuse]) then Continue;
          if Odd(Rounds) then Collect := 'Goccia.gc();' else Collect := '';
          Charger.Engine := TGocciaEngine.Create;
          try
            Charger.Engine.MaxMemory := 16 * 1024 * 1024;
            Charger.Engine.ResultForm := grfString;
            Charger.Engine.OnConsole := Charger.Line;
            F := Charger.Engine.Values.NewFunction('keepText', 1, ChargeText, Charger);
            Charger.Engine.Values.DefineGlobal('keepText', F);
            Charger.Engine.Values.Release(F);
            Charger.Afterwards := awNothing;
            Charger.Bytes := 50000;
            R := Charger.Engine.Run('/fills.js', UnicodeString(FULL));
            Check(R.Ok, 'a host that keeps until it is refused: ' + string(R.ErrorMessage));
            Charger.Afterwards := After;
            Charger.Bytes := 100000;
            { seven leave the run going, and an eighth ends it; a charge that is dropped, or refused by the host alone,
              never does }
            if After in [awDrop, awDropAndRefuse, awDropAndMake] then What := '40'
            else if Rounds < 2 then What := '7' else What := '8';
            R := Charger.Engine.Run('/asks.js', UnicodeString(Format('{ let n = 0; for (const i of Array(%s).keys()) { ' +
              'try { %s; } catch (e) { if (e instanceof RangeError) n++; %s } } n; }', [What, CALLS[Call], Collect])));
            if (What = '8') or (After = awDropAndMake) then
              Check(R.Aborted = gaMemoryLimit, Format('%s, %s %s times, after %d: %s %s', [CALLS[Call], Collect, What, Ord(After),
                string(R.ResultText), string(R.ErrorMessage)]))
            else
              Check(R.Ok and ((R.ResultText = UnicodeString(What)) or ((After = awDrop) and (R.ResultText = '0'))),
                Format('%s, %s %s times, after %d: %s %s', [CALLS[Call], Collect, What, Ord(After), string(R.ResultText),
                string(R.ErrorMessage)]));
          finally
            FreeAndNil(Charger.Engine);
          end;
        end;
      end;
    end;
  finally
    Charger.Free;
  end;
end;

{ a refusal means that the memory is in use: an engine that waits is collected before that }
procedure CheckGarbage;
const
  MB = 1024 * 1024;
  { objects that the engine that waits still has afterwards }
  MINE = 'const mine = Array.from({ length: 1000 }, (_, i) => ({ i })); const whole = () => mine.every((o, i) => o.i === i); ';
var
  Box: TBox;
  Large, Compiled: Boolean;
  Drops, Drop, Needs, What: string;
  Room: Integer;
begin
  Box := TBox.Create;
  try
    Box.At := 0;
    for Large := False to not Verified do
      for Compiled := False to True do
      begin
        Box.Host.CompileRuns := Compiled;
        { three quarters of the limit are garbage of the caller's, and the nested run needs half of it, of each kind of
          memory }
        Room := IfThen(Large, 64, 16) * MB;
        Box.MaxMemory := Room;
        What := Format('%d MB', [Room div MB]);
        Drops := Format('let held = new Array(%d).fill(1); held = null; ', [Room div 32 * 3]);
        for Needs in TArray<string>.Create(
          Format('new ArrayBuffer(%d)', [Room div 2]),
          Format('Array.from({ length: %d }, () => new Array(1000).fill(1))', [Room div 16000]),
          Format('new Array(%d).fill(1)', [Room div 16]),
          Format('"ab".repeat(%d)', [Room div 8]),
          Format('Object.fromEntries(Array.from({ length: %d }, (_, i) => ["name" + i, i]))', [Room div 500])) do
        begin
          Box.Write('/needs.js', 'const held = ' + Needs + '; console.log(typeof held);');
          Expect(Box, NEST + MINE + Drops + 'const r = runScript("/needs.js"); console.log(r.failureKind, whole());',
            'none true', What + ', garbage of the caller''s before ' + Needs);
        end;
        { runs inside each other that each leave about a seventh of the limit: more than all of it }
        Drop := Format('let held = new Array(%d).fill(1); held = null; ', [Room div 56]);
        Box.Write('/drops.js', NEST + MINE + Drop + Format('const r = runScript(Number(host("depth")) < %d ? "/drops.js" : ' +
          '"/needs.js"); console.log(r.ok ? r.stdout.trim() : r.failureKind, whole());', [IfThen(Large, 10, 4)]));
        Box.Write('/needs.js', Format('console.log(new ArrayBuffer(%d).byteLength);', [Room div 6]));
        Expect(Box, NEST + Drop + 'console.log(runScript("/drops.js").stdout.replaceAll("true", "").trim());',
          IntToStr(Room div 6), What + ', garbage at every depth');
        { and the other way: the nested run's, when a function of its caller's needs the room }
        Box.CallsBack := True;
        Box.Write('/drops.js', MINE + Drops + 'host("x"); console.log(whole());');
        Expect(Box, NEST + Format('let got; globalThis.spin = () => { try { got = new ArrayBuffer(%d).byteLength; } ' +
          'catch (e) { got = e.name; } }; console.log(runScript("/drops.js").stdout.trim(), got);', [Room div 2]),
          Format('true %d', [Room div 2]), What + ', garbage of a nested run''s');
        Box.CallsBack := False;
      end;
  finally
    Box.Free;
  end;
end;

{ what a nested run had is its caller's again when OnRunEnded is called }
procedure CheckEnds;
const
  MB = 1024 * 1024;
var
  Box: TBox;
begin
  Box := TBox.Create;
  try
    Box.At := 0;
    Box.MaxMemory := 16 * MB;
    Box.MakesAtEnd := 6 * MB;
    { (the last array that fits can leave too little room for console.log, so the script lets go of two) }
    Box.Write('/fills.js', 'const held = []; try { while (true) held.push(new Array(10000).fill(1)); } ' +
      'catch { const made = held.length; held.length = made - 2; console.log(made > 100); }');
    Expect(Box, NEST + 'globalThis.spin = (n) => new ArrayBuffer(n).byteLength; ' +
      'console.log(runScript("/fills.js").stdout.trim());', 'true', 'a run that fills the limit');
    Check(Box.MadeAtEnd = IntToStr(6 * MB), 'the memory of a run that ended: ' + Box.MadeAtEnd);
    { and the instructions: a run gets all but a small part of them }
    Box.MaxMemory := 0;
    Box.Host.MaxInstructions := 2000000;
    Box.Write('/fills.js', 'console.log("short");');
    Expect(Box, NEST + 'globalThis.spin = (n) => { let sum = 0; while (sum < 100000) sum += 1; return sum; }; ' +
      'console.log(runScript("/fills.js").stdout.trim());', 'short', 'a run that leaves instructions');
    Check(Box.MadeAtEnd = '100000', 'the instructions of a run that ended: ' + Box.MadeAtEnd);
  finally
    Box.Free;
  end;
end;

{ a nested run that the host starts itself, from a callback in the middle of one of the caller's built-ins: the caller
  is not collected there, and has its values afterwards }
procedure CheckStartedByHost;
const
  MB = 1024 * 1024;
  MINE = 'globalThis.mine = Array.from({ length: 1000 }, (_, i) => ({ i })); ' +
    'globalThis.whole = () => mine.every((o, i) => o.i === i); let held = new Array(1500000).fill(1); held = null; ';
  LEAVES = 'fs.existsSync("../../../value.js")';
  FEW = 'console.log(new ArrayBuffer(200000).byteLength);';
  MANY = 'console.log(new ArrayBuffer(8 * 1024 * 1024).byteLength);';
var
  Box: TBox;
  Engine: TGocciaEngine;
  E: TGocciaRunResult;
  F: TGocciaHandle;
  Where, Text, Needs, Prints: string;

  { AMany: three quarters of the limit are garbage, which stays }
  procedure Told(AMany: Boolean; const AWhat: string);
  begin
    if AMany then
      Check(Pos('memory limit exceeded', Box.Started) > 0, AWhat + ', much: ' + Box.Started)
    else
      Check(Box.Started = '200000', AWhat + ', little: ' + Box.Started);
    Box.Started := '';
  end;

begin
  Box := TBox.Create;
  Engine := nil;
  try
    Box.At := 0;
    Box.MaxMemory := 16 * MB;
    for Needs in TArray<string>.Create(FEW, MANY) do
    begin
      Box.Write('/needs.js', Needs);
      for Where in TArray<string>.Create('sink', 'line') do
      begin
        Text := 'console.log("throwing")';
        Prints := 'throwing' + sLineBreak;
        if Where = 'sink' then
        begin
          Text := LEAVES;
          Prints := '';
        end;
        Box.Starts := Where;
        Expect(Box, 'import fs from "fs"; ' + MINE + Text + '; console.log(whole());', Prints + 'true', 'started from ' + Where);
        Told(Needs = MANY, 'started from ' + Where);
        { with a host function further out, whose place is one where its engine can be collected }
        Box.Starts := Where;
        Box.CallsBack := True;
        Box.Write('/calls.js', 'host("x");');
        Expect(Box, 'import fs from "fs"; ' + NEST + MINE + 'globalThis.spin = () => ' + Text +
          '; runScript("/calls.js"); console.log(whole());', Prints + 'true', 'called back, and started from ' + Where);
        Told(Needs = MANY, 'called back, and started from ' + Where);
        Box.CallsBack := False;
      end;
    end;
    { an attached engine that does nothing when the host starts a run, and is then called back without arguments }
    Engine := TGocciaEngine.Create;
    Engine.MaxMemory := 16 * MB;
    Engine.AuditSink := Box.Sink;
    Box.Host.Attach(Engine);
    E := Engine.Run('/entry.js', 'import fs from "fs"; ' + MINE + 'globalThis.spin = () => ' + LEAVES + ';');
    Check(E.Ok, 'an attached engine: ' + string(E.ErrorMessage));
    Box.RootEngine := Engine;
    Box.CallsBack := True;
    for Needs in TArray<string>.Create(FEW, MANY) do
    begin
      Box.Write('/needs.js', Needs);
      Box.Starts := 'here';
      Box.StartOwn('here');
      Told(Needs = MANY, 'started while the attached engine is idle');
      Box.Starts := 'sink';
      Check(Box.Host.Context.Shell.Exec('goccia /calls.js').ExitCode = 0, 'a run that calls the idle engine back');
      Told(Needs = MANY, 'started from the idle engine''s function');
      F := Engine.Values.GetProperty(Engine.Values.GlobalObject, 'whole');
      Check(Engine.Values.ToText(Engine.Values.Call(F, Engine.Values.Undefined, [])) = 'true', 'the idle engine''s values');
      Engine.Values.Release(F);
    end;
  finally
    Engine.Free;
    Box.Free;
  end;
end;

{ ---- exceptions of the host's, and clean-up ---- }

procedure CheckHostExceptions;
const
  { what fails, the nested program that reaches it, and what the caller gets }
  WHERE_RAISED: array[0..4] of array[0..2] of string = (
    ('line', '/throws.js', 'the console failed'),
    ('function', '/calls.js', 'the host function failed'),
    ('memory', '/calls.js', 'the host has no memory'),
    ('format', '/throws.js', 'the format failed'),
    ('ended', '/value.js', 'the end failed'));
var
  Box: TBox;
  I, J, Before: Integer;
begin
  Box := TBox.Create;
  try
    Box.Write('/calls.js', 'try { host("x"); } catch { console.log("caught"); } console.log("after");');
    Box.At := 1;
    for I := 0 to High(WHERE_RAISED) do
    begin
      Box.Raises := WHERE_RAISED[I][0];
      Ends(Box, NEST + 'try { runScript("' + WHERE_RAISED[I][1] + '"); } catch { console.log("after"); } console.log("after");',
        sfkHostError, WHERE_RAISED[I][2], 'an exception in ' + WHERE_RAISED[I][0]);
      Check(Box.Lines.IndexOf('caught') < 0, 'no script catches the host''s exception');
    end;
    { from an isolated run, from one that the shell starts, and from two runs down }
    Box.Raises := 'function';
    Ends(Box, NEST + 'try { runScript("/calls.js", { sandbox: true, copy: "/calls.js" }); } catch {} console.log("after");',
      sfkHostError, 'the host function failed', 'an exception in an isolated run');
    Ends(Box, 'import { $ } from "goccia"; try { await $`goccia /calls.js`.text(); } catch {} console.log("after");',
      sfkHostError, 'the host function failed', 'an exception in a run of the shell''s');
    Box.At := 2;
    Box.Write('/passes.js', NEST + 'try { runScript("/calls.js"); } catch { console.log("caught"); } console.log("after");');
    Ends(Box, NEST + 'try { runScript("/passes.js"); } catch {} console.log("after");', sfkHostError,
      'the host function failed', 'an exception two runs down');
    Check(Box.Lines.IndexOf('caught') < 0, 'no script between catches the host''s exception');
    Box.At := 1;
    { a set-up that failed is the nested run's result }
    Box.Raises := 'configure';
    Expect(Box, NEST + 'const r = runScript("/value.js"); console.log(r.failureKind, r.stderr.trim());',
      'host-error the set-up failed', 'a nested set-up that failed');
    { a clean-up that asks for a path outside the root while the nested engine is freed, from inside the caller's run }
    Box.Raises := '';
    Box.Looks := '../../value.js';
    Expect(Box, NEST + 'console.log(runScript("/value.js").ok);', 'true', 'a clean-up that leaves the root');
    Check(Box.Found = 2, Format('%d clean-ups found the file', [Box.Found]));
    Box.Looks := '';
    { the run after it, and no memory kept by all of these }
    Box.Raises := '';
    Before := 0;
    for J := 0 to 29 do
    begin
      if J = 10 then Before := GetFPCHeapStatus.CurrHeapUsed div 1024;
      Box.Raises := '';
      Expect(Box, NEST + 'console.log(runScript("/value.js").ok, runScript("/throws.js").ok);', 'true false', 'a run again');
      Box.Raises := WHERE_RAISED[J mod 2][0];
      Ends(Box, NEST + 'runScript("' + WHERE_RAISED[J mod 2][1] + '"); console.log("after");', sfkHostError,
        WHERE_RAISED[J mod 2][2], 'an exception again');
    end;
    I := Integer(GetFPCHeapStatus.CurrHeapUsed div 1024) - Before;
    Check(I < 1024, Format('40 runs left %d KB', [I]));
  finally
    Box.Free;
  end;
end;

{ a nested run's audit the sink cannot take is raised in the caller of Run }
procedure CheckAudit;
var
  Box: TBox;
  Raised: string;
begin
  Box := TBox.Create;
  try
    Box.Raises := 'audit';
    Box.Write('/leaves.js', 'import fs from "fs"; fs.existsSync("../../../value.js");');
    Raised := '';
    try
      Box.Run(NEST + 'runScript("/leaves.js"); console.log("after");');
    except
      on E: EGocciaCapabilityAuditDeliveryError do Raised := E.Message;
    end;
    Check(Pos('the sink is full', Raised) > 0, 'a nested audit failure: ' + Raised);
    Check(Box.Lines.IndexOf('after') < 0, 'the caller went on after the audit failure');
    Box.Released('a nested audit failure');
  finally
    Box.Free;
  end;
end;

{ ---- stacks ---- }

const
  { recurses until the stack is out, and then tries a nested run on the way back until one works }
  DIG = NEST + 'const kinds = new Set(); let tries = 0; const dig = () => { let got; try { got = [1].map(dig)[0]; } ' +
    'catch (e) { kinds.add(e.name); got = "low"; } if (got !== "ran") { tries++; try { const r = runScript("/value.js"); ' +
    'got = r.ok ? "ran" : "low"; if (!r.ok) kinds.add(r.failureKind + " " + r.stderr); } catch (e) { kinds.add(e.name); ' +
    'got = "low"; } } return got; }; console.log(dig(), [...kinds].join()); if (tries < 2) console.log("no try was refused");';
  { each level starts the next until an error }
  DEEP = NEST + 'let how = ""; try { const r = runScript("/deep.js"); how = r.ok ? r.stdout.trim() : r.failureKind; } ' +
    'catch (e) { how = e.name; } console.log(how);';

{ a stack too small for a nested run refuses each, and the program goes on. Whether it is depends on what the C library
  keeps on a thread's stack, so both ends are right }
procedure CheckLeastStack;
var
  Box: TBox;
  R: TGocciaSandboxRunResult;
begin
  Box := TBox.Create;
  try
    R := Box.Run(DIG);
    Check(R.Ok and ((TrimRight(R.Output) = 'ran RangeError') or (TrimRight(R.Output) = 'low RangeError')),
      'nested runs on the least stack: ' + R.Output + R.ErrorMessage);
    Box.Released('nested runs on the least stack');
    { however far it gets, each level's own error is caught. In a 32-bit process the address space can be full first }
    Box.Write('/deep.js', DEEP);
    R := Box.Run(DEEP);
    Check(R.Ok and ((TrimRight(R.Output) = 'RangeError')
      {$IFNDEF CPU64}or (TrimRight(R.Output) = 'resource-limit'){$ENDIF}),
      'nested runs until the least stack is out: ' + R.Output + R.ErrorMessage);
    Box.Released('nested runs until the least stack is out');
    { the thread is as good as before: a nested run works or is refused as the first was }
    R := Box.Run(NEST + 'let how = ""; try { how = String(runScript("/value.js").ok); } catch (e) { how = e.name; } ' +
      'console.log(how, 1 + 1);');
    Check(R.Ok and ((TrimRight(R.Output) = 'true 2') or (TrimRight(R.Output) = 'RangeError 2')),
      'a run after the least stack was out: ' + R.Output + R.ErrorMessage);
    Box.Released('a run after the least stack was out');
  finally
    Box.Free;
  end;
end;

{ the shell's commands that go down a folder tree, an expression or a pattern, from as deep in a script as one runs: a
  command that a simple one had room for is refused with a RangeError at worst, and runs further up. How many are
  refused depends on the processor and the system }
var
  ShellRefusals: Boolean;

procedure CheckShellStack;
const
  FOLDERS = 120;
  NESTING = 60;
  STARS = 150;
  EVERY_ONE_RAN = 'true,true,true,true,true,true,true,true,true,true ';
var
  Box: TBox;
  R: TGocciaSandboxRunResult;
begin
  Box := TBox.Create;
  try
    R := Box.Run(Format('import { $ } from "goccia"; import fs from "fs"; const path = "/t" + "/a".repeat(%d); ' +
      'fs.mkdirSync(path, { recursive: true }); fs.writeFileSync(path + "/x.txt", "x".repeat(100)); fs.mkdirSync("/empty"); ' +
      'const nested = (open, inner, close) => (open + " ").repeat(%d) + inner + (" " + close).repeat(%1:d); ' +
      'const commands = ["echo x", "ls -R /t", "tree /t", "echo /t/**/x.txt", "find /t", "grep -r x /t", ' +
      '"find /t " + nested("''(''", "-type f", "'')''"), "test " + nested("''(''", "x", "'')''"), ' +
      '"grep ''" + "x*".repeat(250) + "'' /t" + "/a".repeat(%0:d) + "/x.txt", "echo /empty/" + "**/".repeat(%2:d) + "x"]; ' +
      'const results = []; let refused = false; for (const command of commands) { let ran = false; let other = ""; ' +
      'const caught = (e) => { if (e.name !== "RangeError") other = e.name; }; const exec = (line) => { ' +
      '$(line).nothrow().run().then((r) => { if (!r.ok) other = r.stderr; }, caught); }; ' +
      'const start = () => { exec("echo x > /room"); if (!fs.existsSync("/room")) return; fs.rmSync("/room"); ' +
      'exec(command + " > /out && echo x > /ran"); ran = fs.existsSync("/ran"); if (!ran) refused = true; }; ' +
      'const deeper = () => { try { [1].map(deeper); } catch (e) { caught(e); } ' +
      'if (!ran) try { start(); } catch (e) { caught(e); } }; deeper(); await 0; ' +
      'if (ran) fs.rmSync("/ran"); results.push(other || ran); } console.log(results.join(), refused);',
      [FOLDERS, NESTING, STARS]));
    Check(R.Ok and (Pos(EVERY_ONE_RAN, R.Output) = 1), 'shell commands at the end of the stack: ' + R.Output + R.ErrorMessage);
    Box.Released('shell commands at the end of the stack');
    ShellRefusals := ShellRefusals or (TrimRight(R.Output) = EVERY_ONE_RAN + 'true');
  finally
    Box.Free;
  end;
end;

{ a tree as deep as a path allows, copied into a nested run's own files and deleted }
procedure CheckDeepFolders;
var
  Box: TBox;
begin
  Box := TBox.Create;
  try
    Box.Write('/there.js', 'import fs from "fs"; fs.existsSync("/t" + "/a".repeat(4000));');
    Expect(Box, 'import { runScript } from "goccia"; import fs from "fs"; fs.mkdirSync("/t" + "/a".repeat(4000), ' +
      '{ recursive: true }); const { result } = runScript("/there.js", { sandbox: true, copy: ["/there.js", "/t"] }); ' +
      'fs.rmSync("/t", { recursive: true }); console.log(result, fs.existsSync("/t"));', 'true false',
      'a deep folder for a nested run');
  finally
    Box.Free;
  end;
end;

procedure CheckStack;
var
  Box: TBox;
  R: TGocciaSandboxRunResult;
begin
  Box := TBox.Create;
  try
    R := Box.Run(DIG);
    Check(R.Ok and (TrimRight(R.Output) = 'ran RangeError'), 'nested runs at the end of the stack: ' + R.Output + R.ErrorMessage);
    Box.Released('nested runs at the end of the stack');
    Box.Write('/deep.js', DEEP);
    R := Box.Run(DEEP);
    { a big stack holds as many as may be nested }
    Check((R.Ok and ((TrimRight(R.Output) = 'RangeError') or (TrimRight(R.Output) = 'resource-limit'))) or
      (R.FailureKind = sfkResourceLimit),
      'nested runs until the end of the stack: ' + R.Output + R.ErrorMessage);
    Box.Released('nested runs until the end of the stack');
    { the thread is as good as before }
    Expect(Box, NEST + 'console.log(runScript("/value.js").ok);', 'true', 'a run after the stack was out');
  finally
    Box.Free;
  end;
end;

{ ---- an engine of the host's own ---- }

procedure CheckAttached;
var
  Box, Other: TBox;
  Engine, Second: TGocciaEngine;
  Started: QWord;
  Profile: TLangProfile;
  R: TGocciaRunResult;
  Refused: string;

  procedure Same(const AGot, AWant, AWhat: string);
  begin
    Check(AGot = AWant, AWhat + ': ' + AGot + ', not ' + AWant + ' ' + string(R.ErrorMessage));
  end;

begin
  Box := TBox.Create;
  Other := TBox.Create;
  Engine := TGocciaEngine.Create;
  Second := TGocciaEngine.Create;
  try
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    Engine.MaxInstructions := 20000000;
    Engine.ResultForm := grfString;
    Second.ResultForm := grfString;
    Box.Host.Attach(Engine);
    Box.Write('/lib.js', 'export const seven = 7;');
    { its modules and files are the sandbox's, its scripts start nested runs, and it goes on between them }
    R := Engine.Run('/entry1.js', NEST + 'import fs from "fs"; import { seven } from "/lib.js"; fs.writeFileSync("/n.txt", String(seven)); ' +
      'globalThis.kept = runScript("/value.js").result.a[2].b; kept;');
    Check(R.Ok, 'an attached engine: ' + string(R.ErrorMessage));
    R := Engine.Run('/entry2.js', 'kept;');
    Same(string(R.ResultText), 'c', 'the attached engine''s next entry');
    Same(Box.Host.Context.Fs.ReadAllText('/n.txt'), '7', 'a file of the attached engine');
    { its limits hold for what it starts }
    R := Engine.Run('/entry3.js', NEST + 'globalThis.got = runScript("/loop.js").failureKind;');
    Check(R.Ok, 'the attached engine after a nested limit: ' + string(R.ErrorMessage));
    R := Engine.Run('/entry4.js', 'got;');
    Same(string(R.ResultText), 'resource-limit', 'the attached engine''s limit in a nested run');
    Engine.MaxInstructions := 0;
    { and not the sandbox host's, which are for the runs of its own }
    Box.Host.TimeoutMilliseconds := 1;
    Box.Host.MaxInstructions := 1000;
    Box.Write('/waits.js', 'const end = performance.now() + 50; const wait = () => performance.now() < end && [1, 2, 3].map(() => 0); ' +
      'for (const i of Array.from({ length: 1e5 }).keys()) if (!wait()) break; "waited";');
    R := Engine.Run('/entry13.js', NEST + 'const r = runScript("/waits.js"); globalThis.got = r.result ?? r.error;');
    Check(R.Ok, 'the sandbox host''s limits: ' + string(R.ErrorMessage));
    R := Engine.Run('/entry14.js', 'got;');
    Same(string(R.ResultText), 'waited', 'a nested run without the sandbox host''s limits');
    Box.Host.TimeoutMilliseconds := 0;
    Box.Host.MaxInstructions := 0;
    { a stop reaches the nested run }
    Box.At := 1;
    Box.Stopper := TStopper.Create(True);
    Box.Stopper.Handle := Engine.CaptureAbortHandle;
    R := Engine.Run('/entry5.js', NEST + 'runScript("/loop.js"); globalThis.kept = "went on";');
    Check(R.Aborted = gaHostAbort, 'the attached engine''s stop: ' + string(R.ErrorMessage));
    R := Engine.Run('/entry6.js', 'kept;');
    Same(string(R.ResultText), 'c', 'the attached engine after its stop');
    { a host callback's exception leaves the entry }
    Box.Raises := 'line';
    Refused := '';
    try
      Engine.Run('/entry7.js', NEST + 'runScript("/throws.js"); globalThis.kept = "went on";');
    except
      on E: Exception do Refused := E.Message;
    end;
    Check(Pos('the console failed', Refused) > 0, 'the callback''s exception: ' + Refused);
    Box.Raises := '';
    R := Engine.Run('/entry8.js', 'kept;');
    Same(string(R.ResultText), 'c', 'the attached engine after the exception');
    { in steps, as a host with a loop of its own runs it }
    R := Engine.Start('/entry9.js', 'globalThis.steps = "start"; setTimeout(async () => { const { runScript } = await import("goccia"); ' +
      'steps = runScript("/value.js").result.a.length; }, 1);');
    Check(R.Ok, 'Start: ' + string(R.ErrorMessage));
    while R.HasPending do
    begin
      R := Engine.RunPending(-1);
      Check(R.Ok, 'RunPending: ' + string(R.ErrorMessage));
    end;
    R := Engine.Run('/entry10.js', 'steps;');
    Same(string(R.ResultText), '3', 'a nested run from a timer');
    { a sandbox host has one engine, and an engine one sandbox }
    Refused := '';
    try
      Box.Host.Attach(Second);
    except
      on E: EInvalidOperation do Refused := E.Message;
    end;
    Check(Refused <> '', 'a second engine');
    Refused := '';
    try
      Box.Host.Run('/value.js');
    except
      on E: EInvalidOperation do Refused := E.Message;
    end;
    Check(Refused <> '', 'Run beside an attached engine');
    { both engines at once, each over its own files }
    Other.Host.Attach(Second);
    Other.Write('/lib.js', 'export const seven = "other";');
    R := Second.Run('/entry11.js', 'import { seven } from "/lib.js"; seven;');
    Same(string(R.ResultText), 'other', 'the second engine''s files');
    R := Engine.Run('/entry12.js', 'import { seven } from "/lib.js"; seven;');
    Same(string(R.ResultText), '7', 'the first engine''s files');
  finally
    Second.Free;
    Engine.Free;
    Check(Box.Ended = Box.Configured, 'every nested run of the attached engine ended');
    Other.Free;
    Box.Free;
  end;
  Check(EnginesOnThread = 0, 'an engine is left');
end;

{ ---- the files ---- }

{ the root run's last value, as text or as a copy that another engine or host reads }
procedure CheckLastValue;
const
  VALUE = 'const shared = new Uint8Array(0); ({ a: [-0, 7n, "x"], at: new Date(5), no: () => 1, bytes: [shared, shared] });';
var
  Box: TBox;
  R: TGocciaSandboxRunResult;
begin
  Box := TBox.Create;
  try
    R := Box.Run(VALUE);
    Check(R.Ok and not R.HasResultEncoded and not R.HasResultText, 'a value nobody asked for');
    Box.Host.CopyRootResult := True;
    R := Box.Run(VALUE);
    Check(R.Ok and R.HasResultEncoded and (R.ResultEncoded = 'o4:s1:aa3:d8000000000000000i1:7s1:xs2:atD4014000000000000' +
      's2:nous5:bytesa2:b0:b0:'), 'a copy of the last value: ' + R.ResultEncoded + R.ErrorMessage);
    { each empty Uint8Array counts as what its reader needs for it, not as three characters }
    Box.At := 0;
    Box.MaxMemory := 32 * 1024 * 1024;
    R := Box.Run('const b = new Uint8Array(0); const many = Array.from({ length: 1000 }, () => b); ' +
      'Array.from({ length: 1000 }, () => many);');
    Check(not R.Ok and (Pos('A copy of the value is larger than', R.ErrorMessage) > 0) and not R.HasResultEncoded,
      'a copy that needs more than the script''s memory: ' + R.ErrorMessage);
    Box.Host.PrintRootResult := True;
    R := Box.Run('[1, 2]');
    Check(R.Ok and R.HasResultText and (R.ResultText = '1,2') and not R.HasResultEncoded, 'the text of the last value');
  finally
    Box.Free;
  end;
end;

procedure CheckFiles;
const
  KINDS: array[TGocciaSandboxChangeKind] of string = ('create', 'mkdir', 'modify', 'replace', 'delete');
var
  Box: TBox;
  Host: TGocciaSandboxHost;
  Change: TGocciaSandboxChange;
  Path, Got: string;
  R: TGocciaSandboxRunResult;
begin
  Box := TBox.Create;
  Host := Box.Host;
  try
    Box.Write('/in/a.txt', 'one');
    Box.Write('/in/gone.txt', 'gone');
    Box.Write('/in/locked/b.txt', 'two');
    Box.Write('/in/swap', 'four');
    Host.Context.Fs.AddReadOnlyPath('/in/locked');
    Box.Write('/main.js', 'import fs from "fs"; fs.writeFileSync("/in/a.txt", "longer"); fs.mkdirSync("/out"); ' +
      'fs.writeFileSync("/out/c.txt", "three"); fs.rmSync("/in/gone.txt"); fs.rmSync("/in/swap"); fs.mkdirSync("/in/swap"); ' +
      'try { fs.writeFileSync("/in/locked/b.txt", "x"); } catch (e) { console.log(e.code); }');
    Host.CaptureBaseline;
    R := Host.Run('/main.js');
    Check(R.Ok and (TrimRight(R.Output) = 'EROFS'), 'a read-only path: ' + R.Output + R.ErrorMessage);
    Got := '';
    for Change in Host.Context.Changes do
      Got := Got + Format('%s %s %d %d;', [KINDS[Change.Kind], Change.Path, Change.OldBytes, Change.NewBytes]);
    Check(Got = 'modify /in/a.txt 3 6;replace /in/swap 4 0;mkdir /out 0 0;create /out/c.txt 0 5;delete /in/gone.txt 4 0;', 'the changes: ' + Got);
    Got := '';
    for Path in Host.Context.Files do Got := Got + Path + ' ';
    Check(Got = '/in/a.txt /in/locked/b.txt /loop.js /main.js /out/c.txt /throws.js /value.js ', 'the files: ' + Got);
    Check(Host.Context.Fs.ReadAllText('/out/c.txt') = 'three', 'a file read back');
  finally
    Box.Free;
  end;
  { a quota holds for a nested run's files too }
  Host := TGocciaSandboxHost.Create(4096, 10);
  try
    Host.Context.StoreFile('/main.js', TEncoding.UTF8.GetBytes('import { runScript } from "goccia"; const r = runScript("/n.js"); ' +
      'console.log(r.stdout.trim());'));
    Host.Context.StoreFile('/n.js', TEncoding.UTF8.GetBytes('import fs from "fs"; try { fs.writeFileSync("/big", "x".repeat(5000)); } ' +
      'catch (e) { console.log(e.code); }'));
    R := Host.Run('/main.js');
    Check(R.Ok and (TrimRight(R.Output) = 'ENOSPC'), 'the byte quota: ' + R.Output + R.ErrorMessage);
    { and for the host's own, which makes no directory when it is refused }
    Got := '';
    try
      Host.Context.StoreFile('/new/dir/big', TEncoding.UTF8.GetBytes(UnicodeString(StringOfChar('x', 5000))));
    except
      on E: ESandboxFsQuotaExceeded do Got := 'refused';
    end;
    Check((Got = 'refused') and not Host.Context.Fs.Exists('/new'), 'a file of the host''s past the quota: ' + Got);
  finally
    Host.Free;
  end;
end;

{$IFNDEF MSWINDOWS}
{ a limit of the sandbox's is told as one, also when the code of the host environment's module meets it. On Windows the
  engine puts a drive before the module's path, and no file in memory has one }
procedure CheckEnvironmentLimit;
const
  ENVIRONMENT = 'import { runScript } from "goccia"; ' +
    'try { runScript("/full", { sandbox: true }); } catch {} export const random = () => 0;';
var
  Host: TGocciaSandboxHost;
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
begin
  { no byte is left for the nested run's copy }
  Host := TGocciaSandboxHost.Create(Length(ENVIRONMENT) + Length('full'), 0);
  Engine := TGocciaEngine.Create;
  try
    Host.Context.StoreFile('/limit.mjs', TEncoding.UTF8.GetBytes(ENVIRONMENT));
    Host.Context.StoreFile('/full', TEncoding.UTF8.GetBytes('full'));
    Host.Attach(Engine);
    Engine.HostEnvironment := '/limit.mjs';
    R := Engine.Run('/entry.js', '1;');
    Check((R.Aborted = gaHostAbort) and R.SandboxLimit and (Pos('quota', string(R.ErrorText)) > 0),
      Format('a limit in the host environment''s module: %d %s', [Ord(R.Aborted), string(R.ErrorText)]));
    Engine.HostEnvironment := '';
    R := Engine.Run('/entry.js', '1;');
    Check(R.Ok and not R.SandboxLimit, 'a run after it: ' + string(R.ErrorText));
  finally
    Engine.Free;
    Host.Free;
  end;
end;
{$ENDIF}

procedure CheckTemplate;
var
  Settings: TGocciaHostSettings;
begin
  Settings := DefaultHostSettings;
  Settings.ExposeTimers := False;
  Settings.Sandbox := True;
  GTemplate := TGocciaEngineTemplate.Create(Settings);
  try
    CheckRuns;
  finally
    FreeAndNil(GTemplate);
  end;
end;

{ The limits of time and instructions hold for a run and all that it starts together (ADR 0400). Each case would take
  five times its time limit or more, or run any number of programs, if a nested run had a limit of its own. }
procedure CheckWhole;
const
  COUNTS = 'let n = 0; while (n < 10000) n++;';
  BUSY = 'const end = performance.now() + 1500; while (performance.now() < end) {} export const given = 1;';
  WHOLE_MS = 1000;
  LATE_MS = 3800;
var
  Box: TBox;
  Engine: TGocciaEngine;
  Profile: TLangProfile;
  Started: QWord;
  R: TGocciaSandboxRunResult;
  E: TGocciaRunResult;
  Dir: string;
  I: Integer;
  Alone: QWord;
  Counter: IGocciaInstructionBudget;

  { a caller that has only what it kept for itself to tell what ended its nested run, a quarter of a second. When it does
    not tell it, the clock has to show why: the nested run ended so late that the caller had less than TELL_MS left }
  procedure Tells(const AText, AWant, ALine, AWhat: string);
  begin
    R := Box.Run(AText);
    Box.Released(AWhat);
    if R.Ok and (TrimRight(R.Output) = AWant) and ((ALine = '') or (Box.Lines.IndexOf(ALine) >= 0)) then Exit;
    Check((Box.Spent > 1) and (Box.Mute = ''), Format('%s: %s %s %s, %s', [AWhat, SandboxFailureKindName(R.FailureKind),
      R.ErrorMessage, Box.Lines.Text, Box.Mute]));
    WriteLn(Format('  %s: the machine was late, and %d runs were out of time', [AWhat, Box.Spent]));
  end;

  procedure InTime(const AText, AWhat: string);
  var
    Took: QWord;
  begin
    Started := GetTickCount64;
    R := Box.Run(AText);
    Took := GetTickCount64 - Started;
    Check(not R.Ok and (R.FailureKind = sfkTimeout), Format('%s: %s %s', [AWhat, SandboxFailureKindName(R.FailureKind),
      R.ErrorMessage]));
    Check(Took < LATE_MS, Format('%s: the whole took %d ms', [AWhat, Took]));
    Box.Released(AWhat);
  end;

  procedure InCount(const AText, AWhat: string; AMost: Integer);
  begin
    R := Box.Run(AText);
    Check(not R.Ok and (R.FailureKind = sfkResourceLimit), Format('%s: %s %s', [AWhat,
      SandboxFailureKindName(R.FailureKind), R.ErrorMessage]));
    Check(Pos('instruction limit', R.ErrorMessage) > 0, AWhat + ': ' + R.ErrorMessage);
    Check(Box.Configured <= AMost, Format('%s: %d runs', [AWhat, Box.Configured]));
    Box.Released(AWhat);
  end;

  { a global function of the attached engine, called by the host and then by a timer that the host lets run }
  procedure Calls(const AName: string; AWant: TGocciaAbort; const AWhat: string);

    procedure Ended(const AWay: string);
    begin
      Started := GetTickCount64 - Started;
      Check((E.Aborted = AWant) and (E.Ok = (AWant = gaNone)) and ((AWant <> gaTimeout) or (Started < LATE_MS)) and
        (Box.Configured <= 60),
        Format('%s, %s: %d runs, %d ms, %s', [AWhat, AWay, Box.Configured, Started, string(E.ErrorMessage)]));
    end;

  var
    F: TGocciaHandle;
  begin
    F := Engine.Values.GetProperty(Engine.Values.GlobalObject, AName);
    Box.Configured := 0;
    Started := GetTickCount64;
    E := Engine.Call(F, Engine.Values.Undefined, []);
    Ended('called');
    Engine.Values.Release(F);
    E := Engine.Start('/later.js', UnicodeString('setTimeout(' + AName + ', 1);'));
    Check(E.Ok and E.HasPending, AWhat + ', a timer: ' + string(E.ErrorMessage));
    Box.Configured := 0;
    Started := GetTickCount64;
    while E.Ok and E.HasPending do E := Engine.RunPending(-1);
    Ended('from a timer');
  end;

begin
  Box := TBox.Create;
  try
    Dir := ModuleDir;
    { 100 ms by the clock }
    Box.Write('/busy.js', 'const end = performance.now() + 100; while (performance.now() < end) {}');
    Box.Write('/deep.js', NEST + 'runScript("/deep.js"); runScript("/deep.js"); runScript("/deep.js"); ' + LOOP);
    Box.Write('/bad.js', 'const = 1;');
    Box.Write('/back.js', 'for (const n of Array(1000).keys()) host("back");');
    { a nested run that only passes on, four times, and then one that counts 20,000 instructions or more }
    for I := 1 to 4 do
      Box.Write(Format('/pass%d.js', [I]), NEST + Format('runScript("/pass%d.js");', [I - 1]));
    Box.Write('/pass0.js', COUNTS);
    Box.Write('/counts.js', COUNTS);
    Box.Host.TimeoutMilliseconds := WHOLE_MS;
    InTime(NEST + 'for (const n of Array(100).keys()) runScript("/busy.js");', 'many nested runs');
    InTime(NEST + 'for (const n of Array(100).keys()) runScript("/busy.js", { sandbox: true, copy: ["/busy.js"] });',
      'many isolated runs');
    InTime('import { $ } from "goccia"; for (const n of Array(100).keys()) await $`goccia /busy.js`.nothrow().text();',
      'many runs of the shell''s goccia');
    InTime(NEST + 'for (const n of Array(100).keys()) runScript("/loop.js");', 'many endless runs');
    InTime('import { runScript } from "goccia"; runScript("/deep.js"); ' + LOOP, 'endless runs inside each other');
    { a nested run with a shorter time of its own is a timeout to its caller, which goes on }
    Box.Write('/tells.js', NEST + 'console.log("inner", runScript("/loop.js").failureKind);');
    Box.Host.TimeoutMilliseconds := MEET_MS;
    Box.At := 2;
    Box.Short := SHORT_MS;
    Expect(Box, NEST + 'console.log("outer", runScript("/tells.js").failureKind);', 'outer none', 'a nested run with a short time');
    Check(Box.Lines.IndexOf('inner timeout') >= 0, 'the caller of the run with a short time: ' + Box.Lines.Text);
    Box.Short := 0;
    { a caller has time of its own to tell what ended its nested run, and so has that one's caller }
    Box.At := -1;
    Box.Host.TimeoutMilliseconds := 2 * WHOLE_MS;
    Tells(NEST + 'console.log("outer", runScript("/tells.js").failureKind);', 'outer none', 'inner timeout', 'two callers that tell');
    { a host's callback cannot give a nested run more than its caller has }
    Box.At := 1;
    Box.Unlimited := True;
    Tells(NEST + 'console.log(runScript("/loop.js").failureKind);', 'timeout', '', 'a nested run set to have no timeout');
    Box.NoLimit := -1;
    Tells(NEST + 'console.log(runScript("/loop.js").failureKind);', 'timeout', '', 'a nested run with a negative timeout');
    Box.Unlimited := False;
    Box.Relimits := True;
    Expect(Box, NEST + 'const r = runScript("/loop.js"); console.log(r.failureKind, r.stderr.trim());',
      'host-error The engine has the limits of the engine that it runs inside', 'a nested run set to other limits');
    Box.Relimits := False;
    { its set-up steps and its program have that time together: of two steps of 1,500 ms the second one does not end }
    Box.Host.TimeoutMilliseconds := 3 * WHOLE_MS;
    Box.Globals := [ModuleFile(Dir, 'busy1.js', BUSY), ModuleFile(Dir, 'busy2.js', BUSY)];
    Box.GlobalsDone := 0;
    InTime(NEST + 'runScript("/loop.js"); ' + LOOP, 'a nested run whose set-up takes long');
    Check((Box.GlobalsDone = 1) and (Box.SetUpEnded = gaTimeout), Format('%d of two set-up steps ended, and then %d',
      [Box.GlobalsDone, Ord(Box.SetUpEnded)]));
    { and once it is over, no step begins, however short it is }
    Box.Host.TimeoutMilliseconds := SHORT_MS;
    Box.PauseMs := 2 * SHORT_MS;
    Box.Globals := [ModuleFile(Dir, 'late.js', 'host("late"); export const given = 1;')];
    Box.GlobalsDone := 0;
    Box.SetUpEnded := gaNone;
    Box.Calls := 0;
    InTime(NEST + 'runScript("/value.js"); ' + LOOP, 'a nested run whose time is over before its set-up');
    Check((Box.Calls = 0) and (Box.GlobalsDone = 0) and (Box.SetUpEnded = gaTimeout),
      'a set-up step ran after the time was over');
    Box.Globals := nil;
    { nor does a function of the host's that the host calls in the nested run's engine }
    Box.Does := 'calls';
    Box.DoneAs := gaNone;
    InTime(NEST + 'runScript("/value.js"); ' + LOOP, 'a nested run whose time is over before the host''s calls');
    Check((Box.Calls = 0) and (Box.DoneAs = gaTimeout), Format('%d calls of the host''s ran after the time was over',
      [Box.Calls]));
    Box.PauseMs := 0;
    { a wait for what is to come, whose time a limit does not count, ends with the nested run's time }
    Box.Host.TimeoutMilliseconds := WHOLE_MS;
    Box.Does := 'timer';
    Box.DoneAs := gaNone;
    InTime(NEST + 'runScript("/value.js"); ' + LOOP, 'a nested run whose set-up waits for a timer');
    Check((Box.Calls = 0) and (Box.DoneAs = gaTimeout), Format('the wait for a timer ended as %d, after %d calls',
      [Ord(Box.DoneAs), Box.Calls]));
    Box.Does := 'work';
    Box.DoneAs := gaNone;
    InTime(NEST + 'runScript("/value.js"); ' + LOOP, 'a nested run whose set-up waits for the host''s work');
    Check(Box.DoneAs = gaTimeout, Format('the wait for the host''s work ended as %d', [Ord(Box.DoneAs)]));
    Box.Does := '';
    Box.Unlimited := True;
    Box.NoLimit := 0;
    Box.Host.TimeoutMilliseconds := 0;

    Box.Host.MaxInstructions := 1000000;
    Expect(Box, NEST + 'console.log(runScript("/loop.js").failureKind);', 'resource-limit',
      'a nested run set to have no instruction limit');
    Box.NoLimit := -1;
    Expect(Box, NEST + 'console.log(runScript("/loop.js").failureKind);', 'resource-limit',
      'a nested run with a negative instruction limit');
    Box.Unlimited := False;
    { nor can a budget of its own, whose use its caller pays for as well }
    Box.Budget := NewInstructionBudget(1000000000);
    InCount(NEST + 'for (const n of Array(1000).keys()) runScript("/counts.js");', 'the instructions of runs with a budget', 60);
    Check(Box.Budget.Count > 20000, Format('the budget paid %d instructions', [Box.Budget.Count]));
    { and a budget smaller than what the caller gives holds }
    Box.Budget := NewInstructionBudget(1000);
    Expect(Box, NEST + 'console.log(runScript("/counts.js").failureKind);', 'resource-limit', 'a nested run with a small budget');
    { a budget within the caller's is charged once, and so is the caller's }
    Box.Host.MaxInstructions := 0;
    Box.Budget := nil;
    Box.RootBudget := NewInstructionBudget(1000000);
    Expect(Box, NEST + 'console.log(runScript("/counts.js").ok);', 'true', 'a nested run with its caller''s budget');
    Alone := Box.RootBudget.Count;
    Box.RootBudget := NewInstructionBudget(1000000);
    Box.Budget := NewInstructionBudgetWithin(500000, [Box.RootBudget]);
    Expect(Box, NEST + 'console.log(runScript("/counts.js").ok);', 'true', 'a nested run with a part of its caller''s budget');
    Check((Box.RootBudget.Count >= 20000) and (Box.RootBudget.Count < Alone + Alone div 2), Format(
      'a part of the caller''s budget cost it %d instructions, not %d', [Box.RootBudget.Count, Alone]));
    Box.Budget := nil;
    Box.RootBudget := nil;
    { what a nested run reports is its own, with its set-up steps, whoever pays and however it ends }
    Box.Globals := [ModuleFile(Dir, 'counts.js', COUNTS + ' export const given = 1;')];
    Box.Host.MaxInstructions := 1000000;
    Box.Reported := 0;
    Expect(Box, NEST + COUNTS + ' console.log(runScript("/bad.js").failureKind);', 'script-error', 'a bad program after a set-up');
    Alone := Box.Reported;
    Check((Alone >= 20000) and (Alone < 200000), Format('a bad program after a set-up reports %d instructions', [Alone]));
    Box.Host.MaxInstructions := 0;
    Box.RootBudget := NewInstructionBudget(1000000);
    Box.Reported := 0;
    Expect(Box, NEST + COUNTS + ' console.log(runScript("/bad.js").failureKind);', 'script-error', 'the same with a budget');
    Check(Box.Reported = Alone, Format('with a budget it reports %d instructions, not %d', [Box.Reported, Alone]));
    Box.RootBudget := nil;
    Box.Globals := nil;
    { a caller's budget pays for a nested run that lost it }
    Box.Host.MaxInstructions := 0;
    Box.Unbudgeted := True;
    Box.RootBudget := NewInstructionBudget(1000000);
    InCount(NEST + 'for (const n of Array(1000).keys()) runScript("/counts.js");', 'the instructions of runs without the budget', 60);
    { a budget whose limit is that of one it charges, whether it has none or a higher one itself }
    Box.RootBudget := NewInstructionBudgetWithin(0, [NewInstructionBudget(1000000)]);
    Expect(Box, NEST + 'console.log(runScript("/loop.js").failureKind);', 'resource-limit',
      'a nested run without a budget, whose caller''s has an outer one');
    Box.Unbudgeted := False;
    Box.RootBudget := NewInstructionBudgetWithin(5000000, [NewInstructionBudget(1000000)]);
    Expect(Box, NEST + 'console.log(runScript("/loop.js").failureKind);', 'resource-limit',
      'a nested run whose caller''s budget is within a lower one');
    Box.RootBudget := NewInstructionBudgetWithin(0, [NewInstructionBudget(1000000)]);
    Ends(Box, LOOP, sfkResourceLimit, 'instruction limit of 1000000', 'a budget without a limit within one with a limit');
    { one that only counts is charged all the same }
    Box.Unbudgeted := True;
    Counter := NewInstructionBudget(0);
    Box.RootBudget := Counter;
    Expect(Box, NEST + 'console.log(runScript("/counts.js").ok);', 'true', 'a nested run without its caller''s count');
    Check(Counter.Count > 20000, Format('the caller''s count has %d instructions', [Counter.Count]));
    Box.Unbudgeted := False;
    Box.RootBudget := NewInstructionBudget(1000000);
    InCount(NEST + 'for (const n of Array(1000).keys()) runScript("/counts.js");', 'the instructions of runs with the budget', 60);
    Box.RootBudget := nil;
    Box.Host.MaxInstructions := 1000000;
    { the instructions of a set-up step count, whether it ends or spends all it has }
    Box.Globals := [ModuleFile(Dir, 'counts.js', COUNTS + ' export const given = 1;')];
    InCount(NEST + 'for (const n of Array(1000).keys()) runScript("/value.js");', 'the instructions of set-ups', 60);
    Box.Globals := [ModuleFile(Dir, 'loop.js', LOOP + ' export const given = 1;')];
    InCount(NEST + 'for (const n of Array(1000).keys()) runScript("/value.js");', 'the instructions of endless set-ups', 60);
    Box.Globals := nil;
    Box.At := -1;
    { a caller's function that a nested run's host function calls has what the caller kept, not what it gave }
    Box.CallsBack := True;
    Box.Calls := 0;
    InCount('globalThis.spin = () => { ' + COUNTS + ' console.log("spun"); }; ' + NEST + 'runScript("/back.js"); ' + LOOP, 'the instructions of calls back', 2);
    Check((Box.Calls <= 6) and (Box.Lines.IndexOf('spun') >= 0), Format('the caller''s function was called %d times and wrote: %s',
      [Box.Calls, Box.Lines.Text]));
    Box.CallsBack := False;
    { a program that does not compile costs what its compile counted }
    Expect(Box, NEST + 'let failed = 0; for (const n of Array(20).keys()) if (runScript("/bad.js").failureKind === "script-error") failed++; ' +
      'console.log(failed);', '20', 'programs that do not compile');
    { a nested run counts 20,000 instructions or more }
    InCount(NEST + 'for (const n of Array(1000).keys()) runScript("/counts.js");', 'the instructions of many runs', 60);
    InCount(NEST + 'for (const n of Array(1000).keys()) runScript("/loop.js");', 'the instructions of endless runs', 60);
    { five runs for each 20,000 instructions, which the innermost counts }
    InCount(NEST + 'for (const n of Array(1000).keys()) runScript("/pass4.js");', 'the instructions of runs inside each other', 320);
    { a caller goes on with what is left }
    Expect(Box, NEST + 'const kinds = [1, 2].map(() => runScript("/loop.js").failureKind); console.log(kinds.join());',
      'resource-limit,resource-limit', 'two endless runs');
    Box.Host.MaxInstructions := 0;
  finally
    RemoveTempTree(Dir);
    Box.Free;
  end;

  { an engine of the host's own }
  Box := TBox.Create;
  Engine := TGocciaEngine.Create;
  try
    Box.Write('/busy.js', 'const end = performance.now() + 100; while (performance.now() < end) {}');
    Box.Write('/counts.js', COUNTS);
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    Box.Host.Attach(Engine);
    Engine.TimeoutMs := WHOLE_MS;
    Started := GetTickCount64;
    E := Engine.Run('/many.js', NEST + 'for (const n of Array(100).keys()) runScript("/busy.js");');
    Started := GetTickCount64 - Started;
    Check(E.Aborted = gaTimeout, 'an attached engine''s many runs: ' + string(E.ErrorMessage));
    Check(Started < LATE_MS, Format('an attached engine''s many runs: %d ms', [Started]));
    Engine.TimeoutMs := 0;
    Engine.MaxInstructions := 1000000;
    Box.Configured := 0;
    E := Engine.Run('/counted.js', NEST + 'for (const n of Array(1000).keys()) runScript("/counts.js");');
    Check((E.Aborted = gaInstructionLimit) and (Box.Configured <= 60),
      Format('an attached engine''s instructions: %d runs, %s', [Box.Configured, string(E.ErrorMessage)]));
    { what the nested runs counted is in the entry's count, however deep they are }
    Box.Write('/pass1.js', NEST + 'runScript("/counts.js");');
    Box.Write('/pass2.js', NEST + 'runScript("/pass1.js");');
    E := Engine.Run('/one.js', NEST + 'runScript("/pass2.js");');
    Check(E.Ok and E.HasInstructionCount and (E.InstructionCount > 20000), Format('the count of an entry with a nested run: %d',
      [E.InstructionCount]));
    { a function that the host calls and the work that is left have the engine's limits as an entry has, each time anew }
    Engine.MaxInstructions := 0;
    E := Engine.Run('/functions.js', NEST +
      'const runs = (path, count) => () => { for (const n of Array(count).keys()) runScript(path); }; ' +
      'Object.assign(globalThis, { busy: runs("/busy.js", 100), many: runs("/counts.js", 1000), some: runs("/counts.js", 5) });');
    Check(E.Ok, 'the functions: ' + string(E.ErrorMessage));
    Engine.TimeoutMs := WHOLE_MS;
    Calls('busy', gaTimeout, 'the time of a function''s runs');
    Engine.TimeoutMs := 0;
    Engine.MaxInstructions := 1000000;
    Calls('many', gaInstructionLimit, 'the instructions of a function''s runs');
    for I := 1 to 6 do
      Calls('some', gaNone, 'a function whose runs stay within the limit');
  finally
    Engine.Free;
    Box.Free;
  end;
end;

procedure Named(const AName: string; ATest: TTest);
var
  Started: QWord;
  I: Integer;
  Wanted: Boolean;
begin
  Wanted := ParamCount = 0;
  for I := 1 to ParamCount do
    Wanted := Wanted or (ParamStr(I) = AName);
  if not Wanted then Exit;
  Started := GetTickCount64;
  try
    ATest();
    WriteLn(Format('%s: %d ms', [AName, GetTickCount64 - Started]));
  except
    on E: Exception do
    begin
      WriteLn(ErrOutput, 'Sandbox host nesting: ', AName, ': ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end;

procedure SmallStacks;
begin
  OnThread(CheckShellStack, 192 * 1024, '192 KB');
  OnThread(CheckLeastStack, 256 * 1024, '256 KB');
  OnThread(CheckShellStack, 256 * 1024, '256 KB');
  Check(ShellRefusals, 'the shell refused no command on a small stack');
  OnThread(CheckStack, 512 * 1024, '512 KB');
  OnThread(CheckDeepFolders, 512 * 1024, '512 KB');
  OnThread(CheckStack, 1024 * 1024, '1 MB');
  OnThread(CheckStack, 2 * 1024 * 1024, '2 MB');
  OnThread(CheckStack, 8 * 1024 * 1024, '8 MB');
end;

begin
  { first: a thread may get the larger stack of one that ended }
  Named('small stacks', SmallStacks);
  Named('runs', CheckRuns);
  Named('cloned runs', CheckTemplate);
  Named('stops and limits', CheckStops);
  Named('the whole', CheckWhole);
  Named('the memory', CheckMemory);
  Named('cells of any size', CheckRounding);
  Named('garbage', CheckGarbage);
  Named('refused charges', CheckRefusedCharges);
  Named('printed text', CheckPrinted);
  Named('ends', CheckEnds);
  Named('started by the host', CheckStartedByHost);
  Named('host exceptions', CheckHostExceptions);
  Named('audit', CheckAudit);
  Named('attached', CheckAttached);
  {$IFNDEF MSWINDOWS}
  Named('a limit in the environment', CheckEnvironmentLimit);
  {$ENDIF}
  Named('files', CheckFiles);
  Named('last value', CheckLastValue);
  if ExitCode <> 0 then Halt(ExitCode);
  WriteLn('Sandbox host nesting: passed');
end.
