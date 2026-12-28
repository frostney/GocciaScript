program SandboxHostNestingTest;

{ TGocciaSandboxHost as a host uses it (docs/sandbox-host.md): every run, nested runScript runs included, is on the
  thread that called Run, in an engine of its own, and so are the host's callbacks for it. A stop request from another
  thread and each limit reach the nested run that executes, and the time and the instructions of nested runs are their
  caller's, however many and however deep they are; nesting and recursion end in an error the script can catch
  on small stacks too; every engine is freed however its run ends; an exception of a host callback ends the caller's run
  with it; an engine of the host's own works over the same files (Attach); and the host reads back what a run changed.

  It links no unit of the command line, which the engine workflow checks. Compile it with scripts/engine/unit-fpc.sh:
  it needs -dPRODUCTION, because code with stack checking would refuse the stack that the engine uses.
  Prints "Sandbox host nesting: passed". }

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
    { where a callback raises an exception: line, function, memory (a function's own allocation), format, configure,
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
    { the instructions that the run At reports, as its failure is formatted }
    Reported: QWord;
    constructor Create;
    destructor Destroy; override;
    procedure Here(const AWhat: string);
    procedure Configure(const ARun: TGocciaSandboxRun);
    procedure Act(const ARun: TGocciaSandboxRun);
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
  Data.Depth := ARun.Depth;
  Data.Looks := Looks;
  if ARun.TimeoutMilliseconds > 0 then Data.EndsAt := GetTickCount64 + QWord(ARun.TimeoutMilliseconds);
  ARun.Data := Data;
  ARun.LogLine := Line;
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
    if Raises = 'audit' then ARun.Engine.AuditSink := Sink;
  end;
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
    if Relimits then ARun.Engine.LimitWithin(0, nil);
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

procedure TBox.RunEnded(const ARun: TGocciaSandboxRun);
var
  D, Caller: TRunData;
  Now_: QWord;
begin
  Here('OnRunEnded');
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
  if (Raises = 'ended') and (ARun.Depth = At) then raise EArgumentException.Create('the end failed');
end;

function TBox.TemplateFor(const ARun: TGocciaSandboxRun): TGocciaEngineTemplate;
begin
  Here('OnEngineTemplate');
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
  if (Raises = 'line') and (ALine = 'throwing') then raise EArgumentException.Create('the console failed');
end;

procedure TBox.Sink(const AEvent: TGocciaCapabilityAuditEvent);
begin
  Here('the audit sink');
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
    { however far it gets, each level's own error is caught }
    Box.Write('/deep.js', DEEP);
    R := Box.Run(DEEP);
    Check(R.Ok and (TrimRight(R.Output) = 'RangeError'), 'nested runs until the least stack is out: ' + R.Output +
      R.ErrorMessage);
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
  finally
    Host.Free;
  end;
end;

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
  finally
    Engine.Free;
    Box.Free;
  end;
end;

procedure Named(const AName: string; ATest: TTest);
begin
  try
    ATest();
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
  OnThread(CheckLeastStack, 256 * 1024, '256 KB');
  OnThread(CheckStack, 512 * 1024, '512 KB');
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
  Named('host exceptions', CheckHostExceptions);
  Named('audit', CheckAudit);
  Named('attached', CheckAttached);
  Named('files', CheckFiles);
  if ExitCode <> 0 then Halt(ExitCode);
  WriteLn('Sandbox host nesting: passed');
end.
