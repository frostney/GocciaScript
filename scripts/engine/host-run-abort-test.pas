program RunAbortTest;

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.InstructionBudget,
  Goccia.RegExp.Compiler,
  Goccia.Regex,
  Goccia.VM;

type
  TAbortRequester = class(TThread)
  private
    FGate: PRTLEvent;
    FHandle: IGocciaAbortHandle;
    FRequestedAt: QWord;
    FReadyAt: QWord;
    FReadyFile: string;
    FDelayMs: Cardinal;
    FTolerant: Boolean;
    FOtherOutput: UnicodeString;
  protected
    procedure Execute; override;
  public
    { the request comes ADelayMs after the run prints "ready", or once AReadyFile exists. Other output raises, or,
      ATolerant, is kept in OtherOutput }
    constructor Create(const AHandle: IGocciaAbortHandle; const AReadyFile: string = ''; ADelayMs: Cardinal = 25;
      ATolerant: Boolean = False);
    destructor Destroy; override;
    procedure Console(const AMethod, ALine: UnicodeString);
    property RequestedAt: QWord read FRequestedAt;
    { when the run printed "ready"; 0 while it has not }
    property ReadyAt: QWord read FReadyAt;
    property OtherOutput: UnicodeString read FOtherOutput;
  end;

constructor TAbortRequester.Create(const AHandle: IGocciaAbortHandle; const AReadyFile: string; ADelayMs: Cardinal;
  ATolerant: Boolean);
begin
  inherited Create(True);
  FHandle := AHandle;
  FReadyFile := AReadyFile;
  FDelayMs := ADelayMs;
  FTolerant := ATolerant;
  FGate := RTLEventCreate;
  Start;
end;

destructor TAbortRequester.Destroy;
begin
  RTLEventSetEvent(FGate);
  WaitFor;
  RTLEventDestroy(FGate);
  inherited Destroy;
end;

procedure TAbortRequester.Execute;
var Deadline: QWord;
begin
  RTLEventWaitFor(FGate);
  if FReadyFile = '' then Sleep(FDelayMs)
  else
  begin
    Deadline := GetTickCount64 + 3000;
    while not FileExists(FReadyFile) and (GetTickCount64 < Deadline) do Sleep(5);
  end;
  FRequestedAt := GetTickCount64;
  FHandle.Request;
end;

procedure TAbortRequester.Console(const AMethod, ALine: UnicodeString);
begin
  if ALine = 'ready' then
  begin
    FReadyAt := GetTickCount64;
    RTLEventSetEvent(FGate);
  end
  else if FTolerant then FOtherOutput := FOtherOutput + ALine + ' '
  else raise Exception.Create('Unexpected script output: ' + ALine);
end;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

var
  { the handle guest code cancels its own run through, and the requests still to make once }
  CurrentAbort: IGocciaAbortHandle;
  AbortAtTop, AbortInTimeZone: Boolean;
  TimeZoneCalls: Integer;

var
  TouchPath: string;

{ marks TouchPath modified two seconds ahead, so the next import of it loads it again (ADR 0139) }
function TouchModule(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
begin
  FileSetDate(TouchPath, DateTimeToFileDate(Now + 2 / SecsPerDay));
  AResult := VUndefined;
  Result := True;
end;

{ waits on an event nobody sets, through WaitForRunEvent, for longer than CheckActiveAbort allows: only the abort
  handle's wake ends the wait in time, not a polling interval of the code that waits }
function WaitForRunEventNative(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
var Event: PRTLEvent;
begin
  Event := RTLEventCreate;
  try
    WaitForRunEvent(Event, 5000);
  finally
    RTLEventDestroy(Event);
  end;
  AResult := VUndefined;
  Result := True;
end;

function RequestAbort(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
begin
  if CurrentAbort <> nil then CurrentAbort.Request;
  AResult := VUndefined;
  Result := True;
end;

var
  SecondNativeEntered: Boolean;

function MarkEntered(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
begin
  SecondNativeEntered := True;
  AResult := VUndefined;
  Result := True;
end;

function RequestAbortAndThrow(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
begin
  if CurrentAbort <> nil then CurrentAbort.Request;
  Result := ThrowTypeError('native failure after the request');
end;

function RequestAbortAtTop(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
begin
  if AbortAtTop and (CurrentAbort <> nil) then CurrentAbort.Request;
  AbortAtTop := False;
  AResult := VUndefined;
  Result := True;
end;

function RequestAbortInTimeZone(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
begin
  Inc(TimeZoneCalls);
  if AbortInTimeZone and (CurrentAbort <> nil) then CurrentAbort.Request;
  AbortInTimeZone := False;
  AResult := VUndefined;
  Result := True;
end;

{ searchesUntilStopped(): the interrupt set after one search of a pattern, how many more searches go through before one
  sees it (at most 8). The first count is for searches that match, the second for searches that find nothing: each takes
  20,000 to 40,000 steps of the matcher, less than one look. The next three are for a single skip to the next start
  position over three million code units, by a text, by a set of characters and by lines, which looks on its way.
  The next is for an attempt whose greedy loop goes back over as many at once, after a short search, so that no look is
  due before it. The last is for 3,000 loops in a row that all end without a place to go back to: about 12,000 steps, of
  which the way back is a quarter }
function SearchesUntilStopped(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;

  function Repeated(const AText: UnicodeString; ACount: Integer): UnicodeString;
  var I: Integer;
  begin
    Result := '';
    for I := 1 to ACount do Result := Result + AText;
  end;

  function Count(const APattern: UnicodeString; const AText: UnicodeString; AMatches: Boolean; AShortFirst: Boolean = False): Integer;
  var Matcher: TRegexMatcher;
  begin
    Result := 0;
    Matcher := TRegexMatcher.Create(CompileRegExp(APattern, ''), APattern);
    try
      Check(Matcher.Exec(PWideChar(AText), Length(AText), 0, False) = AMatches, 'the search of ' + APattern + ' went wrong');
      if AShortFirst then Matcher.Exec(PWideChar(AText), 1, 0, False);
      Interrupt := 1;
      while (Result < 8) and (Matcher.Exec(PWideChar(AText), Length(AText), 0, False) = AMatches) and
        not Matcher.Interrupted do Inc(Result);
    finally
      Interrupt := 0;
      Matcher.Free;
    end;
  end;

begin
  AResult := StrFromUnicode(IntToStr(Count('(?:a|x)*b', StringOfChar(WideChar('a'), 10000) + 'b', True)) + ' ' +
    IntToStr(Count('a[bc]', StringOfChar(WideChar('a'), 10000), False)) + ' ' +
    IntToStr(Count('bc', StringOfChar(WideChar('a'), 3000000), False)) + ' ' +
    IntToStr(Count('[b-h]', StringOfChar(WideChar('a'), 3000000), False)) + ' ' +
    IntToStr(Count('(?m:^)b', StringOfChar(WideChar('a'), 3000000), False)) + ' ' +
    IntToStr(Count('^[^]*b', StringOfChar(WideChar('a'), 3000000), False, True)) + ' ' +
    IntToStr(Count('^(?:[ab]*bc){3000}d', Repeated('abc', 3000), False)));
  Result := True;
end;

procedure InstallAbortNatives(AEngine: TGocciaEngine);
var ErrorText: UnicodeString;
begin
  Check(AEngine.PrepareHost(ErrorText), ErrorText);
  Check(InjectGlobalBinding('requestAbort', NewNativeFunction(@RequestAbort, 'requestAbort', 0)) and
    InjectGlobalBinding('requestAbortAndThrow', NewNativeFunction(@RequestAbortAndThrow, 'requestAbortAndThrow', 0)) and
    InjectGlobalBinding('markEntered', NewNativeFunction(@MarkEntered, 'markEntered', 0)) and
    InjectGlobalBinding('waitForRunEvent', NewNativeFunction(@WaitForRunEventNative, 'waitForRunEvent', 0)) and
    InjectGlobalBinding('touchModule', NewNativeFunction(@TouchModule, 'touchModule', 0)) and
    InjectGlobalBinding('requestAbortAtTop', NewNativeFunction(@RequestAbortAtTop, 'requestAbortAtTop', 0)) and
    InjectGlobalBinding('requestAbortInTimeZone',
      NewNativeFunction(@RequestAbortInTimeZone, 'requestAbortInTimeZone', 0)), 'could not install abort natives');
end;

{ a long text that repeat or a pad writes is charged one instruction for each look at the run's limits, one per 65,536
  code units (#3408): 1,024 of them for 2^26. The time a look would save cannot be told from a slow machine's, the
  charge can }
procedure CheckLongFillsLook(AEngine: TGocciaEngine);
const
  UNITS = 1 shl 26;
  LOOKS = UNITS div 65536;
  { the last one writes the text twice: repeated, and copied beside its padding }
  Fills: array[0..3] of UnicodeString = ('"ab".repeat(COUNT / 2)', '"x".padStart(COUNT + 1, "abc")',
    '"x".padEnd(COUNT + 1)', '"ab".repeat(COUNT / 2).padEnd(COUNT + 1)');
  Written: array[0..3] of Integer = (1, 1, 1, 2);
var
  I: Integer;
  Charged: array[Boolean] of QWord;
  Long: Boolean;
  Source: UnicodeString;
  RunResult: TGocciaRunResult;
begin
  AEngine.MeasureInstructions := True;
  for I := 0 to High(Fills) do
  begin
    for Long := False to True do
    begin
      if Long then Source := IntToStr(UNITS) else Source := '8';
      Source := '{ const COUNT = ' + Source + '; const text = ' + Fills[I] + '; text.length; }';
      RunResult := AEngine.Run('fill.js', Source);
      Check(RunResult.Ok and RunResult.HasInstructionCount, 'a fill failed: ' + RunResult.ErrorMessage);
      Charged[Long] := RunResult.InstructionCount;
    end;
    { the first copies, each twice the one before, and the last one have no look of their own }
    Check((Charged[True] >= Charged[False] + Written[I] * (LOOKS - 2)) and
      (Charged[True] <= Charged[False] + Written[I] * LOOKS), Fills[I] + ' of ' + IntToStr(UNITS) + ' code units was charged ' +
      IntToStr(Int64(Charged[True]) - Int64(Charged[False])) + ' instructions for its looks');
    { a budget the short run fits in ends the long one }
    AEngine.MaxInstructions := Int64(Charged[False]) + 10;
    RunResult := AEngine.Run('fill-capped.js', Source);
    AEngine.MaxInstructions := 0;
    Check(RunResult.Aborted = gaInstructionLimit, 'a fill went past its instruction limit: ' + Fills[I]);
  end;
  AEngine.MeasureInstructions := False;
end;

{ the matches of a loop such as split's share one countdown to the matcher's next look (#3408): with the interrupt set,
  a few searches go through, each shorter than the 65,536 steps between two looks, and then one stops }
procedure CheckMatchesShareCountdown(AEngine: TGocciaEngine);
var RunResult: TGocciaRunResult; Counts: TStringList;
begin
  Check(InjectGlobalBinding('searchesUntilStopped', NewNativeFunction(@SearchesUntilStopped, 'searchesUntilStopped', 0)),
    'could not install searchesUntilStopped');
  RunResult := AEngine.Run('shared-countdown.js', 'searchesUntilStopped();');
  Check(RunResult.Ok, 'the searches failed: ' + RunResult.ErrorMessage);
  Counts := TStringList.Create;
  try
    Counts.Delimiter := ' ';
    Counts.DelimitedText := UTF8Encode(RunResult.ResultText);
    Check((Counts.Count = 7) and (StrToIntDef(Counts[0], 8) <= 3) and (StrToIntDef(Counts[1], 8) <= 3) and
      (Counts[2] = '0') and (Counts[3] = '0') and (Counts[4] = '0') and (Counts[5] = '0') and
      (StrToIntDef(Counts[6], 8) <= 4),
      'searches went on after the interrupt (matching, failing, a skip by a text, a set, lines, a loop that goes ' +
      'back, loops with nothing to go back to): ' + RunResult.ResultText);
  finally
    Counts.Free;
  end;
end;

{ A request while the completion value converts: the run is cancelled and has no value. }
procedure CheckAbortDuringResult(AEngine: TGocciaEngine);
var RunResult: TGocciaRunResult;
begin
  CurrentAbort := AEngine.CaptureAbortHandle;
  RunResult := AEngine.Run('result-abort.js', '({ toString() { requestAbort(); return "late"; } });');
  CurrentAbort := nil;
  Check((RunResult.Aborted = gaHostAbort) and not RunResult.HasResult and (RunResult.ResultText = ''),
    'a cancelled run kept its completion value: ' + RunResult.ResultText);
end;

{ A run cancelled before it started leaves what earlier runs left: a FinalizationRegistry cell still cleans up. }
procedure CheckPreStartKeepsEarlierWork(AEngine: TGocciaEngine);
var
  Handle: IGocciaAbortHandle;
  RunResult: TGocciaRunResult;
begin
  RunResult := AEngine.Run('weak-register.js',
    'globalThis.cleaned = false; globalThis.target = {};' +
    'globalThis.registry = new FinalizationRegistry(() => { globalThis.cleaned = true; });' +
    'registry.register(globalThis.target, 1); 1;');
  Check(RunResult.Ok, 'weak registration failed: ' + RunResult.ErrorMessage);
  Handle := AEngine.CaptureAbortHandle;
  Handle.Request;
  RunResult := AEngine.Run('weak-cancelled.js', '1;');
  Check(RunResult.Aborted = gaHostAbort, 'pre-start cancellation was not reported');
  RunResult := AEngine.Run('weak-release.js', 'globalThis.target = undefined; 1;');
  Check(RunResult.Ok, 'weak release failed: ' + RunResult.ErrorMessage);
  RunResult := AEngine.Run('weak-check.js', 'String(globalThis.cleaned);');
  Check(RunResult.Ok and (RunResult.ResultText = 'true'),
    'a pre-start cancellation dropped an earlier run''s cleanup: ' + RunResult.ResultText + RunResult.ErrorMessage);
end;

{ A native that requests the cancellation and then throws does not hand its error to a guest catch. }
procedure CheckNativeRequestThenThrow(AEngine: TGocciaEngine);
var RunResult: TGocciaRunResult;
begin
  CurrentAbort := AEngine.CaptureAbortHandle;
  RunResult := AEngine.Run('request-then-throw.js',
    'globalThis.caught = false; try { requestAbortAndThrow(); } catch { globalThis.caught = true; } 1;');
  CurrentAbort := nil;
  Check(RunResult.Aborted = gaHostAbort, 'a native request then error was not a cancellation: ' + RunResult.ErrorMessage);
  RunResult := AEngine.Run('after-request-then-throw.js', 'String(globalThis.caught);');
  Check(RunResult.Ok and (RunResult.ResultText = 'false'), 'a guest catch ran after the host cancelled the run');
end;

{ A native that requests the cancellation and returns normally: the run ends before the next native starts, whether
  the native was called directly, through Function.prototype.call or as a bound function. }
procedure CheckNativeRequestThenReturn(AEngine: TGocciaEngine);
const
  Calls: array[0..2] of UnicodeString = ('requestAbort()', 'requestAbort.call(undefined)',
    'requestAbort.bind(undefined)()');
var RunResult: TGocciaRunResult; I: Integer;
begin
  for I := Low(Calls) to High(Calls) do
  begin
    SecondNativeEntered := False;
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run('request-then-return.js', Calls[I] + '; markEntered(); 1;');
    CurrentAbort := nil;
    Check((RunResult.Aborted = gaHostAbort) and not SecondNativeEntered,
      'a native ran after the host cancelled the run in ' + Calls[I] + ': ' + RunResult.ErrorMessage);
  end;
end;

procedure WriteModule(const ADirectory, AName: string; const ASource: UnicodeString);
var Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Text := ASource;
    Lines.SaveToFile(ADirectory + PathDelim + AName);
  finally
    Lines.Free;
  end;
end;

{ A request that wakes an Atomics.waitAsync wait whose entry spent exactly its instruction budget: the run is
  cancelled, not ended at the limit, since no charge failed before the request. The budgets rise from 1: while the
  run ends at the limit before any request, the entry did not fit; the first one that waits is the entry's cost. }
procedure CheckCancelAtSpentBudget;
const
  Source = 'Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 60000); console.log("ready");';
var
  Engine: TGocciaEngine;
  Requester: TAbortRequester;
  RunResult: TGocciaRunResult;
  Budget: Integer;
  Requested: Boolean;
begin
  for Budget := 1 to 1000 do
  begin
    Engine := TGocciaEngine.Create;
    try
      Engine.MaxInstructions := Budget;
      Requester := TAbortRequester.Create(Engine.CaptureAbortHandle);
      try
        Engine.OnConsole := Requester.Console;
        RunResult := Engine.Run('spent-budget.js', Source);
        Requested := Requester.RequestedAt <> 0;
      finally
        Engine.OnConsole := nil;
        Requester.Free;
      end;
    finally
      Engine.Free;
    end;
    if (RunResult.Aborted = gaInstructionLimit) and not Requested then Continue;
    Check(RunResult.Aborted = gaHostAbort, 'a request at a spent budget ended the run as ' +
      IntToStr(Ord(RunResult.Aborted)) + ' (budget ' + IntToStr(Budget) + '): ' + RunResult.ErrorMessage);
    Exit;
  end;
  Check(False, 'no budget let the entry finish');
end;

{ A module the cancellation interrupted evaluates again when the same path runs next, as do its imports. }
procedure CheckCancelledModuleReloads;
var
  AEngine: TGocciaEngine;
  Directory, Dependency, SourceDependency: string;
  Lines: TStringList;
  RunResult: TGocciaRunResult;
begin
  { an engine of its own, whose scripts may import from Directory }
  AEngine := TGocciaEngine.Create;
  AEngine.ResultForm := grfString;
  InstallAbortNatives(AEngine);
  Directory := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'goccia-run-abort-module-' + IntToStr(GetProcessID) +
    '-' + IntToStr(GetTickCount64);
  Check(ForceDirectories(Directory), 'could not create ' + UnicodeString(Directory));
  AEngine.ProjectRoot := Directory;
  Dependency := Directory + PathDelim + 'dependency.mjs';
  Lines := TStringList.Create;
  try
    Lines.Text := 'if (globalThis.cancelDependency) requestAbort(); const step = () => 0; step(); export const ready = 7;';
    Lines.SaveToFile(Dependency);
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run(Directory + PathDelim + 'entry.mjs',
      'globalThis.cancelDependency = true; const { ready } = await import("./dependency.mjs"); ready;');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'the dependency''s cancellation was not reported: ' + RunResult.ErrorMessage);
    RunResult := AEngine.Run(Directory + PathDelim + 'entry.mjs',
      'globalThis.cancelDependency = false; const { ready } = await import("./dependency.mjs"); ready;');
    Check(RunResult.Ok and (RunResult.ResultText = '7'),
      'a module the cancellation interrupted did not evaluate again: ' + RunResult.ResultText + RunResult.ErrorMessage);
    { a source phase import the cancelled run finished keeps its module source: the next import of the unchanged file
      gives the same object }
    AEngine.JSModuleSources := True;
    SourceDependency := Directory + PathDelim + 'source-dependency.mjs';
    Lines.Text := 'export const value = 1;';
    Lines.SaveToFile(SourceDependency);
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run(Directory + PathDelim + 'source-entry.mjs',
      'globalThis.saved = await import.source("./source-dependency.mjs"); requestAbort(); markEntered(); 1;');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'the source phase run was not cancelled: ' + RunResult.ErrorMessage);
    RunResult := AEngine.Run(Directory + PathDelim + 'source-check.mjs',
      '(await import.source("./source-dependency.mjs")) === globalThis.saved;');
    Check(RunResult.Ok and (RunResult.ResultText = 'true'),
      'a cancelled run''s source phase import lost its identity: ' + RunResult.ResultText + RunResult.ErrorMessage);
    { a record only loaded for its source (cycle-c) links a member (cycle-b) of a cycle whose root (cycle-a) the
      cancellation left suspended in top-level await: the member goes with its root, and so does the record that
      links it, so a later import of it evaluates afresh }
    WriteModule(Directory, 'cycle-a.mjs', 'import "./cycle-b.mjs"; ' +
      'await new Promise((resolve) => setTimeout(() => { requestAbort(); resolve(); }, 0)); export const a = 1;');
    WriteModule(Directory, 'cycle-b.mjs', 'import "./cycle-a.mjs"; export const b = 2;');
    WriteModule(Directory, 'cycle-c.mjs', 'import { b } from "./cycle-b.mjs"; export const c = b + 1;');
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run(Directory + PathDelim + 'cycle-entry.mjs',
      'await import.source("./cycle-c.mjs"); await import("./cycle-a.mjs"); 1;');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'the cycle run was not cancelled: ' + RunResult.ErrorMessage);
    RunResult := AEngine.Run(Directory + PathDelim + 'cycle-check.mjs',
      'const { c } = await import("./cycle-c.mjs"); c;');
    Check(RunResult.Ok and (RunResult.ResultText = '3'),
      'a record linking a cancelled cycle''s member did not evaluate again: ' + RunResult.ResultText +
      RunResult.ErrorMessage);
    { a module the cancelled run linked but never started (an import.defer namespace nobody read) stays: reading the
      saved namespace and importing the unchanged file evaluate it once }
    WriteModule(Directory, 'deferred.mjs', 'globalThis.deferredRuns = (globalThis.deferredRuns ?? 0) + 1; ' +
      'export const value = 5;');
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run(Directory + PathDelim + 'deferred-entry.mjs',
      'globalThis.deferred = await import.defer("./deferred.mjs"); requestAbort(); markEntered(); 1;');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'the deferred run was not cancelled: ' + RunResult.ErrorMessage);
    RunResult := AEngine.Run(Directory + PathDelim + 'deferred-check.mjs',
      'const read = globalThis.deferred.value; const { value } = await import("./deferred.mjs"); ' +
      '`${read} ${value} runs=${globalThis.deferredRuns}`;');
    Check(RunResult.Ok and (RunResult.ResultText = '5 5 runs=1'),
      'a linked module the cancelled run never started ran twice: ' + RunResult.ResultText + RunResult.ErrorMessage);
    { a loaded-only record whose dependency an ordinary reload replaced (its file changed) earlier in the cancelled
      run keeps its source object: that dependency did not go with the cancellation }
    WriteModule(Directory, 'reloaded-dep.mjs', 'export const dep = 1;');
    WriteModule(Directory, 'reloaded-source.mjs', 'import { dep } from "./reloaded-dep.mjs"; export const value = dep;');
    TouchPath := Directory + PathDelim + 'reloaded-dep.mjs';
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run(Directory + PathDelim + 'reloaded-entry.mjs',
      'globalThis.reloadedSource = await import.source("./reloaded-source.mjs"); touchModule(); ' +
      'await import("./reloaded-dep.mjs"); requestAbort(); markEntered(); 1;');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'the reload run was not cancelled: ' + RunResult.ErrorMessage);
    RunResult := AEngine.Run(Directory + PathDelim + 'reloaded-check.mjs',
      '(await import.source("./reloaded-source.mjs")) === globalThis.reloadedSource;');
    Check(RunResult.Ok and (RunResult.ResultText = 'true'),
      'a cancellation dropped a source whose dependency an ordinary reload replaced: ' + RunResult.ResultText +
      RunResult.ErrorMessage);
    { a record from an earlier run (its source phase import failed for a missing dependency) whose requests the
      cancelled run linked anew, to a dependency the cancellation cut short: it goes too, so a later import
      evaluates the dependency afresh instead of meeting the cancellation }
    WriteModule(Directory, 'relinked-source.mjs', 'import { dep } from "./relinked-dep.mjs"; export const value = dep + 1;');
    RunResult := AEngine.Run(Directory + PathDelim + 'relinked-missing.mjs',
      'try { await import.source("./relinked-source.mjs"); "loaded" } catch { "missing" }');
    Check(RunResult.Ok and (RunResult.ResultText = 'missing'),
      'the source import without its dependency gave ' + RunResult.ResultText + RunResult.ErrorMessage);
    WriteModule(Directory, 'relinked-dep.mjs', 'if (globalThis.cancelRelinked) requestAbort(); ' +
      'const step = () => 0; step(); export const dep = 4;');
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run(Directory + PathDelim + 'relinked-entry.mjs',
      'globalThis.cancelRelinked = true; await import.source("./relinked-source.mjs"); ' +
      'await import("./relinked-dep.mjs"); 1;');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'the relinking run was not cancelled: ' + RunResult.ErrorMessage);
    RunResult := AEngine.Run(Directory + PathDelim + 'relinked-check.mjs',
      'globalThis.cancelRelinked = false; const { value } = await import("./relinked-source.mjs"); value;');
    Check(RunResult.Ok and (RunResult.ResultText = '5'),
      'an earlier record relinked to a cancelled dependency met the cancellation: ' + RunResult.ResultText +
      RunResult.ErrorMessage);
    { a cancelled entry module: importing its file later evaluates it afresh }
    WriteModule(Directory, 'cancel-entry.mjs', 'globalThis.entryRuns = (globalThis.entryRuns ?? 0) + 1; ' +
      'if (globalThis.entryRuns === 1) requestAbort(); const step = () => 0; step(); export const value = "entry";');
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run(Directory + PathDelim + 'cancel-entry.mjs',
      'globalThis.entryRuns = (globalThis.entryRuns ?? 0) + 1; if (globalThis.entryRuns === 1) requestAbort(); ' +
      'const step = () => 0; step(); export const value = "entry";');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'the entry was not cancelled: ' + RunResult.ErrorMessage);
    RunResult := AEngine.Run(Directory + PathDelim + 'cancel-entry-check.mjs',
      'const m = await import("./cancel-entry.mjs"); m.value + " runs=" + globalThis.entryRuns;');
    Check(RunResult.Ok and (RunResult.ResultText = 'entry runs=2'),
      'a cancelled entry did not evaluate again: ' + RunResult.ResultText + RunResult.ErrorMessage);
    { a record an earlier run linked (an import.defer namespace) whose evaluation the cancelled run started: a later
      import evaluates it afresh }
    WriteModule(Directory, 'earlier-deferred.mjs', 'globalThis.earlierRuns = (globalThis.earlierRuns ?? 0) + 1; ' +
      'if (globalThis.earlierRuns === 1) requestAbort(); const step = () => 0; step(); export const value = 9;');
    RunResult := AEngine.Run(Directory + PathDelim + 'earlier-link.mjs',
      'globalThis.earlier = await import.defer("./earlier-deferred.mjs"); 1;');
    Check(RunResult.Ok, 'linking the deferred import failed: ' + RunResult.ErrorMessage);
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run(Directory + PathDelim + 'earlier-read.js', 'globalThis.earlier.value;');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'reading the deferred namespace was not cancelled: ' +
      RunResult.ErrorMessage);
    RunResult := AEngine.Run(Directory + PathDelim + 'earlier-check.mjs',
      'const { value } = await import("./earlier-deferred.mjs"); value + " runs=" + globalThis.earlierRuns;');
    Check(RunResult.Ok and (RunResult.ResultText = '9 runs=2'),
      'an earlier run''s record the cancellation cut short did not evaluate again: ' + RunResult.ResultText +
      RunResult.ErrorMessage);
  finally
    CurrentAbort := nil;
    AEngine.Free;
    Lines.Free;
    DeleteFile(Dependency);
    if SourceDependency <> '' then DeleteFile(SourceDependency);
    DeleteFile(Directory + PathDelim + 'cycle-a.mjs');
    DeleteFile(Directory + PathDelim + 'cycle-b.mjs');
    DeleteFile(Directory + PathDelim + 'cycle-c.mjs');
    DeleteFile(Directory + PathDelim + 'deferred.mjs');
    DeleteFile(Directory + PathDelim + 'reloaded-dep.mjs');
    DeleteFile(Directory + PathDelim + 'reloaded-source.mjs');
    DeleteFile(Directory + PathDelim + 'relinked-source.mjs');
    DeleteFile(Directory + PathDelim + 'relinked-dep.mjs');
    DeleteFile(Directory + PathDelim + 'cancel-entry.mjs');
    DeleteFile(Directory + PathDelim + 'earlier-deferred.mjs');
    RemoveDir(Directory);
  end;
end;

{ A cancelled host environment setup loads again: at the provider's top level, then inside its time zone call. }
procedure CheckProviderAbort;
var
  Engine: TGocciaEngine;
  Provider: TStringList;
  Directory, ProviderPath: string;
  RunResult: TGocciaRunResult;
begin
  Directory := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'goccia-run-abort-' + IntToStr(GetProcessID) + '-' +
    IntToStr(GetTickCount64);
  Check(ForceDirectories(Directory), 'could not create ' + UnicodeString(Directory));
  ProviderPath := Directory + PathDelim + 'provider.mjs';
  Provider := TStringList.Create;
  Engine := TGocciaEngine.Create;
  try
    Provider.Text := 'const step = () => 0; requestAbortAtTop(); step();' +
      'export const epochNanoseconds = () => 1700000000000000000n; export const monotonicNanoseconds = () => 0n;' +
      'export const timeZoneIdentifier = () => { requestAbortInTimeZone(); step(); return "Asia/Tokyo"; };' +
      'export const random = () => 0.25;';
    Provider.SaveToFile(ProviderPath);
    Engine.ResultForm := grfString;
    InstallAbortNatives(Engine);
    Engine.HostEnvironment := UnicodeString(ProviderPath);
    TimeZoneCalls := 0;
    AbortAtTop := True;
    CurrentAbort := Engine.CaptureAbortHandle;
    RunResult := Engine.Run('provider-top.js', '1;');
    Check((RunResult.Aborted = gaHostAbort) and (TimeZoneCalls = 0),
      'cancelling the provider at its top level was not reported: ' + RunResult.ErrorMessage);
    AbortInTimeZone := True;
    CurrentAbort := Engine.CaptureAbortHandle;
    RunResult := Engine.Run('provider-zone.js', '1;');
    Check((RunResult.Aborted = gaHostAbort) and (TimeZoneCalls = 1),
      'a provider cancelled at its top level did not load again: ' + RunResult.ErrorMessage);
    CurrentAbort := nil;
    RunResult := Engine.Run('provider-loaded.js', 'Temporal.Now.timeZoneId();');
    Check(RunResult.Ok and (RunResult.ResultText = 'Asia/Tokyo') and (TimeZoneCalls = 2),
      'a provider cancelled during its setup did not finish it: ' + RunResult.ResultText + RunResult.ErrorMessage);
  finally
    CurrentAbort := nil;
    Engine.Free;
    Provider.Free;
    DeleteFile(ProviderPath);
    RemoveDir(Directory);
  end;
end;

procedure CheckActiveAbort(AEngine: TGocciaEngine; const ASource: UnicodeString; const AReadyFile: string = '');
var
  Requester: TAbortRequester;
  RunResult: TGocciaRunResult;
  FinishedAt: QWord;
begin
  Requester := TAbortRequester.Create(AEngine.CaptureAbortHandle, AReadyFile);
  try
    AEngine.OnConsole := Requester.Console;
    RunResult := AEngine.Run('abort.js', ASource);
    FinishedAt := GetTickCount64;
    Check(RunResult.Aborted = gaHostAbort, 'run was not cancelled: ' + RunResult.ErrorMessage);
    Requester.WaitFor;
    Check(FinishedAt - Requester.RequestedAt < 600, 'the engine did not wake promptly');
    Check((AReadyFile = '') or FileExists(AReadyFile), 'the request never reached the HTTP server');
  finally
    AEngine.OnConsole := nil;
    Requester.Free;
  end;
  RunResult := AEngine.Run('reuse.js', '21 * 2;');
  Check(RunResult.Ok and (RunResult.ResultText = '42'), 'cancelled engine could not be reused');
end;

type
  { notes when a run printed "ready" }
  TReadyClock = class
  public
    ReadyAt: QWord;
    procedure Console(const AMethod, ALine: UnicodeString);
  end;

procedure TReadyClock.Console(const AMethod, ALine: UnicodeString);
begin
  if ALine = 'ready' then ReadyAt := GetTickCount64;
end;

{ The handle ends a JSON.parse under way (#2993). One parse has no back edge and makes no call, so only the parser's
  own polls see the request. Two things show that a run was stopped inside its parse and not once the parse was done.
  The first needs no clock. The runs count their instructions, and a parse charges one per value as it polls. The
  script is counted without a request, once with the parse and once without it; a parse cut short has then charged
  some of the difference and less than half of it. A parser that does not poll charges nothing before its end, or
  all of it there. The second is the time. The parse is timed without a request as the fastest of three runs, since
  a busy machine can lengthen a run but not shorten it, and its text doubles until that fastest run takes 300 ms, so
  one slow run does not settle the size; the stopped run must end in less than half that time after the request. The
  request comes a sixth of that time after "ready". The parser first copies its text, which charges nothing and takes
  a share of the parse's time (a few percent), so a delay that did not grow with that time could fall into the copy
  (#3503). An attempt that a busy machine delayed or a quieter one sped up proves nothing, so it is made again, three
  in all: with twice the delay when nothing was charged yet, with half of it when half of the parse was. }
procedure CheckAbortDuringParse(AEngine: TGocciaEngine);
const
  FIRST_COUNT = 1000000;
  LAST_COUNT = 16 * FIRST_COUNT;
  { more than the few instructions by which two forms of the script differ, and fewer than the 1,024 values the
    parser reads between two polls }
  LEAST_CHARGE = 256;
var
  Clock: TReadyClock;
  Requester: TAbortRequester;
  RunResult: TGocciaRunResult;
  Build, Source: UnicodeString;
  Count, Attempt, Sample: Integer;
  ParseMs, SampleMs, FinishedAt, RanOnMs, RequestedAfterMs, WithParse, WithoutParse, Charged: QWord;
  DelayMs: Cardinal;
begin
  Count := FIRST_COUNT;
  AEngine.MeasureInstructions := True;
  Clock := TReadyClock.Create;
  try
    AEngine.OnConsole := Clock.Console;
    repeat
      { in a block: the engine keeps a script's top-level bindings from one run to the next }
      Build := '{ const text = "[" + "12345.5,".repeat(' + IntToStr(Count) + ') + "1]"; console.log("ready"); ';
      Source := Build + 'JSON.parse(text).length; }';
      ParseMs := High(QWord);
      for Sample := 1 to 3 do
      begin
        Clock.ReadyAt := 0;
        RunResult := AEngine.Run('parse.js', Source);
        FinishedAt := GetTickCount64;
        Check(RunResult.Ok and RunResult.HasInstructionCount and (Clock.ReadyAt <> 0),
          'the parse without a request failed: ' + RunResult.ErrorMessage);
        SampleMs := FinishedAt - Clock.ReadyAt;
        if SampleMs < ParseMs then ParseMs := SampleMs;
        WithParse := RunResult.InstructionCount;
        { one run this short settles it: the fastest of the three is no longer, so the text grows }
        if (ParseMs < 300) and (Count < LAST_COUNT) then Break;
      end;
      if (ParseMs >= 300) or (Count >= LAST_COUNT) then Break;
      Count := Count * 2;
    until False;
    Check(ParseMs >= 150, 'the longest parse takes ' + IntToStr(ParseMs) + ' ms: too short to time a request against');
    RunResult := AEngine.Run('no-parse.js', Build + 'text.length; }');
    Check(RunResult.Ok and RunResult.HasInstructionCount, 'the script without its parse failed: ' + RunResult.ErrorMessage);
    WithoutParse := RunResult.InstructionCount;
    Check(WithParse >= WithoutParse + QWord(Count), 'a parse of ' + IntToStr(Count) + ' numbers was charged ' +
      IntToStr(Int64(WithParse) - Int64(WithoutParse)) + ' instructions');
  finally
    AEngine.OnConsole := nil;
    Clock.Free;
  end;
  DelayMs := ParseMs div 6;
  for Attempt := 1 to 3 do
  begin
    Requester := TAbortRequester.Create(AEngine.CaptureAbortHandle, '', DelayMs);
    try
      AEngine.OnConsole := Requester.Console;
      RunResult := AEngine.Run('parse.js', Source);
      FinishedAt := GetTickCount64;
      Check(Requester.ReadyAt <> 0, 'the run never reached its JSON.parse: ' + RunResult.ErrorMessage);
      Requester.WaitFor;
      RequestedAfterMs := Requester.RequestedAt - Requester.ReadyAt;
      { a run that ended before the request was made did not run on after it }
      if FinishedAt > Requester.RequestedAt then RanOnMs := FinishedAt - Requester.RequestedAt
      else RanOnMs := 0;
    finally
      AEngine.OnConsole := nil;
      Requester.Free;
    end;
    if RunResult.HasInstructionCount and (RunResult.InstructionCount > WithoutParse) then
      Charged := RunResult.InstructionCount - WithoutParse
    else Charged := 0;
    if (RunResult.Aborted = gaHostAbort) and (Charged >= LEAST_CHARGE) and (Charged < (WithParse - WithoutParse) div 2) and
      (RanOnMs < ParseMs div 2) then Break;
    Check(Attempt < 3, 'a request ' + IntToStr(RequestedAfterMs) + ' ms into a JSON.parse that takes ' +
      IntToStr(ParseMs) + ' ms and charges ' + IntToStr(WithParse - WithoutParse) + ' instructions did not end it there: ' +
      'the run ended ' + IntToStr(RanOnMs) + ' ms after the request with ' + IntToStr(Charged) +
      ' of them charged (' + RunResult.ErrorMessage + ')');
    if Charged < LEAST_CHARGE then DelayMs := DelayMs * 2
    else if Charged >= (WithParse - WithoutParse) div 2 then DelayMs := DelayMs div 2;
  end;
  AEngine.MeasureInstructions := False;
  RunResult := AEngine.Run('reuse.js', '21 * 2;');
  Check(RunResult.Ok and (RunResult.ResultText = '42'), 'an engine cancelled in a JSON.parse could not be reused');
end;

type
  { a shared budget without a cap. A look at the run's limits that charges nothing asks it with a charge of 0, so it
    sees each such look from the time the run prints "ready" to the next line it prints, and requests the run's abort at
    look number AAbortAt }
  TAbortAtLook = class(TInterfacedObject, IGocciaInstructionBudget)
  private
    FHandle: IGocciaAbortHandle;
    FAbortAt: Integer;
    FWatching: Boolean;
  public
    Looks: Integer;
    { the lines after "ready" }
    Output: UnicodeString;
    constructor Create(const AHandle: IGocciaAbortHandle; AAbortAt: Integer);
    procedure Console(const AMethod, ALine: UnicodeString);
    function Limit: Int64;
    function Count: QWord;
    function CountWithout(AUnits: QWord): QWord;
    function TryCharge(AUnits: QWord): Boolean;
    function Reserve(AMinUnits, AMaxUnits: QWord): QWord;
    procedure Refund(AUnits: QWord);
  end;

constructor TAbortAtLook.Create(const AHandle: IGocciaAbortHandle; AAbortAt: Integer);
begin
  inherited Create;
  FHandle := AHandle;
  FAbortAt := AAbortAt;
end;

procedure TAbortAtLook.Console(const AMethod, ALine: UnicodeString);
begin
  FWatching := ALine = 'ready';
  if not FWatching then Output := Output + ALine;
end;

function TAbortAtLook.Limit: Int64;
begin
  Result := 0;
end;

function TAbortAtLook.Count: QWord;
begin
  Result := 0;
end;

function TAbortAtLook.CountWithout(AUnits: QWord): QWord;
begin
  Result := 0;
end;

function TAbortAtLook.TryCharge(AUnits: QWord): Boolean;
begin
  if FWatching and (AUnits = 0) then
  begin
    Inc(Looks);
    if Looks = FAbortAt then FHandle.Request;
  end;
  Result := True;
end;

function TAbortAtLook.Reserve(AMinUnits, AMaxUnits: QWord): QWord;
begin
  Result := AMaxUnits;
end;

procedure TAbortAtLook.Refund(AUnits: QWord);
begin
end;

{ The handle ends a parse in the two passes over the whole text that it makes before it reads (#2999, #3950): the copy
  of the text, with a look at the limits after each 65,536 code units, and the YAML and TOML parsers' scan for control
  characters, with one after each 4,096. Each text fails its parse at a control character. Where that is the first code
  unit of 200,001, only the copy can look before the error; where it is the last of 40,001, the copy is one piece and
  only the scan can. A text of 9 code units ends with the error and no look. A long one ends with the abort at the look
  that requests it: once the pass's first, and once its last, so that the pass looks all the way through. No clock is
  read }
procedure CheckAbortBeforeReading(AEngine: TGocciaEngine);
const
  JSON_TEXT = 'Promise.resolve(JSON.parse)';
  YAML_TEXT = 'import("goccia:yaml").then((m) => m.parse)';
  YAML_DOCUMENTS = 'import("goccia:yaml").then((m) => m.parseDocuments)';
  TOML_TEXT = 'import("goccia:toml").then((m) => m.parse)';
  FIRST_FAILS = '"\u0001" + "x".repeat(COUNT)';
  LAST_FAILS = '" ".repeat(COUNT) + "\u0001"';
  COPIED = '200000';
  SCANNED = '40000';
  { the looks of a whole pass: 200,000 div 65,536 and 40,000 div 4,096 }
  COPY_LOOKS = 3;
  SCAN_LOOKS = 9;
  Passes: array[0..6] of record
    Parse, Text, Count: UnicodeString;
    Looks: Integer;
  end = (
    (Parse: JSON_TEXT; Text: FIRST_FAILS; Count: COPIED; Looks: COPY_LOOKS),
    (Parse: YAML_TEXT; Text: FIRST_FAILS; Count: COPIED; Looks: COPY_LOOKS),
    (Parse: YAML_DOCUMENTS; Text: FIRST_FAILS; Count: COPIED; Looks: COPY_LOOKS),
    (Parse: TOML_TEXT; Text: FIRST_FAILS; Count: COPIED; Looks: COPY_LOOKS),
    (Parse: YAML_TEXT; Text: LAST_FAILS; Count: SCANNED; Looks: SCAN_LOOKS),
    (Parse: YAML_DOCUMENTS; Text: LAST_FAILS; Count: SCANNED; Looks: SCAN_LOOKS),
    (Parse: TOML_TEXT; Text: LAST_FAILS; Count: SCANNED; Looks: SCAN_LOOKS)
  );
var
  I, Round, AbortAt: Integer;
  Count, Got: UnicodeString;
  Watch: TAbortAtLook;
  Budget: IGocciaInstructionBudget;
  RunResult: TGocciaRunResult;
begin
  for I := Low(Passes) to High(Passes) do
    for Round := 0 to 2 do
    begin
      { the short text, whose run is to make no look; then the long one twice }
      AbortAt := Round;
      if Round = 2 then AbortAt := Passes[I].Looks;
      if Round = 0 then Count := '8' else Count := Passes[I].Count;
      Watch := TAbortAtLook.Create(AEngine.CaptureAbortHandle, AbortAt);
      Budget := Watch;
      AEngine.InstructionBudget := Budget;
      AEngine.OnConsole := Watch.Console;
      try
        { charCodeAt joins the text's parts before the run is watched }
        RunResult := AEngine.Run('before-reading.js', '{ const COUNT = ' + Count + '; const text = ' + Passes[I].Text +
          '; text.charCodeAt(0); ' + Passes[I].Parse + '.then((parse) => { console.log("ready");' +
          'try { parse(text); } catch (e) { console.log(e.name); } finally { console.log("finally"); } }); }');
      finally
        AEngine.OnConsole := nil;
        AEngine.InstructionBudget := nil;
      end;
      Got := Passes[I].Parse + ' of ' + Passes[I].Text + ', COUNT ' + Count + ': ' + IntToStr(Watch.Looks) + ' looks, "' +
        Watch.Output + '" ' + RunResult.ErrorMessage;
      if AbortAt > 0 then
        Check((RunResult.Aborted = gaHostAbort) and (Watch.Looks = AbortAt) and (Watch.Output = ''),
          'look ' + IntToStr(AbortAt) + ' at the limits should end the parse: ' + Got)
      else
        Check(RunResult.Ok and (Watch.Looks = 0) and (Watch.Output = 'SyntaxErrorfinally'),
          'a short text should fail its parse without a look at the limits: ' + Got);
    end;
end;

{ The handle ends a YAML.parse or TOML.parse inside one long scalar or string (#2999), and the engine then parses
  again. Two texts mark where the span is read: one ends right after it with a parse error (YAML: a "]" on the next
  line; TOML: no closing quote), so its run reads the span and stops; the other ends with a control character, which
  the scan before the parse refuses, so its run ends before the span. Each is timed without a request as the fastest of
  three runs, the span doubling until the difference, the span's own time, is 100 ms. The request comes halfway
  through the span, in the first text's run, and the stopped run must end within a quarter of the span's time after
  it, where a span read whole goes on for half of it, with no catch or finally run. A request or a run that a busy
  machine delayed proves nothing, so such an attempt is made again, three in all. }
procedure CheckAbortDuringDataSpan(AEngine: TGocciaEngine);
const
  FIRST_COUNT = 10000000;
  LAST_COUNT = 160000000;
  { the span's time the text doubles towards, and the least it may take at the longest text }
  WANTED_SPAN_MS = 100;
  LEAST_SPAN_MS = 40;
  Names: array[0..1] of UnicodeString = ('yaml', 'toml');
  Opens: array[0..1] of UnicodeString = ('"a: "', '"a = \""');
  SpanEnds: array[0..1] of UnicodeString = ('"\n]"', '""');
  ScanEnds: array[0..1] of UnicodeString = ('"\n\u0001"', '"\"\n\u0001"');
var
  Clock: TReadyClock;
  Requester: TAbortRequester;
  RunResult: TGocciaRunResult;
  SpanSource, ScanSource, Other: UnicodeString;
  Count, Attempt, I: Integer;
  SpanEndMs, ScanEndMs, SpanMs, FinishedAt, RanOnMs: QWord;

  function SourceOf(const AEnd: UnicodeString): UnicodeString;
  begin
    { a script, so that its text goes with the run: the engine keeps a module and its bindings by name }
    Result := '{ const text = ' + Opens[I] + ' + "x".repeat(' + IntToStr(Count) + ') + ' + AEnd + ';' +
      'import("goccia:' + Names[I] + '").then(({ parse }) => { console.log("ready");' +
      'try { parse(text); } catch { console.log("caught"); } finally { console.log("finally"); } }); }';
  end;

  { the fastest of three runs of ASource, from its "ready" to its end }
  function Fastest(const ASource: UnicodeString): QWord;
  var
    Sample: Integer;
    SampleMs: QWord;
  begin
    Result := High(QWord);
    for Sample := 1 to 3 do
    begin
      Clock.ReadyAt := 0;
      RunResult := AEngine.Run(Names[I] + '-span.js', ASource);
      FinishedAt := GetTickCount64;
      Check(RunResult.Ok and (Clock.ReadyAt <> 0), 'the ' + Names[I] + ' parse without a request failed: ' +
        RunResult.ErrorMessage);
      SampleMs := FinishedAt - Clock.ReadyAt;
      if SampleMs < Result then Result := SampleMs;
    end;
  end;

begin
  for I := 0 to High(Names) do
  begin
    Count := FIRST_COUNT;
    Clock := TReadyClock.Create;
    try
      AEngine.OnConsole := Clock.Console;
      repeat
        SpanSource := SourceOf(SpanEnds[I]);
        ScanSource := SourceOf(ScanEnds[I]);
        SpanEndMs := Fastest(SpanSource);
        ScanEndMs := Fastest(ScanSource);
        if SpanEndMs > ScanEndMs then SpanMs := SpanEndMs - ScanEndMs
        else SpanMs := 0;
        if (SpanMs >= WANTED_SPAN_MS) or (Count >= LAST_COUNT) then Break;
        Count := Count * 2;
      until False;
    finally
      AEngine.OnConsole := nil;
      Clock.Free;
    end;
    Check(SpanMs >= LEAST_SPAN_MS, 'the longest ' + Names[I] + ' span takes ' + IntToStr(SpanMs) +
      ' ms: too short to time a request against');
    for Attempt := 1 to 3 do
    begin
      Requester := TAbortRequester.Create(AEngine.CaptureAbortHandle, '', ScanEndMs + SpanMs div 2, True);
      try
        AEngine.OnConsole := Requester.Console;
        RunResult := AEngine.Run(Names[I] + '-span.js', SpanSource);
        FinishedAt := GetTickCount64;
        Check(Requester.ReadyAt <> 0, 'the run never reached its ' + Names[I] + ' parse: ' + RunResult.ErrorMessage);
        Requester.WaitFor;
        if FinishedAt > Requester.RequestedAt then RanOnMs := FinishedAt - Requester.RequestedAt
        else RanOnMs := 0;
        Other := Requester.OtherOutput;
      finally
        AEngine.OnConsole := nil;
        Requester.Free;
      end;
      { a request that came after the span finds a catch or finally run, or the run ended: an attempt made again }
      if (RunResult.Aborted = gaHostAbort) and (Other = '') and (RanOnMs < SpanMs div 4) then Break;
      Check(Attempt < 3, 'a request in a ' + Names[I] + ' span of ' + IntToStr(Count) + ' code units, read in ' +
        IntToStr(SpanMs) + ' ms after ' + IntToStr(ScanEndMs) + ' ms, did not end it there: the run ended ' +
        IntToStr(RanOnMs) + ' ms after the request (' + Other + RunResult.ErrorMessage + ')');
    end;
  end;
  RunResult := AEngine.Run('parse-reuse.mjs', 'import { parse as y } from "goccia:yaml";' +
    'import { parse as t } from "goccia:toml";' +
    '[y("a: [1, 2]").a.length, t("b = 3").b, JSON.parse("[4]")[0]].join(" ");');
  Check(RunResult.Ok and (RunResult.ResultText = '2 3 4'),
    'an engine cancelled in a parse could not parse again: ' + RunResult.ResultText + RunResult.ErrorMessage);
end;

{ Once the scanner has read a long plain YAML scalar, resolving it (null, a boolean, a number or a string) reads no
  more of its text: a pass over it there would run with no look at the limits, after the span the request is timed
  against (#2999). The same scalar tagged !!str is a string without that step, so the two parse in about the same time,
  each timed as the fastest of three runs; a plain scalar compared with "null", "true" and "false" whole took about a
  third longer. A busy machine can delay one run, so the comparison is made again, three times in all. }
procedure CheckYAMLPlainScalarEndsWithItsScan(AEngine: TGocciaEngine);
const
  COUNT = 20000000;
  LEAST_TAGGED_MS = 40;
  Opens: array[0..1] of UnicodeString = ('"a: "', '"a: !!str "');
var
  Clock: TReadyClock;
  RunResult: TGocciaRunResult;
  Attempt: Integer;
  Times: array[0..1] of QWord;

  { the fastest of three runs of the text that AOpen starts, from its "ready" to its end }
  function Fastest(const AOpen: UnicodeString): QWord;
  var
    Sample: Integer;
    FinishedAt, SampleMs: QWord;
  begin
    Result := High(QWord);
    for Sample := 1 to 3 do
    begin
      Clock.ReadyAt := 0;
      RunResult := AEngine.Run('yaml-plain.js', '{ const text = ' + AOpen + ' + "x".repeat(' + IntToStr(COUNT) +
        ') + "\n"; import("goccia:yaml").then(({ parse }) => { console.log("ready"); parse(text).a.length; }); }');
      FinishedAt := GetTickCount64;
      Check(RunResult.Ok and (Clock.ReadyAt <> 0), 'the YAML parse of one long scalar failed: ' +
        RunResult.ErrorMessage);
      SampleMs := FinishedAt - Clock.ReadyAt;
      if SampleMs < Result then Result := SampleMs;
    end;
  end;

begin
  Clock := TReadyClock.Create;
  try
    AEngine.OnConsole := Clock.Console;
    for Attempt := 1 to 3 do
    begin
      Times[0] := Fastest(Opens[0]);
      Times[1] := Fastest(Opens[1]);
      Check(Times[1] >= LEAST_TAGGED_MS, 'the tagged scalar parses in ' + IntToStr(Times[1]) +
        ' ms: too short to compare against');
      if Times[0] <= Times[1] + Times[1] div 8 then Break;
      Check(Attempt < 3, 'a plain YAML scalar of ' + IntToStr(COUNT) + ' code units parses in ' + IntToStr(Times[0]) +
        ' ms, the same scalar tagged !!str in ' + IntToStr(Times[1]) + ' ms: resolving the plain one reads its text again');
    end;
  finally
    AEngine.OnConsole := nil;
    Clock.Free;
  end;
end;

type
  { requests the old handle when the next run says it is ready, and tells that run once the request was made }
  TStaleRequester = class(TThread)
  private
    FGate, FDone: PRTLEvent;
    FHandle: IGocciaAbortHandle;
  protected
    procedure Execute; override;
  public
    { set by the worker once Request returned; read on the engine thread inside the run }
    RequestMade: LongInt;
    Acknowledged: Boolean;
    constructor Create(const AHandle: IGocciaAbortHandle);
    destructor Destroy; override;
    procedure Console(const AMethod, ALine: UnicodeString);
  end;

constructor TStaleRequester.Create(const AHandle: IGocciaAbortHandle);
begin
  inherited Create(True);
  FHandle := AHandle;
  FGate := RTLEventCreate;
  FDone := RTLEventCreate;
  Start;
end;

destructor TStaleRequester.Destroy;
begin
  RTLEventSetEvent(FGate);
  WaitFor;
  RTLEventDestroy(FGate);
  RTLEventDestroy(FDone);
  inherited Destroy;
end;

procedure TStaleRequester.Execute;
begin
  RTLEventWaitFor(FGate);
  FHandle.Request;
  InterLockedExchange(RequestMade, 1);
  RTLEventSetEvent(FDone);
end;

procedure TStaleRequester.Console(const AMethod, ALine: UnicodeString);
begin
  if ALine <> 'ready' then raise Exception.Create('Unexpected script output: ' + ALine);
  RTLEventSetEvent(FGate);
  { the run goes on only once the old handle's request was made, so the request overlaps it }
  RTLEventWaitFor(FDone, 3000);
  { only a request the worker made while this run waited proves the overlap }
  Acknowledged := InterLockedCompareExchange(RequestMade, 0, 0) = 1;
end;

procedure CheckLateAbort(AEngine: TGocciaEngine);
var
  OldHandle: IGocciaAbortHandle;
  Requester: TStaleRequester;
  RunResult: TGocciaRunResult;
begin
  OldHandle := AEngine.CaptureAbortHandle;
  RunResult := AEngine.Run('prior.js', '1;');
  Check(RunResult.Ok, 'first run failed');
  Requester := TStaleRequester.Create(OldHandle);
  try
    AEngine.OnConsole := Requester.Console;
    { the next run has a handle of its own, which nothing requests }
    AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run('next.mjs', 'console.log("ready"); let n = 0; for (const i of [1, 2, 3]) n += i; n * 7;');
    Check(Requester.Acknowledged and RunResult.Ok and (RunResult.ResultText = '42'),
      'late cancellation reached a later run: ' + RunResult.ErrorMessage);
  finally
    AEngine.OnConsole := nil;
    Requester.Free;
  end;
end;

var
  { whether stopsInside's call stopped before its end }
  StoppedInside: Boolean;

{ stopsInside(f, this, argument): requests the run's abort and calls the native f itself, so that only f's own looks at
  the limits can see the request. stopsInside(operator, a, b): the engine's own function for that operator. A script's
  a === b cannot follow the request, which stops a run after any call }
function StopsInside(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
var
  Value: TValue;
  Op: UnicodeString;
  Equal: Boolean;
  Hashes: array[2..4] of UInt32;
  Atoms: array[2..4] of Pointer;
  I, Order: Integer;
begin
  Check(AArgc <= High(Hashes), 'stopsInside was given too many arguments');
  for I := Low(Hashes) to AArgc do
    if IsString(AArgs[I]) then
    begin
      Hashes[I] := StrOf(AArgs[I])^.Hash;
      Atoms[I] := StrOf(AArgs[I])^.Atom;
    end;
  CurrentAbort.Request;
  AResult := VUndefined;
  if IsObject(AArgs[1]) then
    Result := TNativeFn(ObjOf(AArgs[1])^.Native)(@AArgs[2], AArgc - 2, Value)
  else
  begin
    Op := StrToUnicode(StrOf(AArgs[1]));
    if Op = '===' then
      Result := StrictEqualsStatus(AArgs[2], AArgs[3]) >= 0
    else if Op = '==' then
      Result := LooseEquals(AArgs[2], AArgs[3], Equal)
    else
      Result := TryStrCompare(StrOf(AArgs[2]), StrOf(AArgs[3]), Order);
  end;
  StoppedInside := not Result;
  if Result then Exit;
  { a hash or a copy that was cut short is not the string's }
  for I := Low(Hashes) to AArgc do
    if IsString(AArgs[I]) and (StrOf(AArgs[I])^.Len > STR_CMP_POLL_UNITS) then
      Check((StrOf(AArgs[I])^.Hash = Hashes[I]) and (StrOf(AArgs[I])^.Atom = Atoms[I]),
        'a stopped call left a hash or an atom on its text');
end;

{ replaceStopsInside(replace, text, pattern, requestAbort): calls the native replace itself, so that only the copies it
  makes after its replacer has requested the abort can see the request }
function ReplaceStopsInside(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
var
  Value: TValue;
begin
  AResult := VUndefined;
  Result := TNativeFn(ObjOf(AArgs[1])^.Native)(@AArgs[2], AArgc - 2, Value);
  StoppedInside := not Result;
end;

{ A built-in that reads a whole string looks at the run's limits as it goes (#3433). The abort is requested before the
  call, so no clock decides: a short text is done before the first look, a long one stops at it. }
procedure CheckStringBuiltinsLook(AEngine: TGocciaEngine);
const
  Calls: array[0..33] of record
    Text, Call: UnicodeString;
  end = (
    (Text: '"\u00e9".repeat(COUNT)'; Call: 'String.prototype.normalize, text, "NFC"'),
    (Text: '"\u00e9".repeat(COUNT)'; Call: 'String.prototype.normalize, text, "NFD"'),
    (Text: '"a" + "\u0301\u0316".repeat(COUNT)'; Call: 'String.prototype.normalize, text, "NFC"'),
    (Text: '"\u03a3".repeat(COUNT)'; Call: 'String.prototype.toLowerCase, text'),
    (Text: '"\u03c3".repeat(COUNT)'; Call: 'String.prototype.toUpperCase, text'),
    (Text: '"\u00e9".repeat(COUNT)'; Call: 'encodeURIComponent, undefined, text'),
    (Text: '"a".repeat(COUNT)'; Call: 'encodeURI, undefined, text'),
    (Text: '"%41".repeat(COUNT)'; Call: 'decodeURIComponent, undefined, text'),
    (Text: '"%41".repeat(COUNT)'; Call: 'decodeURI, undefined, text'),
    (Text: '"0".repeat(COUNT) + "1"'; Call: 'parseInt, undefined, text'),
    (Text: '"0".repeat(COUNT) + "1"'; Call: 'parseFloat, undefined, text'),
    (Text: '"0".repeat(COUNT) + "1"'; Call: 'BigInt, undefined, text'),
    (Text: '"a".repeat(COUNT)'; Call: 'JSON.stringify, undefined, text'),
    { one search that goes past the whole text }
    (Text: '"a".repeat(COUNT)'; Call: 'String.prototype.split, text, /,/'),
    (Text: '"a".repeat(COUNT)'; Call: '"===", text, "a".repeat(COUNT - 1) + "a"'),
    (Text: '"a".repeat(COUNT)'; Call: '"==", text, "a".repeat(COUNT - 1) + "a"'),
    (Text: '"a".repeat(COUNT)'; Call: '"<", text, "a".repeat(COUNT) + "b"'),
    (Text: '"a".repeat(COUNT)'; Call: 'Array.prototype.includes, ["a".repeat(COUNT - 1) + "b"], text'),
    { texts shorter than the piece one comparison reads between two looks }
    (Text: '"a".repeat(20)'; Call: 'Array.prototype.includes, Array(COUNT).fill("a".repeat(19) + "b"), text'),
    (Text: '"a".repeat(20)'; Call: 'Array.prototype.indexOf, Array(COUNT).fill("a".repeat(19) + "b"), text'),
    (Text: '"a".repeat(20)'; Call: 'Array.prototype.lastIndexOf, Array(COUNT).fill("a".repeat(19) + "b"), text'),
    { a key is hashed (#3476) }
    (Text: '"a".repeat(COUNT)'; Call: 'Symbol, undefined, text'),
    (Text: '"a".repeat(COUNT)'; Call: 'Symbol.for, undefined, text'),
    (Text: '"a".repeat(COUNT)'; Call: 'Object.prototype.hasOwnProperty, {}, text'),
    (Text: '"a".repeat(COUNT)'; Call: 'Reflect.get, undefined, {}, text'),
    (Text: '"a".repeat(COUNT)'; Call: 'Map.prototype.get, new Map(), text'),
    (Text: '"a".repeat(COUNT)'; Call: 'Map.prototype.set, new Map(), text, 1'),
    (Text: '"a".repeat(COUNT)'; Call: 'Map.prototype.has, new Map(), text'),
    (Text: '"a".repeat(COUNT)'; Call: 'Map.prototype.delete, new Map(), text'),
    (Text: '"a".repeat(COUNT)'; Call: 'Set.prototype.add, new Set(), text'),
    { a Map has hashed the text. Its characters are then copied into the key a proxy's trap gets or the registry
      keeps, or compared with a property name's equal ones (a write made that name; a read of a text no object
      holds makes no key, ADR 0389) }
    (Text: '(t => (new Map([[t, 1]]), t))("b".repeat(COUNT))'; Call: 'Reflect.has, undefined, new Proxy({}, {}), text'),
    (Text: '(t => (new Map([[t, 1]]), t))("c".repeat(COUNT))'; Call: 'Symbol.for, undefined, text'),
    (Text: '(t => (({})["d".repeat(COUNT)] = 1, new Map([[t, 1]]), t))("d".repeat(COUNT))'; Call: 'Object.prototype.hasOwnProperty, {}, text'),
    { the text is a property name already, and the symbol's key is a copy of it }
    (Text: '(t => (({})[t] = 1, t))("e".repeat(COUNT))'; Call: 'Symbol, undefined, text')
  );
  { the text before a replace's match and the text after it }
  Replaced: array[0..1] of UnicodeString = ('"a".repeat(COUNT) + "b"', '"b" + "a".repeat(COUNT)');
var
  I: Integer;
  Long: Boolean;
  Count: UnicodeString;
  RunResult: TGocciaRunResult;
begin
  Check(InjectGlobalBinding('stopsInside', NewNativeFunction(@StopsInside, 'stopsInside', 0)),
    'could not install stopsInside');
  for I := Low(Calls) to High(Calls) do
    for Long := False to True do
    begin
      if Long then Count := '2000000' else Count := '8';
      StoppedInside := not Long;
      CurrentAbort := AEngine.CaptureAbortHandle;
      RunResult := AEngine.Run('string-builtin.js', '{ const COUNT = ' + Count + '; const text = ' + Calls[I].Text +
        '; stopsInside(' + Calls[I].Call + '); }');
      CurrentAbort := nil;
      Check(RunResult.Aborted = gaHostAbort, 'the run was not cancelled: ' + Calls[I].Call + ': ' + RunResult.ErrorMessage);
      Check(StoppedInside = Long, 'a call with a text of ' + Count + ' did not go as far as it should: ' + Calls[I].Call + ' with ' + Calls[I].Text);
    end;
  Check(InjectGlobalBinding('replaceStopsInside', NewNativeFunction(@ReplaceStopsInside, 'replaceStopsInside', 0)),
    'could not install replaceStopsInside');
  for I := Low(Replaced) to High(Replaced) do
    for Long := False to True do
    begin
      if Long then Count := '2000000' else Count := '8';
      StoppedInside := not Long;
      CurrentAbort := AEngine.CaptureAbortHandle;
      RunResult := AEngine.Run('replace.js', 'replaceStopsInside(String.prototype.replace, ((COUNT) => ' + Replaced[I] + ')(' + Count +
        '), /b/, requestAbort);');
      CurrentAbort := nil;
      Check((RunResult.Aborted = gaHostAbort) and (StoppedInside = Long), 'the copy of a replace of ' + Count +
        ' did not go as far as it should: ' + Replaced[I] + ': ' + RunResult.ErrorMessage);
    end;
  RunResult := AEngine.Run('string-builtins-reuse.js',
    '["e\u0301".normalize("NFC"), "\u00c9".toLowerCase(), encodeURIComponent("\u00e9"), parseInt("0042"), Number("0042"), ' +
    'JSON.stringify("hi"), decodeURIComponent("%41"), new TextEncoder().encode("a").length, String(BigInt("007")), Symbol.keyFor(Symbol.for("k")), ' +
    'new Map([["m", 3]]).get("m")].join("|");');
  Check(RunResult.Ok and (RunResult.ResultText = #$00E9'|'#$00E9'|%C3%A9|42|42|"hi"|A|1|7|k|3'),
    'engine could not run string built-ins after abort: ' + RunResult.ResultText + RunResult.ErrorMessage);
end;

var
  { how long Number took without and with the run's abort requested }
  NumberWhole, NumberStopped: QWord;

{ timeNumber(text): converts text, requests the run's abort and converts it again }
function TimeNumber(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
var
  Started: QWord;
  Value: Double;
begin
  AResult := VUndefined;
  Started := GetTickCount64;
  Result := ToNumberV(AArgs[1], Value) and (Value = 1);
  NumberWhole := GetTickCount64 - Started;
  if not Result then Exit;
  CurrentAbort.Request;
  Started := GetTickCount64;
  Result := ToNumberV(AArgs[1], Value);
  NumberStopped := GetTickCount64 - Started;
end;

{ Number and unary +, which convert a string with ToNumberV, look too (#3433). The conversion of any string ends a run
  whose abort is requested, so only the time tells whether it stopped inside the text }
procedure CheckNumberConversionLooks(AEngine: TGocciaEngine);
var
  Zeros: Integer;
  RunResult: TGocciaRunResult;
begin
  Check(InjectGlobalBinding('timeNumber', NewNativeFunction(@TimeNumber, 'timeNumber', 0)),
    'could not install timeNumber');
  Zeros := 25000000;
  repeat
    NumberWhole := 0;
    NumberStopped := High(QWord);
    CurrentAbort := AEngine.CaptureAbortHandle;
    RunResult := AEngine.Run('number.js', 'timeNumber("0".repeat(' + IntToStr(Zeros) + ') + "1");');
    CurrentAbort := nil;
    Check(RunResult.Aborted = gaHostAbort, 'the run was not cancelled in Number: ' + RunResult.ErrorMessage);
    { long enough for the clock's steps, or the longest text tried }
    if (NumberWhole >= 200) or (Zeros >= 200000000) then Break;
    Zeros := Zeros * 2;
  until False;
  Check(NumberStopped * 2 <= NumberWhole, 'Number of ' + IntToStr(Zeros) + ' zeros and a one took ' +
    IntToStr(NumberStopped) + ' ms with the abort requested, ' + IntToStr(NumberWhole) + ' ms without');
end;

{ Long-string built-ins charge zero extra instruction units for their deadline polls (#3433): the difference between
  calling the built-in and just preparing its input is the same at length 8 and length 100,000. }
procedure CheckStringBuiltinsChargeNoExtraInstructions(AEngine: TGocciaEngine);
const
  Calls: array[0..14] of record
    Name: UnicodeString;
    Make: UnicodeString;
    Invoke: UnicodeString;
  end = (
    (Name: 'normalize NFC'; Make: '"\u00e9".repeat(N)'; Invoke: 's.normalize("NFC");'),
    (Name: 'normalize NFD'; Make: '"\u00e9".repeat(N)'; Invoke: 's.normalize("NFD");'),
    (Name: 'toLowerCase'; Make: '"\u00e9".repeat(N)'; Invoke: 's.toLowerCase();'),
    (Name: 'toUpperCase'; Make: '"\u00e9".repeat(N)'; Invoke: 's.toUpperCase();'),
    (Name: 'toLocaleLowerCase'; Make: '"\u00e9".repeat(N)'; Invoke: 's.toLocaleLowerCase();'),
    (Name: 'toLocaleLowerCase tr'; Make: '"\u0130".repeat(N)'; Invoke: 's.toLocaleLowerCase("tr");'),
    (Name: 'encodeURIComponent'; Make: '"\u00e9".repeat(N)'; Invoke: 'encodeURIComponent(s);'),
    (Name: 'decodeURIComponent'; Make: '"%41".repeat(N)'; Invoke: 'decodeURIComponent(s);'),
    (Name: 'parseInt'; Make: '"0".repeat(N) + "1"'; Invoke: 'parseInt(s);'),
    (Name: 'parseFloat'; Make: '"0".repeat(N) + "1"'; Invoke: 'parseFloat(s);'),
    (Name: 'Number'; Make: '"0".repeat(N) + "1"'; Invoke: 'Number(s);'),
    (Name: 'unary +'; Make: '"0".repeat(N) + "1"'; Invoke: '+s;'),
    (Name: 'JSON.stringify'; Make: '"a".repeat(N)'; Invoke: 'JSON.stringify(s);'),
    (Name: 'TextEncoder.encode'; Make: '"\u00e9".repeat(N)'; Invoke: 'new TextEncoder().encode(s);'),
    (Name: 'BigInt'; Make: '"0".repeat(N) + "1"'; Invoke: 'BigInt(s);')
  );
var
  I: Integer;
  ShortCost, LongCost, BaseCount, CallCount: QWord;
  RunResult: TGocciaRunResult;

  function Measure(const ASource: UnicodeString): QWord;
  begin
    RunResult := AEngine.Run('measure-str.js', ASource);
    Check(RunResult.Ok and RunResult.HasInstructionCount, 'measure failed: ' + RunResult.ErrorMessage);
    Result := RunResult.InstructionCount;
  end;

begin
  AEngine.MeasureInstructions := True;
  try
    for I := Low(Calls) to High(Calls) do
    begin
      BaseCount := Measure('{ const N = 8; const s = ' + Calls[I].Make + '; s.length; }');
      CallCount := Measure('{ const N = 8; const s = ' + Calls[I].Make + '; ' + Calls[I].Invoke + ' s.length; }');
      ShortCost := CallCount - BaseCount;

      BaseCount := Measure('{ const N = 100000; const s = ' + Calls[I].Make + '; s.length; }');
      CallCount := Measure('{ const N = 100000; const s = ' + Calls[I].Make + '; ' + Calls[I].Invoke + ' s.length; }');
      LongCost := CallCount - BaseCount;

      Check(LongCost = ShortCost, Calls[I].Name + ' charged extra instructions on long input: short=' +
        IntToStr(ShortCost) + ', long=' + IntToStr(LongCost));
    end;
  finally
    AEngine.MeasureInstructions := False;
  end;
end;

{ a search stopped by the abort leaves the thread's matcher usable by the next engine on the thread (#3336) }
procedure CheckRegexNextEngine;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    CheckActiveAbort(Engine,
      'const text = ("a".repeat(20000) + "c").repeat(160); console.log("ready"); /(?:a|x)*b/.test(text);');
  finally
    Engine.Free;
  end;
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    RunResult := Engine.Run('regex-next-engine.js', '/(a)(?<=a)b/.exec("xab")[1] + "abc".replace(/b/g, "B") + /(?:a|x)*b/.test("aab");');
    Check(RunResult.Ok and (RunResult.ResultText = 'aaBctrue'), 'the next engine could not match after a stopped search: ' +
      RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

var
  Engine: TGocciaEngine;
  Profile: TLangProfile;
  Handle: IGocciaAbortHandle;
  RunResult: TGocciaRunResult;
  BaseUrl: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Profile := Engine.Profile;
    Profile.WhileLoop := True;
    Engine.Profile := Profile;
    Engine.ResultForm := grfString;
    if ParamCount = 2 then Engine.Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
    Handle := Engine.CaptureAbortHandle;
    Handle.Request;
    RunResult := Engine.Run('pre-cancel.js', 'throw new Error("cancelled code ran");');
    Check((RunResult.Aborted = gaHostAbort) and not RunResult.Compiled, 'pre-start cancellation compiled the source');
    CheckActiveAbort(Engine,
      'console.log("ready"); try { while (true) {} } catch { console.log("caught"); } finally { console.log("finally"); }');
    CheckActiveAbort(Engine,
      'console.log("ready"); Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 60000).value.then(() => console.log("settled"));');
    CheckActiveAbort(Engine,
      'console.log("ready"); Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0);');
    { a regular expression search and a lookbehind, each about a minute in a production build: the abort ends them
      inside the matcher, past their handlers, and the next run matches again (#3336) }
    CheckActiveAbort(Engine,
      '{ const text = ("a".repeat(20000) + "c").repeat(160); console.log("ready"); ' +
      'try { /(?:a|x)*b/.test(text); } catch { console.log("caught"); } finally { console.log("finally"); } }');
    CheckActiveAbort(Engine,
      '{ const text = "a".repeat(200000); console.log("ready"); ' +
      'try { /(?<=b[a]{0,15000})a/.test(text); } catch { console.log("caught"); } finally { console.log("finally"); } }');
    { the two stopped patterns among them: the engine keeps each pattern's compiled matcher }
    RunResult := Engine.Run('regex-reuse.js', '/(a)(?<=a)b/.exec("xab")[1] + "abc".replace(/b/g, "B") + "a,b".split(/,/).length + ' +
      '/(?:a|x)*b/.test("aab") + /(?<=b[a]{0,15000})a/.test("ba");');
    Check(RunResult.Ok and (RunResult.ResultText = 'aaBc2truetrue'), 'the engine could not match after a stopped search: ' +
      RunResult.ResultText + RunResult.ErrorMessage);
    if ParamCount = 2 then
    begin
      BaseUrl := ParamStr(1);
      CheckActiveAbort(Engine, 'const request = fetch("' + BaseUrl + '/sleep/1500/abort"); console.log("ready");',
        ParamStr(2));
      RunResult := Engine.Run('fetch-reuse.mjs', '(await (await fetch("' + BaseUrl + '/text")).text());');
      Check(RunResult.Ok and (RunResult.ResultText = 'hello world'), 'cancelled engine could not fetch again');
    end;
    CheckAbortDuringParse(Engine);
    CheckLateAbort(Engine);
    InstallAbortNatives(Engine);
    CheckActiveAbort(Engine, 'console.log("ready"); waitForRunEvent(); markEntered();');
    CheckMatchesShareCountdown(Engine);
    CheckLongFillsLook(Engine);
    CheckAbortDuringResult(Engine);
    CheckPreStartKeepsEarlierWork(Engine);
    CheckNativeRequestThenThrow(Engine);
    CheckNativeRequestThenReturn(Engine);
    CheckAbortBeforeReading(Engine);
    CheckAbortDuringDataSpan(Engine);
    CheckYAMLPlainScalarEndsWithItsScan(Engine);
    CheckStringBuiltinsLook(Engine);
    CheckNumberConversionLooks(Engine);
    CheckStringBuiltinsChargeNoExtraInstructions(Engine);
    RunResult := Engine.Run('reuse-after-checks.js', '21 * 2;');
    Check(RunResult.Ok and (RunResult.ResultText = '42'), 'cancelled engine could not be reused');
  finally
    Engine.Free;
  end;
  CheckRegexNextEngine;
  Handle.Request;
  CheckProviderAbort;
  CheckCancelledModuleReloads;
  CheckCancelAtSpentBudget;
  WriteLn('Host run abort tests passed');
end.
