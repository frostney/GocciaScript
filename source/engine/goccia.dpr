program goccia;
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
uses
  {$IFDEF UNIX}cthreads,{$ENDIF} Classes, SysUtils, Math,
  Goccia.Lexer, Goccia.Parser, Goccia.SourcePipeline, Goccia.AST.Node, Goccia.Token,
  Goccia.Core, Goccia.Instructions, Goccia.Compiler, Goccia.VM, Goccia.Scan, Goccia.PreParse, Goccia.Lazy, Goccia.Builtins, Goccia.Builtins2, Goccia.RegExpV, Goccia.Eval, Goccia.Builtins3, Goccia.Promise, Goccia.Builtins4, Goccia.Atomics, Goccia.Agent, Goccia.Engine, Goccia.ObjModel, Goccia.ArrayProto, Goccia.IterHelpers, Goccia.TypedArrays, Goccia.Disposal, Goccia.Modules, Goccia.Builtins5, Goccia.Temporal, Goccia.JSON, Goccia.Date, Goccia.Intl, Goccia.HostAPI, Goccia.Weak, Goccia.Embed, Goccia.Test262, Goccia.CLI.ConfigFile, CLI.Options, CLI.Units,
  Goccia.Capabilities, Goccia.CLI.Permissions, Goccia.Coverage, Goccia.NativeLimits, Goccia.FileUtils, Goccia.TextEncoding, Goccia.TextSemantics, Goccia.ProcessEncoding, Goccia.ConsoleStreams, Goccia.EngineFault, Goccia.UnicodeStringList;

type
  { GOCCIA_SAMPLE: every millisecond, the function of the innermost frame of the thread that runs the script. The
    frame stack and its count are thread variables, so the sampler reads that thread's copies through the
    addresses it took on that thread (TopAt, Base): its own copies are empty (#3713). A run's one engine never
    leaves that thread, so the addresses stay its own (a change of engine would move them: docs/several-engines.md) }
  TSampler = class(TThread)
    TopAt: PInteger;
    Base: PFrame;
    procedure Execute; override;
  end;

var
  SampleTpl: array of Pointer;
  SampleCount: array of Integer;
  SampleN, SampleTotal, SampleHit: Integer;
  Sampler: TSampler;
  { held by the sampler or the watchdog while it reads the run's frames and templates, and from the program's end on by
    the thread that ends it (KeepRunReadersOut) }
  RunReadLock: TRTLCriticalSection;

{ An exit procedure, so before the units' finalization frees the frames and templates, however the program ends: waits
  until the sampler has taken its sample, and keeps both readers out for good. A watchdog that came first never gives
  the lock back, as it ends the process with its own status }
procedure KeepRunReadersOut;
begin
  EnterCriticalSection(RunReadLock);
end;

{ on the thread that runs the script, before the first reader starts }
procedure PrepareRunReaders;
begin
  InitCriticalSection(RunReadLock);
  AddExitProc(KeepRunReadersOut);
end;

procedure TakeSample(TopAt: PInteger; Base: PFrame);
var T: Pointer; I, F: Integer;
begin
  Inc(SampleTotal);
  { the count read before and after the frame: a sample whose count moved meanwhile is left out. A frame the run
    replaced at the same depth between the two reads gives the function of one of its frames there }
  ReadBarrier;
  F := TopAt^;
  if (F <= 0) or (F > FRAME_CAP) then Exit;
  T := PFrame(PByte(Base) + PtrInt(F - 1) * SizeOf(TFrame))^.Tpl;
  ReadBarrier;
  if (T = nil) or (TopAt^ <> F) then Exit;
  Inc(SampleHit);
  I := 0;
  while (I < SampleN) and (SampleTpl[I] <> T) do Inc(I);
  if I = SampleN then
  begin
    if SampleN >= Length(SampleTpl) then begin SetLength(SampleTpl, SampleN * 2 + 256); SetLength(SampleCount, SampleN * 2 + 256); end;
    SampleTpl[I] := T; SampleCount[I] := 0; Inc(SampleN);
  end;
  Inc(SampleCount[I]);
end;

procedure TSampler.Execute;
begin
  while not Terminated do
  begin
    Sleep(1);
    EnterCriticalSection(RunReadLock);
    try
      TakeSample(TopAt, Base);
    finally
      LeaveCriticalSection(RunReadLock);
    end;
  end;
end;

{ S as a JSON string literal }
function JsonQuote(const S: UnicodeString): UnicodeString;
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

{ a line that opens with an import declaration (not import( or import.) or an export declaration }
function HasModuleSyntax(const Src: UnicodeString): Boolean;
var I, N, J: Integer; AtLineStart: Boolean;
  function Word(const W: UnicodeString): Boolean;
  begin
    Result := (Copy(Src, J, Length(W)) = W) and ((J + Length(W) > N) or not (Src[J + Length(W)] in ['A'..'Z', 'a'..'z', '0'..'9', '_', '$']));
  end;
begin
  Result := False;
  N := Length(Src);
  AtLineStart := True;
  I := 1;
  while I <= N do
  begin
    if AtLineStart then
    begin
      J := I;
      while (J <= N) and ((Src[J] = ' ') or (Src[J] = #9)) do Inc(J);
      if J <= N then
      begin
        if Word('export') then Exit(True);
        if Word('import') then
        begin
          J := J + 6;
          while (J <= N) and ((Src[J] = ' ') or (Src[J] = #9)) do Inc(J);
          if (J <= N) and (Src[J] <> '(') and (Src[J] <> '.') then Exit(True);
        end;
      end;
    end;
    AtLineStart := (Src[I] = #10);
    Inc(I);
  end;
end;

type
  { the limits the command line gives a file's run, each 0 for none: --timeout in milliseconds, --max-instructions and
    --max-stack (--max-memory is HeapCeiling). Both modes that run a file take them from here: the plain run arms them
    itself, and --test gives them to its engine (TGocciaEngine), which arms them as GocciaTestRunner's engine does. The
    test262 host takes none (its own options refuse them) }
  TRunLimits = record
    TimeoutMs, MaxInstructions: Int64;
    MaxStack: Integer;
  end;

{ a spent limit as GocciaRunner and GocciaTestRunner name it (Goccia.CLI.FileEngine AbortErrorInfoOf): the deadline and
  the budget the command line gave, and a memory limit or the host's abort by its own text (Text) }
function SpentLimitText(Aborted: TGocciaAbort; const Limits: TRunLimits; const Text: UnicodeString): UnicodeString;
begin
  case Aborted of
    gaTimeout: Result := 'file timed out after ' + UnicodeString(IntToStr(Limits.TimeoutMs)) + 'ms';
    gaInstructionLimit: Result := 'Execution exceeded instruction limit of ' + UnicodeString(IntToStr(Limits.MaxInstructions));
  else Result := Text;
  end;
end;

{ --test: the suite error line, which says why the file has no report, and exit 0 }
procedure ReportSuiteError(const E: UnicodeString);
begin
  WriteLn('__GOCCIATEST__ ', UTF8Encode('{"suiteError":' + JsonQuote(ToWellFormedUTF16(E)) + '}'));
  Halt(0);
end;

{ --test: the file's entry ran (R), then its suites under the same limits (TGocciaEngine.RunTests); their result as one
  JSON line on stdout. A throw while registering or running a suite, or a limit spent anywhere from the entry's
  compile to the end of the report, is the suite error: a spent limit by its own text (SpentLimitText), as
  GocciaTestRunner reports the file }
procedure ReportTests(Engine: TGocciaEngine; const R: TGocciaRunResult; const Limits: TRunLimits);
var Json, E: UnicodeString; Aborted: TGocciaAbort;
begin
  if R.Aborted <> gaNone then ReportSuiteError(SpentLimitText(R.Aborted, Limits, R.ErrorText));
  if not R.Ok then ReportSuiteError(R.ErrorMessage);
  Json := ''; E := ''; Aborted := gaNone;
  if Engine.RunTests(Json, E, Aborted) and (Engine.LateError = '') then
  begin
    // a report's text is well-formed before it is encoded: an unpaired surrogate is U+FFFD, not dropped
    WriteLn('__GOCCIATEST__ ', UTF8Encode(ToWellFormedUTF16(Json)));
    Halt(0);
  end;
  if Aborted <> gaNone then ReportSuiteError(SpentLimitText(Aborted, Limits, E));
  { RunTests names suites that did not finish with an error of their own, else GocciaTestRunner's text for them; suites
    that finished leave only an exception the work they left threw after their report, which this dev entry reports
    as the suite error, without the report, where GocciaTestRunner keeps the report and adds the error as one more
    failure }
  if E = '' then E := Engine.LateError;
  ReportSuiteError(E);
end;

var
  { --max-memory was given: its value, 0 for the default ceiling, wins over a test file's goccia.json }
  MaxMemoryGiven: Boolean;

{ --test: the language profile and source type of the nearest goccia.json (Goccia.CLI.ConfigFile, as the CLIs find
  it); without one, the recommended profile }
procedure LoadTestConfig(const FileName: string; out Prof: TLangProfile; out SourceType: string;
  out ConfigJson: UnicodeString; out Caps: TGocciaCapabilities; out ModuleSources: Boolean);
var Path, V, SizeErr, Scope: string; Entries: TConfigEntryArray; I, J: Integer; Done: TUnicodeStringList;
  Vals: UnicodeString; Bytes: Int64; Req: TGocciaConfigPermissionRequest; Cap: TGocciaCapability;
  function Flag(const Key: string): Boolean;
  var V: string;
  begin
    Result := FindConfigEntry(Entries, Key, V) and (V = 'true');
  end;
begin
  Prof := Default(TLangProfile);
  Prof.Restricted := True;
  SourceType := '';
  SetLength(Entries, 0);
  Path := DiscoverConfigFile(ExtractFilePath(ExpandFileName(FileName)), ['goccia'], ['.json']);
  if Path <> '' then Entries := ParseConfigFile(Path);
  { the config's permissions, as GocciaTestRunner -P accepts them for the run }
  Caps := TGocciaCapabilities.None;
  if Path <> '' then
  begin
    Req := ReadConfigPermissionRequest(Entries, Path);
    for Cap := Low(TGocciaCapability) to High(TGocciaCapability) do
    begin
      if Req.Allow[Cap].Unscoped then Caps := Caps.Allow(Cap);
      for Scope in Req.Allow[Cap].Scopes do Caps := Caps.Allow(Cap, Scope);
      if Req.Deny[Cap].Unscoped then Caps := Caps.Deny(Cap);
      for Scope in Req.Deny[Cap].Scopes do Caps := Caps.Deny(Cap, Scope);
    end;
  end;
  Prof.Asi := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ASI);
  Prof.VarDecl := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_VAR);
  Prof.FuncDecl := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_FUNCTION);
  Prof.ForLoop := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_TRADITIONAL_FOR_LOOP);
  Prof.WhileLoop := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_WHILE_LOOPS);
  Prof.LooseEq := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_LOOSE_EQUALITY);
  Prof.NonStrict := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_NON_STRICT_MODE);
  Prof.ArgumentsObject := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ARGUMENTS_OBJECT);
  Prof.Labels := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_LABEL);
  Prof.ForIn := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_FOR_IN_LOOP);
  Prof.AnnexB := Flag(COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ANNEX_B);
  Prof.WarningUnsupported := Flag('warning-unsupported-features');
  Prof.FunctionCtor := Flag('unsafe-function-constructor');
  Prof.ShadowRealm := Flag('unsafe-shadowrealm');
  Prof.StrictTypes := Flag('strict-types');
  ModuleSources := Flag('experimental-js-module-source');
  if not FindConfigEntry(Entries, 'source-type', SourceType) then SourceType := '';
  { --max-memory wins over the file }
  if not MaxMemoryGiven and FindConfigEntry(Entries, 'max-memory', V) and TryParseByteSize(V, Bytes, SizeErr) and
     (Bytes > 0) then
    HeapCeiling := Bytes;
  { every key as a JSON string (an array's elements as a list), the first entry for a key winning }
  ConfigJson := '{';
  Done := TUnicodeStringList.Create;
  try
    for I := 0 to High(Entries) do
    begin
      if (Entries[I].Kind in [cvkUnsupported, cvkObject]) or Done.HasString(Entries[I].Key) then Continue;
      Done.Add(Entries[I].Key);
      if Length(ConfigJson) > 1 then ConfigJson := ConfigJson + ',';
      if Entries[I].InArray or (Entries[I].Kind = cvkEmptyArray) then
      begin
        Vals := '';
        for J := I to High(Entries) do
          if (Entries[J].Key = Entries[I].Key) and Entries[J].InArray then
          begin
            if Vals <> '' then Vals := Vals + ',';
            Vals := Vals + JsonQuote(Entries[J].Value);
          end;
        ConfigJson := ConfigJson + JsonQuote(Entries[I].Key) + ':[' + Vals + ']';
      end
      else ConfigJson := ConfigJson + JsonQuote(Entries[I].Key) + ':' + JsonQuote(Entries[I].Value);
    end;
  finally
    Done.Free;
  end;
  ConfigJson := ConfigJson + '}';
end;

{ a memory limit the engine's set-up does not fit under, as a spent limit is reported (ExitOnSpentLimit): the fatal
  line and exit 1 }
procedure ExitOnSetupMemoryLimit;
begin
  WriteLn('Fatal error: ', UTF8Encode(SetupMemoryLimitMessage));
  Halt(1);
end;

{ --test FILE: GocciaTestRunner's run of one test file. The engine with the test framework API (prelude/testing.js)
  and the host's globals, the file under its goccia.json profile as a script or a module (source-type, .mjs, or a
  top-level import or export declaration), then its suites, under the command line's limits (Limits) from the
  entry's compile to the end of the suites' report, as GocciaTestRunner runs a file. --compat-annex-b (AnnexB) adds
  HTML-like comments to the config's profile. Packages under node_modules, a config's virtual modules and globals, and
  snapshots are GocciaTestRunner's alone, so the test-file sweeps run that (ADR 0300) }
procedure RunTestFile(const FileName: string; const SrcText: UnicodeString; const Limits: TRunLimits; AnnexB: Boolean);
var Prof: TLangProfile; SourceType: string; Err, ConfigJson: UnicodeString; Engine: TGocciaEngine; R: TGocciaRunResult;
  Caps: TGocciaCapabilities; ModuleSources, Ok: Boolean; Refusals: Int64;
begin
  LoadTestConfig(FileName, Prof, SourceType, ConfigJson, Caps, ModuleSources);
  if AnnexB then Prof.AnnexB := True;
  { the engine's creation (its set-up and what follows it) and the host's set-up: a refusal met there is the set-up's }
  Refusals := MemoryRefusalCount;
  try
    Engine := TGocciaEngine.Create;   { lives until ReportTests ends the process }
  except
    on EMemoryLimitSetup do ExitOnSetupMemoryLimit;
  end;
  Engine.Capabilities := Caps;
  Engine.ProjectRoot := DiscoverProjectRoot(FileName);
  { GOCCIA_COVERAGE=1: the file runs under coverage (its results must not change) }
  if GetEnvironmentVariable('GOCCIA_COVERAGE') = '1' then
  begin
    TGocciaCoverageTracker.Initialize;
    TGocciaCoverageTracker.Instance.Enabled := True;
    Engine.Coverage := True;
  end;
  Engine.Profile := Prof;
  Engine.JSModuleSources := ModuleSources;
  Engine.ConfigJson := ConfigJson;
  Engine.TestMode := True;
  { --max-memory, else the file's config (LoadTestConfig) }
  if HeapCeiling > 0 then Engine.MaxMemory := HeapCeiling;
  { the engine arms them when the entry is handed to it, keeps them through its suites and disarms them after their
    report (TGocciaEngine.Run, RunTests) }
  Engine.TimeoutMs := Limits.TimeoutMs;
  Engine.MaxInstructions := Limits.MaxInstructions;
  Engine.MaxFrames := Limits.MaxStack;
  if SourceType = 'module' then Engine.SourceKind := gskModule
  else if SourceType = 'script' then Engine.SourceKind := gskScript;
  Err := '';
  Ok := Engine.PrepareHost(Err) and InstallTestingAPI(Err);
  { the host's set-up runs under the limit too: a refusal it met ends it, or waits for the file's first line }
  if (HeapCeiling > 0) and (MemoryRefusalCount <> Refusals) and (not Ok or MemoryRefusalOutstanding) then
    ExitOnSetupMemoryLimit;
  if not Ok then
  begin
    WriteLn('__GOCCIATEST__ setup error: ', UTF8Encode(Err));
    Halt(4);
  end;
  SetActiveProfile(Prof);
  HoistTestMocks(FileName, SrcText);
  R := Engine.Run(FileName, SrcText);
  ReportTests(Engine, R, Limits);
end;

{ ends the sampler, whose arrays it reads, and prints what it counted }
procedure ReportSamples;
var I, J, Best: Integer; T: PFuncTemplate; Nm: UnicodeString;
begin
  Sampler.Terminate;
  Sampler.WaitFor;
  FreeAndNil(Sampler);
  WriteLn(ErrOutput, 'samples ', SampleTotal, ', ', SampleHit, ' in a function');
  for J := 1 to 30 do
  begin
    Best := -1;
    for I := 0 to SampleN - 1 do
      if (SampleCount[I] > 0) and ((Best < 0) or (SampleCount[I] > SampleCount[Best])) then Best := I;
    if Best < 0 then Break;
    T := PFuncTemplate(SampleTpl[Best]);
    if T^.Name <> nil then Nm := StrToUnicode(T^.Name) else Nm := '<anon>';
    if Length(T^.Lines) > 0 then Nm := Nm + ' line ' + UnicodeString(IntToStr(T^.Lines[0]));
    WriteLn(ErrOutput, SampleCount[Best]:7, '  ', UTF8Encode(Nm));
    SampleCount[Best] := 0;
  end;
end;

const
  { the innermost frames the watchdog prints, and how many times it reads them before it settles for the ones that
    held still }
  WATCHDOG_FRAMES = 25;
  WATCHDOG_READS = 64;
  { GOCCIA_WATCHDOG's largest value: Sleep takes the milliseconds as an Integer }
  WATCHDOG_MAX_SECONDS = High(Integer) div 1000;

type
  TSeenFrame = record
    Tpl: PFuncTemplate;
    PC: Integer;
  end;
  TSeenFrames = array[0..WATCHDOG_FRAMES - 1] of TSeenFrame;

  { GOCCIA_WATCHDOG=N: N seconds after the run starts, the frames of the thread that runs the script, then exit 9.
    The frame stack and its count are thread variables, so the watchdog reads that thread's copies through the
    addresses it took on that thread (TopAt, Base): its own copies are empty (#3701). As the sampler's, they stay
    the run's one engine's (TSampler). The frames never move, and the run goes on while they are read }
  TWatchdog = class(TThread)
    Secs: Integer;
    TopAt: PInteger;
    Base: PFrame;
    procedure Execute; override;
  end;

{ the Count innermost frames below Top, innermost first }
procedure CopyFrames(Base: PFrame; Top, Count: Integer; out Into: TSeenFrames);
var I: Integer; F: PFrame;
begin
  for I := 0 to Count - 1 do
  begin
    F := PFrame(PByte(Base) + PtrInt(Top - 1 - I) * SizeOf(TFrame));
    Into[I].Tpl := F^.Tpl;
    Into[I].PC := F^.PC;
  end;
end;

{ The run's innermost frames, read from the watchdog's thread while the run goes on: each frame twice, with the count
  read before, between and after. A read settles when the count held still and both copies agree; a frame the run
  wrote in between is then read again. When no read settles (a run that calls and returns as fast as it is read),
  Seen keeps the frames of the last read that both copies agree on and no count fell below, and Result is False.
  Total is the count. }
function ReadRunFrames(TopAt: PInteger; Base: PFrame; out Seen: TSeenFrames; out Shown, Total: Integer): Boolean;
var Again: TSeenFrames; T1, T2, T3, N, I, Low, Attempt: Integer; Same: Boolean;
begin
  Result := False;
  Shown := 0;
  Total := 0;
  for Attempt := 1 to WATCHDOG_READS do
  begin
    ReadBarrier;
    T1 := TopAt^;
    if (T1 < 0) or (T1 > FRAME_CAP) then Continue;
    N := Min(T1, WATCHDOG_FRAMES);
    CopyFrames(Base, T1, N, Seen);
    ReadBarrier;
    T2 := TopAt^;
    CopyFrames(Base, T1, N, Again);
    ReadBarrier;
    T3 := TopAt^;
    Total := T3;
    { the frames that held still in this read: below every count, the same in both copies }
    Low := Min(T1, Min(T2, T3));
    Same := (T1 = T2) and (T2 = T3);
    Shown := 0;
    for I := 0 to N - 1 do
      if (T1 - 1 - I < Low) and (Seen[I].Tpl = Again[I].Tpl) and (Seen[I].PC = Again[I].PC) then
      begin
        Seen[Shown] := Seen[I];
        Inc(Shown);
      end
      else
        Same := False;
    if Same then Exit(True);
    Sleep(1);
  end;
end;

procedure TWatchdog.Execute;
var Seen: TSeenFrames; Shown, Total, I, P, L: Integer; T: PFuncTemplate; Nm, Unsteady: UnicodeString;
begin
  Sleep(Secs * 1000);
  { a run that has ended keeps the lock, and its own status; from here on the status is the watchdog's }
  EnterCriticalSection(RunReadLock);
  if ReadRunFrames(TopAt, Base, Seen, Shown, Total) then
    Unsteady := ''
  else
    Unsteady := UnicodeString(Format(', changing while they were read; the %d that held still:', [Shown]));
  { each line takes the stream's lock, as the run writes on; one that cannot be written is dropped, so that the
    watchdog ends the run even when stderr is closed }
  WriteConsoleLine(True, UnicodeString(Format('watchdog: %d frames', [Total])) + Unsteady);
  for I := 0 to Shown - 1 do
  begin
    T := Seen[I].Tpl;
    Nm := '?';
    L := -1;
    if T <> nil then
    begin
      if T^.Name <> nil then Nm := StrToUnicode(T^.Name);
      { a frame that called on records the instruction after its call; the innermost, the instruction after the last
        one it recorded (a call, a check that can throw), or its entry when it recorded none }
      P := Seen[I].PC - 1;
      if P < 0 then P := Seen[I].PC;
      if (P >= 0) and (P < Length(T^.Lines)) then L := T^.Lines[P];
    end;
    if Nm = '' then Nm := '<anonymous>';
    WriteConsoleLine(True, '  ' + Nm + ' line ' + UnicodeString(IntToStr(L)));
  end;
  { from this thread, Halt would run unit finalization under the main thread, which is still running the script }
  TerminateProcessNow(9);
end;

{ GOCCIA_WATCHDOG's value: a whole number of seconds, which other values get the message an invalid option value gets }
procedure StartWatchdog(const Value: string);
var Secs, I: Integer; W: TWatchdog; Digits: Boolean;
begin
  { decimal digits only: TryStrToInt alone takes spaces, a sign and $ or 0x hex too }
  Digits := (Value <> '') and (Length(Value) <= 7);
  for I := 1 to Length(Value) do
    if not (Value[I] in ['0'..'9']) then Digits := False;
  if not Digits or not TryStrToInt(Value, Secs) or (Secs < 1) or (Secs > WATCHDOG_MAX_SECONDS) then
  begin
    WriteLn(ErrOutput, 'Invalid value for GOCCIA_WATCHDOG: ', Value, ' (a whole number of seconds from 1 to ',
      WATCHDOG_MAX_SECONDS, ')');
    { the status of an invalid option value }
    Halt(1);
  end;
  W := TWatchdog.Create(True);
  W.Secs := Secs;
  { this thread's frame count and frames, which the watchdog's thread reads }
  W.TopAt := @FrameTop;
  W.Base := FrameAt(0);
  W.FreeOnTerminate := True;
  W.Start;
end;

{ UTF-8 to UTF-16 in one pass. Any malformed sequence (overlong, surrogate,
  above U+10FFFF, truncated) sends the whole input to UTF8Decode, so its
  replacement behaviour is unchanged. }
{ the leading ASCII bytes of Src (sixteen at a time, at most N) widened into Dst: how many (a multiple of 16) }
{$IF defined(CPUX86_64) and defined(UNIX)}
function WidenAscii(Src: PByte; Dst: PWideChar; N: PtrInt): PtrInt; assembler; nostackframe;
asm
  xorl %eax, %eax
  pxor %xmm2, %xmm2
.Lwide:
  leaq 16(%rax), %rcx
  cmpq %rdx, %rcx
  ja .Lwdone
  movdqu (%rdi,%rax), %xmm0
  pmovmskb %xmm0, %ecx
  testl %ecx, %ecx
  jnz .Lwdone
  movdqa %xmm0, %xmm1
  punpcklbw %xmm2, %xmm0
  punpckhbw %xmm2, %xmm1
  movdqu %xmm0, (%rsi,%rax,2)
  movdqu %xmm1, 16(%rsi,%rax,2)
  addq $16, %rax
  jmp .Lwide
.Lwdone:
end;
{$ELSE}
function WidenAscii(Src: PByte; Dst: PWideChar; N: PtrInt): PtrInt;
begin
  Result := 0;
end;
{$ENDIF}

{$PUSH}{$OVERFLOWCHECKS OFF}{$RANGECHECKS OFF}
function DecodeSource(const Raw: RawByteString): UnicodeString;
var I, N, J, K: Integer; P: PByte; D: PWideChar; B, C: Cardinal; Q: QWord;
begin
  N := Length(Raw);
  SetLength(Result, N);
  if N = 0 then Exit;
  P := PByte(Raw); D := PWideChar(Result);
  I := 0; J := 0;
  while I < N do
  begin
    K := WidenAscii(@P[I], @D[J], N - I);
    Inc(I, K); Inc(J, K);
    { eight ASCII bytes at a time }
    while (I + 8 <= N) and (PQWord(@P[I])^ and QWord($8080808080808080) = 0) do
    begin
      Q := PQWord(@P[I])^;
      D[J] := WideChar(Q and $FF); D[J + 1] := WideChar((Q shr 8) and $FF);
      D[J + 2] := WideChar((Q shr 16) and $FF); D[J + 3] := WideChar((Q shr 24) and $FF);
      D[J + 4] := WideChar((Q shr 32) and $FF); D[J + 5] := WideChar((Q shr 40) and $FF);
      D[J + 6] := WideChar((Q shr 48) and $FF); D[J + 7] := WideChar(Q shr 56);
      Inc(I, 8); Inc(J, 8);
    end;
    if I >= N then Break;
    B := P[I];
    if B < $80 then begin D[J] := WideChar(B); Inc(I); Inc(J); Continue; end;
    if (B >= $C2) and (B <= $DF) and (I + 1 < N) and (P[I + 1] and $C0 = $80) then
    begin
      D[J] := WideChar(((B and $1F) shl 6) or (P[I + 1] and $3F)); Inc(I, 2); Inc(J);
    end
    else if (B >= $E0) and (B <= $EF) and (I + 2 < N) and (P[I + 1] and $C0 = $80) and (P[I + 2] and $C0 = $80) then
    begin
      C := ((B and $0F) shl 12) or ((P[I + 1] and $3F) shl 6) or (P[I + 2] and $3F);
      if (C < $800) or ((C >= $D800) and (C <= $DFFF)) then Exit(UTF8Decode(Raw));
      D[J] := WideChar(C); Inc(I, 3); Inc(J);
    end
    else if (B >= $F0) and (B <= $F4) and (I + 3 < N) and (P[I + 1] and $C0 = $80) and (P[I + 2] and $C0 = $80) and
      (P[I + 3] and $C0 = $80) then
    begin
      C := ((B and $07) shl 18) or ((P[I + 1] and $3F) shl 12) or ((P[I + 2] and $3F) shl 6) or (P[I + 3] and $3F);
      if (C < $10000) or (C > $10FFFF) then Exit(UTF8Decode(Raw));
      Dec(C, $10000);
      D[J] := WideChar($D800 + (C shr 10)); D[J + 1] := WideChar($DC00 + (C and $3FF)); Inc(I, 4); Inc(J, 2);
    end
    else
      Exit(UTF8Decode(Raw));
  end;
  SetLength(Result, J);
end;
{$POP}

{ GOCCIA_BCHASH: a digest of everything the compiler emits, to compare builds.
  Constants are hashed by their upper 16 bits (number or tag), since a heap
  address differs between runs. }
{ GOCCIA_PHASES: what the compiled program holds }
var StatTpl, StatCode, StatConsts, StatLines, StatICs, StatChildren: Int64;
procedure TemplateStats(T: PFuncTemplate);
var I: Integer;
begin
  Inc(StatTpl); Inc(StatCode, Length(T^.Code)); Inc(StatConsts, Length(T^.Consts)); Inc(StatLines, Length(T^.Lines));
  Inc(StatICs, Length(T^.ICs)); Inc(StatChildren, Length(T^.Children));
  for I := 0 to High(T^.Children) do TemplateStats(T^.Children[I]);
  if Assigned(T^.FieldInit) then TemplateStats(T^.FieldInit);
end;

{$PUSH}{$OVERFLOWCHECKS OFF}{$RANGECHECKS OFF}
function HashTemplate(T: PFuncTemplate; H: QWord): QWord;
var I: Integer;
  procedure Mix(V: QWord);
  begin
    H := (H xor V) * 1099511628211;
  end;
begin
  Mix(T^.CodeLen); Mix(T^.EntryPC); Mix(T^.NumParams); Mix(T^.MaxRegs); Mix(QWord(T^.RestReg)); Mix(QWord(T^.ArgsReg));
  Mix(QWord(T^.HomeReg)); Mix(QWord(T^.NewTargetReg)); Mix(Ord(T^.IsArrow) + 2 * Ord(T^.IsClassCtor) + 4 * Ord(T^.IsDerived) +
    8 * Ord(T^.IsMethod) + 16 * Ord(T^.IsGenerator) + 32 * Ord(T^.IsAsync) + 64 * Ord(T^.IsStrict));
  Mix(T^.Length); Mix(T^.ExpectedProps); Mix(Length(T^.ICs)); Mix(Length(T^.Upvals));
  for I := 0 to T^.CodeLen - 1 do Mix(T^.Code[I]);
  for I := 0 to T^.CodeLen - 1 do if I < Length(T^.Lines) then Mix(T^.Lines[I]);   { slack after CodeLen is not part of the program }
  Mix(Length(T^.Consts));
  for I := 0 to High(T^.Consts) do Mix(QWord(T^.Consts[I]) shr 48);
  for I := 0 to High(T^.Upvals) do begin Mix(Ord(T^.Upvals[I].FromParentLocal)); Mix(T^.Upvals[I].Index); end;
  Mix(Length(T^.Children));
  for I := 0 to High(T^.Children) do H := HashTemplate(T^.Children[I], H);
  if Assigned(T^.FieldInit) then H := HashTemplate(T^.FieldInit, H);
  Result := H;
end;
{$POP}

{ ---------------- CLI options (single table per mode for parsing and --help) ---------------- }
const
  HELP_LABEL_WIDTH = 28;
  USAGE_LINE = 'Usage: goccia [options] [--] <file>';
  TEST262_USAGE_LINE = 'Usage: goccia --test262 [--strict] [--module] [--harness <file>]... [--] <file>';

type
  TOptionSpec = record
    Name: string;
    ShortName: string;
    ValueMetavar: string;
    Description: string;
  end;

  TMainOptionId = (
    optHelp,
    optTest,
    optTest262,
    optCompatAnnexB,
    optGCStress,
    optGCVerify,
    optTraceThrow,
    optMaxMemory,
    optTimeout,
    optMaxInstructions,
    optMaxStack
  );

  TTest262OptionId = (
    t262Help,
    t262Strict,
    t262Module,
    t262Harness
  );

const
  MAIN_OPTIONS: array[TMainOptionId] of TOptionSpec = (
    (Name: '--help';             ShortName: '-h'; ValueMetavar: '';           Description: 'Show this help and exit'),
    (Name: '--test';             ShortName: '';   ValueMetavar: '';           Description: 'Run a test file under its goccia.json profile and report JSON'),
    (Name: '--test262';          ShortName: '';   ValueMetavar: '';           Description: 'Run a test262 case (must be the first argument)'),
    (Name: '--compat-annex-b';   ShortName: '';   ValueMetavar: '';           Description: 'Enable Annex B HTML-like comments in script mode'),
    (Name: '--gc-stress';        ShortName: '';   ValueMetavar: '';           Description: 'Run a minor collection on every allocation (major every 8th)'),
    (Name: '--gc-verify';        ShortName: '';   ValueMetavar: '';           Description: 'Verify the GC heap before and after every collection'),
    (Name: '--trace-throw';      ShortName: '';   ValueMetavar: '';           Description: 'Trace thrown exceptions'),
    (Name: '--max-memory';       ShortName: '';   ValueMetavar: '<size>';     Description: 'Heap memory ceiling (bytes, KiB, MiB, or GiB; 0 for the default)'),
    (Name: '--timeout';          ShortName: '';   ValueMetavar: '<duration>'; Description: 'Execution time limit, its compile included (e.g. 500ms, 5s, 2m, or plain milliseconds)'),
    (Name: '--max-instructions'; ShortName: '';   ValueMetavar: '<n>';        Description: 'Maximum bytecode and native instruction units (0 disables)'),
    (Name: '--max-stack';        ShortName: '';   ValueMetavar: '<n>';        Description: 'Maximum call frame depth below entry (0 uses VM bound)')
  );

  TEST262_OPTIONS: array[TTest262OptionId] of TOptionSpec = (
    (Name: '--help';    ShortName: '-h'; ValueMetavar: '';       Description: 'Show this help and exit'),
    (Name: '--strict';  ShortName: '';   ValueMetavar: '';       Description: 'Run the test file in strict mode'),
    (Name: '--module';  ShortName: '';   ValueMetavar: '';       Description: 'Run the test file as an ES module'),
    (Name: '--harness'; ShortName: '';   ValueMetavar: '<file>'; Description: 'Evaluate a harness file before the test (repeatable)')
  );

procedure UsageError(const Msg, Usage: string);
begin
  WriteLn(ErrOutput, 'Error: ', Msg);
  WriteLn(ErrOutput, Usage);
  Halt(EXIT_CODE_USAGE);
end;

procedure WriteHelpLine(const Lbl, Desc: string);
begin
  if Length(Lbl) < HELP_LABEL_WIDTH then
    WriteLn('  ', Lbl, StringOfChar(' ', HELP_LABEL_WIDTH - Length(Lbl)), Desc)
  else
    WriteLn('  ', Lbl, '  ', Desc);
end;

procedure PrintHelp(const Usage, ValueSep: string; const Options: array of TOptionSpec);
var I: Integer; Lbl: string;
begin
  WriteLn(Usage);
  WriteLn;
  WriteLn('Options:');
  for I := 0 to High(Options) do
  begin
    if Options[I].ShortName <> '' then
      Lbl := Options[I].ShortName + ', ' + Options[I].Name
    else
      Lbl := Options[I].Name;
    if Options[I].ValueMetavar <> '' then
      Lbl := Lbl + ValueSep + Options[I].ValueMetavar;
    WriteHelpLine(Lbl, Options[I].Description);
  end;
  WriteHelpLine('--', 'End of options; treat following argument as file path');
end;

procedure SplitOptionArg(const Arg: string; out Name, Val: string; out HasEq: Boolean);
var EqPos: Integer;
begin
  EqPos := Pos('=', Arg);
  if EqPos > 0 then
  begin
    Name := Copy(Arg, 1, EqPos - 1);
    Val := Copy(Arg, EqPos + 1, MaxInt);
    HasEq := True;
  end
  else
  begin
    Name := Arg;
    Val := '';
    HasEq := False;
  end;
end;

function FindOption(const Options: array of TOptionSpec; const Name: string; out Index: Integer): Boolean;
var I: Integer;
begin
  Result := False;
  Index := 0;
  for I := 0 to High(Options) do
    if (Options[I].Name = Name) or ((Options[I].ShortName <> '') and (Options[I].ShortName = Name)) then
    begin
      Index := I;
      Result := True;
      Break;
    end;
end;

{ ---------------- test262 host (Goccia.Test262, GocciaScript grading contract 4) ----------------
  goccia --test262 [--strict] [--module] [--harness FILE]... [--] TEST
  What the run printed, then its outcome as the last line: #$1E 'GocciaT262 ' and a JSON object with kind (ok, parse,
  throw, harness, compile, crash), name, message and file (Goccia.Test262's TGocciaT262Outcome). }
procedure RunTest262Host;
var
  I, OptIdx: Integer;
  Strict, IsModule, EndOfOptions, HasFile, HasEq: Boolean;
  Harness: array of string;
  TestFile, Arg, OptName, OptVal, WorkingDirectoryRefusal, PathRefusal: string;
  OptId: TTest262OptionId;
  O: TGocciaT262Outcome;
begin
  Strict := False; IsModule := False; EndOfOptions := False; HasFile := False; TestFile := '';
  PathRefusal := '';
  I := 2;
  while I <= LocaleParamCount do
  begin
    Arg := LocaleParamStr(I);
    if (not EndOfOptions) and (Arg = '--') then
      EndOfOptions := True
    else if (not EndOfOptions) and (Length(Arg) > 0) and (Arg[1] = '-') then
    begin
      SplitOptionArg(Arg, OptName, OptVal, HasEq);
      if not FindOption(TEST262_OPTIONS, OptName, OptIdx) then
        UsageError('Unknown option: ' + Arg, TEST262_USAGE_LINE);
      OptId := TTest262OptionId(OptIdx);
      if TEST262_OPTIONS[OptId].ValueMetavar = '' then
      begin
        if HasEq then
          UsageError('Option does not take a value: ' + Arg, TEST262_USAGE_LINE);
        case OptId of
          t262Help: begin PrintHelp(TEST262_USAGE_LINE, ' ', TEST262_OPTIONS); Halt(0); end;
          t262Strict: Strict := True;
          t262Module: IsModule := True;
        else
          UsageError('internal: option ' + TEST262_OPTIONS[OptId].Name + ' is declared but not handled', TEST262_USAGE_LINE);
        end;
      end
      else
      begin
        if HasEq then
          UsageError('Option ' + TEST262_OPTIONS[OptId].Name + ' takes a separate argument: ' + Arg, TEST262_USAGE_LINE);
        if I >= LocaleParamCount then
          UsageError('Missing value for ' + TEST262_OPTIONS[OptId].Name, TEST262_USAGE_LINE);
        Inc(I);
        case OptId of
          t262Harness:
          begin
            SetLength(Harness, Length(Harness) + 1);
            if (not ParamHostPath(I, Harness[High(Harness)])) and (PathRefusal = '') then
              PathRefusal := HostPathNotUTF8Message('--harness', ParamBytes(I));
          end;
        else
          UsageError('internal: option ' + TEST262_OPTIONS[OptId].Name + ' is declared but not handled', TEST262_USAGE_LINE);
        end;
      end;
    end
    else
    begin
      if Arg = '' then
        UsageError('Empty file argument', TEST262_USAGE_LINE);
      if HasFile then
        UsageError('Unexpected file argument: ' + Arg + ' (already have ' + TestFile + ')', TEST262_USAGE_LINE);
      HasFile := True;
      { a path that is not UTF-8 is refused once the options are read, so --help after it still answers }
      if (not ParamHostPath(I, TestFile)) and (PathRefusal = '') then
        PathRefusal := HostPathNotUTF8Message('', ParamBytes(I));
    end;
    Inc(I);
  end;
  if not HasFile then
  begin
    WriteLn(ErrOutput, TEST262_USAGE_LINE);
    Halt(EXIT_CODE_USAGE);
  end;
  if PathRefusal <> '' then
    UsageError(PathRefusal, TEST262_USAGE_LINE);
  { as the main path below: a working directory whose name is not UTF-8 has no text (ADR 0340) }
  WorkingDirectoryRefusal := HostWorkingDirectoryRefusal;
  if WorkingDirectoryRefusal <> '' then
  begin
    WriteLn(ErrOutput, 'Error: ', WorkingDirectoryRefusal);
    Halt(EXIT_CODE_USAGE);
  end;
  InitTest262Engine(GetEnvironmentVariable('GOCCIA_CANNOT_BLOCK') <> '');
  O := RunTest262Case(Harness, TestFile, Strict, IsModule);
  Write(Test262PrintText);
  WriteLn(#$1E'GocciaT262 {"kind":', UTF8Encode(JsonQuote(ToWellFormedUTF16(O.Kind))), ',"name":',
    UTF8Encode(JsonQuote(ToWellFormedUTF16(O.Name))), ',"message":', UTF8Encode(JsonQuote(ToWellFormedUTF16(O.Message))),
    ',"file":', UTF8Encode(JsonQuote(O.FileName)), '}');
  Flush(Output);
end;

{ GOCCIA_AGENT: the run has the agents of the test262 host, threads that can notify a wait of the main one }
function AgentsWanted: Boolean;
begin
  Result := GetEnvironmentVariable('GOCCIA_AGENT') <> '';
end;

{ a spent limit, as GocciaRunner reports it: the fatal line and exit 1; nothing when no limit is spent }
procedure ExitOnSpentLimit(const Limits: TRunLimits);
const SPENT: array[1..3] of TGocciaAbort = (gaTimeout, gaInstructionLimit, gaMemoryLimit);
begin
  if (AbortKind >= 1) and (AbortKind <= 3) then
  begin
    WriteLn('Fatal error: ', UTF8Encode(SpentLimitText(SPENT[AbortKind], Limits, MemoryLimitMessage)));
    Halt(1);
  end;
end;

var
  RawBytes: TBytes; Raw: RawByteString; SrcText: UnicodeString; PP: TPreParser; LazySrc: TLazySource; L: TGocciaLexer; P: TGocciaParser; Prog: TGocciaProgram; T: PFuncTemplate;
  Opts: TGocciaParserOptions; Ok, TestMode, EndOfOptions, HasFile, HasEq: Boolean; EntryProfile: TLangProfile; MaxMem, MaxStack: Int64; Limits: TRunLimits; SizeErr, FileName, Arg, OptName, OptVal, WorkingDirectoryProblem, PathRefusal: string; OptId: TMainOptionId; S: TValue; I, OptIdx, NTokens: Integer; T0, T1, T2, T3, T4, H0, H1: QWord;
begin
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  if LocaleParamStr(1) = '--test262' then begin RunTest262Host; Halt(0); end;
  FileName := '';
  PathRefusal := '';
  HasFile := False;
  EndOfOptions := False;
  TestMode := False;
  Limits := Default(TRunLimits); MaxStack := 0;
  { the whole language (an unrestricted profile); --compat-annex-b adds B.1.1 HTML-like comments, which only that
    switch turns on (ADR 0222) }
  EntryProfile := Default(TLangProfile);
  for I := 1 to LocaleParamCount do
  begin
    Arg := LocaleParamStr(I);
    if (not EndOfOptions) and (Arg = '--') then
      EndOfOptions := True
    else if (not EndOfOptions) and (Length(Arg) > 0) and (Arg[1] = '-') then
    begin
      SplitOptionArg(Arg, OptName, OptVal, HasEq);
      if not FindOption(MAIN_OPTIONS, OptName, OptIdx) then
        UsageError('Unknown option: ' + Arg, USAGE_LINE);
      OptId := TMainOptionId(OptIdx);
      if MAIN_OPTIONS[OptId].ValueMetavar = '' then
      begin
        if HasEq then
          UsageError('Option does not take a value: ' + Arg, USAGE_LINE);
        case OptId of
          optHelp: begin PrintHelp(USAGE_LINE, '=', MAIN_OPTIONS); Halt(0); end;
          optTest: TestMode := True;
          optTest262: UsageError('--test262 must be the first argument', USAGE_LINE);
          optCompatAnnexB: EntryProfile.AnnexB := True;
          optGCStress: GCStress := True;
          optGCVerify: GCVerify := True;
          optTraceThrow: ThrowTrace := True;
        else
          UsageError('internal: option ' + MAIN_OPTIONS[OptId].Name + ' is declared but not handled', USAGE_LINE);
        end;
      end
      else
      begin
        if not HasEq then
          UsageError('Missing value for ' + MAIN_OPTIONS[OptId].Name + ' (use ' + MAIN_OPTIONS[OptId].Name + '=' + MAIN_OPTIONS[OptId].ValueMetavar + ')', USAGE_LINE);
        case OptId of
          optMaxMemory:
          begin
            { 0 is the engine's default ceiling, as for GocciaRunner }
            if not TryParseByteSize(OptVal, MaxMem, SizeErr) then
            begin
              WriteLn(ErrOutput, 'Invalid value for --max-memory: ', Arg, ' (', SizeErr, ')');
              Halt(1);
            end;
            HeapCeiling := MaxMem;
            MaxMemoryGiven := True;
          end;
          optTimeout:
          begin
            if not TryParseDurationMilliseconds(OptVal, Limits.TimeoutMs, SizeErr) or (Limits.TimeoutMs < 0) then
            begin
              WriteLn(ErrOutput, 'Invalid value for --timeout: ', Arg, ' (', SizeErr, ')');
              Halt(1);
            end;
          end;
          optMaxInstructions:
          begin
            if not TryStrToInt64(OptVal, Limits.MaxInstructions) or (Limits.MaxInstructions < 0) then
            begin
              WriteLn(ErrOutput, 'Invalid value for --max-instructions: ', Arg);
              Halt(1);
            end;
          end;
          optMaxStack:
          begin
            if not TryStrToInt64(OptVal, MaxStack) or (MaxStack < 0) or (MaxStack > High(Integer)) then
            begin
              WriteLn(ErrOutput, 'Invalid value for --max-stack: ', Arg);
              Halt(1);
            end;
            Limits.MaxStack := Integer(MaxStack);
          end;
        else
          UsageError('internal: option ' + MAIN_OPTIONS[OptId].Name + ' is declared but not handled', USAGE_LINE);
        end;
      end;
    end
    else
    begin
      if Arg = '' then
        UsageError('Empty file argument', USAGE_LINE);
      if HasFile then
        UsageError('Unexpected file argument: ' + Arg + ' (already have ' + FileName + ')', USAGE_LINE);
      HasFile := True;
      { a file name is UTF-8 in every locale (ADR 0340): the path is read from the argument's bytes; one that is not
        UTF-8 is refused once the options are read, so --help after it still answers }
      if not ParamHostPath(I, FileName) then
        PathRefusal := HostPathNotUTF8Message('', ParamBytes(I));
    end;
  end;
  if not HasFile then
  begin
    WriteLn(ErrOutput, USAGE_LINE);
    Halt(EXIT_CODE_USAGE);
  end;
  if PathRefusal <> '' then
    UsageError(PathRefusal, USAGE_LINE);
  { as the CLI programs (Goccia.CLI.Application), after --help: a working directory whose name is not UTF-8 has no
    text, so no path relative to it names the right file (ADR 0340) }
  WorkingDirectoryProblem := HostWorkingDirectoryRefusal;
  if WorkingDirectoryProblem <> '' then
  begin
    WriteLn(ErrOutput, 'Error: ', WorkingDirectoryProblem);
    Halt(EXIT_CODE_USAGE);
  end;
  { as GocciaRunner reports it, not as an unhandled EFOpenError }
  if not FileExists(FileName) then
  begin
    WriteLn(ErrOutput, 'Error: Path not found: ', FileName);
    Halt(1);
  end;
  SetActiveProfile(EntryProfile);
  T0 := GetTickCount64;
  { the file's bytes, decoded once (a string list would decode, split and join the lines again) }
  try
    RawBytes := ReadFileBytes(FileName);
  except
    on E: EStreamError do
    begin
      WriteLn(ErrOutput, 'Error: ', E.Message);
      Halt(1);
    end;
  end;
  SetLength(Raw, Length(RawBytes));
  if Length(RawBytes) > 0 then Move(RawBytes[0], Raw[1], Length(RawBytes));
  RawBytes := nil;
  if (Length(Raw) >= 3) and (Raw[1] = #$EF) and (Raw[2] = #$BB) and (Raw[3] = #$BF) then Delete(Raw, 1, 3);
  SrcText := DecodeSource(Raw);
  Raw := '';
  try
    CheckTextLength(Length(SrcText));
  except
    on E: ETextTooLong do
    begin
      WriteLn('parse error: ', E.Message);
      Halt(1);
    end;
  end;
  if TestMode then RunTestFile(FileName, SrcText, Limits, EntryProfile.AnnexB);
  { without --max-memory, or with 0, the default ceiling, as GocciaRunner and --test (InstallHostGlobals) have it }
  if HeapCeiling <= 0 then HeapCeiling := DefaultHeapCeiling;
  { GOCCIA_NURSERY_KB / GOCCIA_NURSERY_MB (Goccia.Engine reads them), else 8 MB (1 MiB on WebAssembly) }
  HeapInit(EngineNurseryBytes);
  VMInit;
  RootCheck := GetEnvironmentVariable('GOCCIA_ROOTCHECK') <> '';
  if (GetEnvironmentVariable('GOCCIA_SAMPLE') <> '') or (GetEnvironmentVariable('GOCCIA_WATCHDOG') <> '') then
    PrepareRunReaders;
  if GetEnvironmentVariable('GOCCIA_SAMPLE') <> '' then
  begin
    Sampler := TSampler.Create(True);
    { this thread's frame count and frames, which the sampler's thread reads }
    Sampler.TopAt := @FrameTop;
    Sampler.Base := FrameAt(0);
    Sampler.Start;
  end;
  if GetEnvironmentVariable('GOCCIA_WATCHDOG') <> '' then StartWatchdog(GetEnvironmentVariable('GOCCIA_WATCHDOG'));
  try
    InitIntrinsics;
  except
    on EMemoryLimitSetup do ExitOnSetupMemoryLimit;
  end;
  { GOCCIA_HOST: the hidden GocciaHost object (GocciaHost.gc() collects now) for scripts/engine/regress, as test262 runs have it }
  if GetEnvironmentVariable('GOCCIA_HOST') <> '' then InstallHostHooks;
  { test262 hosts: $262agent (Goccia.Agent), and a main agent that may not block (flag CanBlockIsFalse) }
  if AgentsWanted then InitAgentHost;
  AgentCannotSuspend := GetEnvironmentVariable('GOCCIA_CANNOT_BLOCK') <> '';
  { the limits count from the moment the file is handed to the pre-parse: the pre-parse, the parse and the compile
    look at the deadline as they go (Goccia.NativeLimits CheckCompileLimits), as GocciaRunner's run does. The engine
    is set up first, so its preludes run outside the limits, as before }
  LimitsArm(Limits.TimeoutMs, Limits.MaxInstructions);
  T1 := GetTickCount64;
  { the functions the pre-parse finds eligible are compiled on their first call (Goccia.Lazy); GOCCIA_LAZY=0 compiles
    everything now }
  LazySrc := nil;
  if GetEnvironmentVariable('GOCCIA_LAZY') <> '0' then
  begin
    PP := nil;
    try
      try
        { the scanner skips a hashbang as it is created, looking at the limits as it goes }
        PP := TPreParser.Create(PWideChar(SrcText), Length(SrcText), pgScript, False);
        PP.Scanner.HTMLComments := ProfileHTMLComments;
        PP.ParseProgram;
        LazySrc := BuildLazySource(SrcText, FileName, PP);
      except
        on EScanError do LazySrc := nil;
        on ECompileStopped do ExitOnSpentLimit(Limits);
      end;
    finally
      PP.Free;
    end;
    if GetEnvironmentVariable('GOCCIA_PHASES') <> '' then
      WriteLn(ErrOutput, 'pre-parse ', GetTickCount64 - T1, ' ms');
  end;
  L := TGocciaLexer.Create(SrcText, FileName);
  if LazySrc <> nil then
  begin
    LazySrc.Coords := L.SourceCoordinates;
    LazySrc.CoordsRef := LazySrc.Coords;
  end;
  L.HTMLComments := ProfileHTMLComments;   { B.1.1: a Script, under --compat-annex-b }
  L.StandardIdentifiers := True;
  L.MeasureScanTime := GetEnvironmentVariable('GOCCIA_PHASES') <> '';
  P := TGocciaParser.CreateFromLexer(L, FileName, nil);   { source lines: built only if an error needs them }
  Opts := P.Options;
  Opts.AutomaticSemicolonInsertion := True;
  Opts.VarDeclarationsEnabled := True;
  Opts.FunctionDeclarationsEnabled := True;
  Opts.TraditionalForLoopsEnabled := True;
  Opts.WhileLoopsEnabled := True;
  Opts.LooseEqualityEnabled := True;
  Opts.NonStrictModeEnabled := True;
  Opts.LabelStatementsEnabled := True;
  Opts.ForInLoopsEnabled := True;
  P.ApplyOptions(Opts);
  if LazySrc <> nil then
  begin
    P.SetFunctionBodySkipper(@LazyBodySkipper, LazySrc);
    P.SetEarlyErrorsChecked(True);
  end;
  T2 := GetTickCount64;
  try
    Prog := P.Parse;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then AbortOnEngineFault(FileName, E);
      { the run's limits stopped the parse, or its deadline passed before the parse failed on its own: the limit's
        exit, as RecordCompileFailure reports such a failure (the look reads the clock) }
      if (E is ECompileStopped) or CompileStopDue(True) then ExitOnSpentLimit(Limits);
      WriteLn('parse error: ', E.Message);
      Halt(1);
    end;
  end;
  { the AST holds no token (but spans point at the lexer's coordinates): free the tokens before compiling, whose
    allocations then reuse their memory. typescript: peak 181 -> 156 MB parse-only, 208 -> 171 MB end to end, +1.5% instructions.
    GOCCIA_KEEPTOKENS keeps them. }
  NTokens := L.Tokens.Count;
  H0 := GetFPCHeapStatus.CurrHeapUsed;
  { only the tokens: the lexer owns the source coordinates every AST span points at }
  if GetEnvironmentVariable('GOCCIA_KEEPTOKENS') = '' then L.Tokens.Clear;
  H1 := GetFPCHeapStatus.CurrHeapUsed;
  T3 := GetTickCount64;
  if GetEnvironmentVariable('GOCCIA_PHASES') <> '' then
    WriteLn(ErrOutput, 'after parse: tokens ', NTokens, ' (', SizeOf(TGocciaTokenRec), ' bytes each, ', (H0 - H1) div 1024,
      ' KB freed) heap used ', GetFPCHeapStatus.CurrHeapUsed div 1024, ' KB');
  if GetEnvironmentVariable('GOCCIA_ASTSTATS') <> '' then
    WriteLn(ErrOutput, Prog.NodeArena.ClassStats(30));
  if GetEnvironmentVariable('GOCCIA_MEMSPLIT') <> '' then
  begin
    H0 := GetFPCHeapStatus.CurrHeapUsed + (H0 - H1);
    H1 := GetFPCHeapStatus.CurrHeapUsed;
    Prog.Free;
    WriteLn(ErrOutput, 'tokens ', (H0 - H1) div 1024, ' KB; AST ', (H1 - GetFPCHeapStatus.CurrHeapUsed) div 1024, ' KB; left ',
      GetFPCHeapStatus.CurrHeapUsed div 1024, ' KB');
    Halt(0);
  end;
  try
    CurLazySource := LazySrc;
    T := CompileProgram(Prog, FileName, False, 1);
    CurLazySource := nil;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then AbortOnEngineFault(FileName, E);
      if (E is ECompileStopped) or CompileStopDue(True) then ExitOnSpentLimit(Limits);
      WriteLn('compile error: ', E.Message);
      Halt(1);
    end;
  end;
  T4 := GetTickCount64;
  { The templates hold nothing of the AST. Its nodes' chunks go back to the heap without the destructors, which
    for typescript cost 264 M instructions (+9% of parsing and compiling); what nodes own outside the chunks
    stays. The program object is never freed after this. GOCCIA_FREEAST destroys the tree properly instead,
    GOCCIA_KEEPAST keeps it. }
  if GetEnvironmentVariable('GOCCIA_FREEAST') <> '' then Prog.Free
  else if GetEnvironmentVariable('GOCCIA_KEEPAST') = '' then Prog.NodeArena.AbandonMemory;
  if GetEnvironmentVariable('GOCCIA_BCHASH') <> '' then
  begin
    WriteLn(ErrOutput, 'bytecode hash ', IntToHex(HashTemplate(T, 1469598103934665603), 16));
    Halt(0);
  end;
  if GetEnvironmentVariable('GOCCIA_PHASES') <> '' then
  begin
    WriteLn(ErrOutput, 'after compile: heap used ', GetFPCHeapStatus.CurrHeapUsed div 1024, ' KB');
    TemplateStats(T);
    WriteLn(ErrOutput, 'templates ', StatTpl, '; code ', StatCode * 8 div 1024, ' KB (capacity); consts ', StatConsts * 8 div 1024,
      ' KB; lines ', StatLines * 4 div 1024, ' KB; ICs ', StatICs, ' x ', SizeOf(TPropIC), ' B = ', StatICs * SizeOf(TPropIC) div 1024, ' KB');
  end;
  SetMaxFrames(Limits.MaxStack);
  Ok := RunScript(T);
  { Atomics.waitAsync: only with the agents does another thread notify }
  if Ok then Ok := RunMicrotasks and RunHostLoop(AgentsWanted);
  { FinalizationRegistry cleanup jobs, each followed by the microtasks it queued and the async waits it notified }
  while Ok and WeakCleanupPending do
  begin
    ClearKeptObjects;
    Ok := RunWeakCleanup and RunMicrotasks and RunHostLoop(AgentsWanted);
  end;
  if GetEnvironmentVariable('GOCCIA_OPSTATS') <> '' then
  begin
    for I := 0 to 255 do if OpCounts[I] > 0 then WriteLn(ErrOutput, 'op ', I, ' ', OpCounts[I]);
    for I := 0 to 65535 do if PairCounts[I] > 0 then WriteLn(ErrOutput, 'pair ', I shr 8, ' ', I and 255, ' ', PairCounts[I]);
  end;
  if GetEnvironmentVariable('GOCCIA_ICSTATS') <> '' then
    WriteLn(ErrOutput, 'get ICs: hit entry0 ', ICHit0, ' hit other ', ICHitOther, ' misses ', ICMissN, ' (filled ', ICMissFill,
      ') holder mismatches ', ICMissDepthFail, ' why: dict-recv ', ICWhy[0], ' index ', ICWhy[1], ' absent ', ICWhy[2],
      ' accessor ', ICWhy[3], ' virtual ', ICWhy[4], ' dict/deep-proto ', ICWhy[5], ' proxy ', ICWhy[6], ' fn-proto ', ICWhy[7]);
  if GetEnvironmentVariable('GOCCIA_PHASES') <> '' then
    WriteLn(ErrOutput, 'phases ms: load ', T1 - T0, ' lexer+parser setup ', T2 - T1, ' parse ', T3 - T2, ' compile ', T4 - T3,
      ' run ', GetTickCount64 - T4, ' (lexer scanning inside parse: ', L.ScanTimeNanoseconds div 1000000,
      '; lazily compiled: ', LazyCompileCount, ' functions in ', LazyCompileNs div 1000000, ' ms: setup ',
      LazySetupNs div 1000000, ' parse ', LazyParseNs div 1000000, ', ', LazyTokens, ' tokens, ', LazyChars,
      ' chars)');
  if GetEnvironmentVariable('GOCCIA_SAMPLE') <> '' then ReportSamples;
  ExitOnSpentLimit(Limits);
  LimitsDisarm;
  if not Ok then
  begin
    if ToStringV(Pending, S) and IsString(S) then WriteLn('Uncaught ', ToWellFormedUTF16(StrToUnicode(StrOf(S))))
    else WriteLn('Uncaught exception');
    Halt(1);
  end;
  if GetEnvironmentVariable('GOCCIA_GCSTATS') <> '' then
    WriteLn(ErrOutput, 'gc: minor ', GCMinorCount, ' major ', GCMajorCount, ' promoted ', GCPromotedBytes div 1024, ' KB old ', GCOldBytes div 1024, ' KB');
  if GetEnvironmentVariable('GOCCIA_GCSTATS') <> '' then
    with GetFPCHeapStatus do
      WriteLn(ErrOutput, 'heap: maxused ', MaxHeapUsed div 1024, ' KB maxsize ', MaxHeapSize div 1024, ' KB cur ', CurrHeapUsed div 1024, ' KB');
end.
