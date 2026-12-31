program JitLimitsTest;

{ Compiled code keeps the limits the interpreter keeps (ADR 0276).

  jit-limits-test counts DIR [clone]: runs every .js file in DIR measured, then capped at many instruction counts (a
  private cap and a shared budget), then measured under a frame limit, each on a new engine, and prints one line per
  run: how it ended, its instruction count, and its console output's line count and hash. The interpreter's lines
  (GOCCIA_JIT=0) and the JIT's (GOCCIA_JIT_HOT=1) must be equal: jit-limits-test.py compares them. With clone, every
  engine is a clone of one engine template's image (ADR 0274) and the last line says how many were.

  jit-limits-test stops: on a thread of its own, stops compiled loops that allocate nothing by their deadline, by an
  abort handle requested from another thread and by an instruction cap, each in time.

  jit-limits-test threshold N: sets the compile threshold to N (JitSetCompileThreshold) and runs a counted program
  whose function and loop are entered 60 times.

  jit-limits-test reuse: one engine runs a generator function uncounted, then counts a second run that starts it
  past the optimizing tier's threshold, and prints that run's line, which must be the interpreter's.

  jit-limits-test uncounted: the other way round, one engine counts a run that compiles its functions and then calls
  them in a run that counts nothing. It prints the lines of both runs.

  jit-limits-test between: an engine on the main thread compiles code with define and private-member caches, another
  thread compiles, runs and frees an engine of its own, the freed memory is reused, and the first engine's compiled
  code then runs again with its own caches intact. }

{$mode delphiunicode}{$H+}
{ the builds with the JIT (Goccia.Checks.inc) }
{$IF defined(CPUX86_64) and defined(LINUX)}{$DEFINE GOCCIA_JIT}{$IFEND}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Core,
  Goccia.Clone,
  Goccia.Embed,
  Goccia.InstructionBudget,
  Goccia.VM;

type
  TSink = class
    Lines: TStringList;
    ReadyGate: PRTLEvent;
    procedure Line(const AKind, AText: UnicodeString);
  end;

  TAbortRequester = class(TThread)
  private
    FGate: PRTLEvent;
    FHandle: IGocciaAbortHandle;
    FRequestedAt: QWord;
  protected
    procedure Execute; override;
  public
    constructor Create(const AHandle: IGocciaAbortHandle; AGate: PRTLEvent);
    property RequestedAt: QWord read FRequestedAt;
  end;

  TStopsThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Failure: string;
  end;

procedure TSink.Line(const AKind, AText: UnicodeString);
begin
  if (AText = 'ready') and (ReadyGate <> nil) then RTLEventSetEvent(ReadyGate)
  else Lines.Add(UTF8Encode(AText));
end;

constructor TAbortRequester.Create(const AHandle: IGocciaAbortHandle; AGate: PRTLEvent);
begin
  inherited Create(True);
  FHandle := AHandle;
  FGate := AGate;
  Start;
end;

procedure TAbortRequester.Execute;
begin
  RTLEventWaitFor(FGate, 10000);
  { long enough for the loop to be compiled and running in its code }
  Sleep(150);
  FRequestedAt := GetTickCount64;
  FHandle.Request;
end;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

var
  { counts ... clone: the template every engine comes from, and how many of them were clones }
  Template: TGocciaEngineTemplate = nil;
  ClonedEngines: Integer = 0;

function TestProfile: TLangProfile;
begin
  Result := RecommendedProfile;
  Result.Asi := True; Result.VarDecl := True; Result.FuncDecl := True; Result.ForLoop := True;
  Result.WhileLoop := True; Result.Labels := True; Result.ForIn := True; Result.LooseEq := True;
  Result.NonStrict := True; Result.ArgumentsObject := True;
end;

function NewEngine(ASink: TSink): TGocciaEngine;
var ErrorText: UnicodeString;
begin
  if Template <> nil then Result := Template.NewEngine
  else
  begin
    Result := TGocciaEngine.Create;
    Result.Profile := TestProfile;
  end;
  Check(Result.PrepareHost(ErrorText), 'host: ' + UTF8Encode(ErrorText));
  if Result.Cloned then Inc(ClonedEngines);
  Result.OnConsole := ASink.Line;
  Result.ResultForm := grfString;
end;

function OutputHash(ALines: TStringList): QWord;
var I, J: Integer; S: string;
begin
  Result := 1469598103934665603;
  for I := 0 to ALines.Count - 1 do
  begin
    S := ALines[I] + #10;
    for J := 1 to Length(S) do Result := (Result xor Ord(S[J])) * 1099511628211;
  end;
end;

{ one run of Source on a new engine: Cap > 0 a private cap, Cap < 0 a shared budget of -Cap, 0 measured; Frames > 0
  the frame limit }
function RunOnce(const AName, ASource: UnicodeString; ACap: Int64; AFrames: Integer): string;
var Engine: TGocciaEngine; Sink: TSink; R: TGocciaRunResult; Budget: IGocciaInstructionBudget;
begin
  Budget := nil;
  Sink := TSink.Create;
  Sink.Lines := TStringList.Create;
  try
    Engine := NewEngine(Sink);
    try
      if ACap > 0 then Engine.MaxInstructions := ACap
      else if ACap < 0 then
      begin
        Budget := NewInstructionBudget(-ACap);
        Engine.InstructionBudget := Budget;
      end
      else Engine.MeasureInstructions := True;
      if AFrames > 0 then Engine.MaxFrames := AFrames;
      R := Engine.Run(AName, ASource);
      Result := Format('ok=%s aborted=%d count=%d lines=%d out=%s',
        [BoolToStr(R.Ok, True), Ord(R.Aborted), R.InstructionCount, Sink.Lines.Count,
         IntToHex(OutputHash(Sink.Lines), 16)]);
    finally
      Engine.Free;
    end;
    { a shared budget once its engine ended: what it counted, and whether it refuses more (a refusal is for good) }
    if Budget <> nil then
      Result := Result + Format(' budget=%d spent=%s', [Budget.Count, BoolToStr(not Budget.TryCharge(0), True)]);
  finally
    Sink.Lines.Free;
    Sink.Free;
  end;
end;

procedure RunCounts(const ADir: string);
var
  Files: TStringList; Info: TSearchRec; Src: TStringList; I, K: Integer; Name, Source: UnicodeString;
  Total, Cap, Seed: Int64; Caps: TList; Line: string;

  procedure AddCap(AValue: Int64);
  begin
    if (AValue > 0) and (Caps.IndexOf(Pointer(PtrInt(AValue))) < 0) then Caps.Add(Pointer(PtrInt(AValue)));
  end;

begin
  Files := TStringList.Create;
  Files.Sorted := True;
  if FindFirst(IncludeTrailingPathDelimiter(ADir) + '*.js', faAnyFile, Info) = 0 then
  begin
    repeat
      Files.Add(Info.Name);
    until FindNext(Info) <> 0;
    FindClose(Info);
  end;
  Check(Files.Count > 0, 'no programs in ' + ADir);
  Src := TStringList.Create;
  Caps := TList.Create;
  try
    for I := 0 to Files.Count - 1 do
    begin
      Src.LoadFromFile(IncludeTrailingPathDelimiter(ADir) + Files[I]);
      Name := UnicodeString(Files[I]);
      Source := UnicodeString(Src.Text);
      Line := RunOnce(Name, Source, 0, 0);
      WriteLn(Files[I], ' measured ', Line);
      Total := StrToInt64(Copy(Line, Pos('count=', Line) + 6, Pos(' lines=', Line) - Pos('count=', Line) - 6));
      Caps.Clear;
      for K := 1 to 24 do AddCap(K);
      for K := 1 to 64 do AddCap(Total * K div 64);
      for K := -2 to 1 do AddCap(Total + K);
      Seed := Total;
      for K := 1 to 24 do
      begin
        Seed := (Seed * 6364136223846793005 + 1442695040888963407) and High(Int64);
        AddCap(1 + (Seed shr 16) mod Total);
      end;
      for K := 0 to Caps.Count - 1 do
      begin
        Cap := PtrInt(Caps[K]);
        WriteLn(Files[I], ' cap ', Cap, ' ', RunOnce(Name, Source, Cap, 0));
        WriteLn(Files[I], ' shared ', Cap, ' ', RunOnce(Name, Source, -Cap, 0));
      end;
      WriteLn(Files[I], ' frames 300 ', RunOnce(Name, Source, 0, 300));
      WriteLn(Files[I], ' frames 40 ', RunOnce(Name, Source, 0, 40));
    end;
  finally
    Caps.Free;
    Src.Free;
    Files.Free;
  end;
end;

const
  TIGHT_LOOP = 'console.log("ready"); let i = 0; for (;;) { i = (i + 1) | 0; }';

{ a compiled loop that allocates nothing, stopped by its deadline, by the abort handle and by its cap, each with and
  without a shared budget (a counted run) }
procedure RunStops;
var
  Engine: TGocciaEngine; Sink: TSink; R: TGocciaRunResult; T0, Took: QWord; Requester: TAbortRequester;
  Shared: Boolean;
begin
  Sink := TSink.Create;
  Sink.Lines := TStringList.Create;
  Sink.ReadyGate := RTLEventCreate;
  try
    for Shared := False to True do
    begin
      { the deadline }
      Engine := NewEngine(Sink);
      try
        Engine.TimeoutMs := 300;
        if Shared then Engine.InstructionBudget := NewInstructionBudget(High(Int64) div 4);
        T0 := GetTickCount64;
        R := Engine.Run('deadline.js', TIGHT_LOOP);
        Took := GetTickCount64 - T0;
        Check(R.Aborted = gaTimeout, Format('deadline (shared %s): not a timeout: %d %s',
          [BoolToStr(Shared, True), Ord(R.Aborted), UTF8Encode(R.ErrorMessage)]));
        Check((Took >= 290) and (Took < 800), Format('deadline (shared %s): ended after %d ms, not about 300',
          [BoolToStr(Shared, True), Took]));
        WriteLn('deadline shared=', Shared, ' ended after ', Took, ' ms');
      finally
        Engine.Free;
      end;
      { the abort handle, from another thread }
      Engine := NewEngine(Sink);
      try
        if Shared then Engine.InstructionBudget := NewInstructionBudget(High(Int64) div 4);
        RTLEventResetEvent(Sink.ReadyGate);
        Requester := TAbortRequester.Create(Engine.CaptureAbortHandle, Sink.ReadyGate);
        try
          R := Engine.Run('abort.js', TIGHT_LOOP);
          Took := GetTickCount64;
          Requester.WaitFor;
          Check(R.Aborted = gaHostAbort, Format('abort (shared %s): not a host abort: %d %s',
            [BoolToStr(Shared, True), Ord(R.Aborted), UTF8Encode(R.ErrorMessage)]));
          Took := Took - Requester.RequestedAt;
          Check(Took < 250, Format('abort (shared %s): ended %d ms after the request', [BoolToStr(Shared, True), Took]));
          WriteLn('abort shared=', Shared, ' ended ', Took, ' ms after the request');
        finally
          Requester.Free;
        end;
      finally
        Engine.Free;
      end;
      { the cap }
      Engine := NewEngine(Sink);
      try
        if Shared then Engine.InstructionBudget := NewInstructionBudget(30000000)
        else Engine.MaxInstructions := 30000000;
        T0 := GetTickCount64;
        R := Engine.Run('cap.js', TIGHT_LOOP);
        Took := GetTickCount64 - T0;
        Check(R.Aborted = gaInstructionLimit, Format('cap (shared %s): not the instruction limit: %d %s',
          [BoolToStr(Shared, True), Ord(R.Aborted), UTF8Encode(R.ErrorMessage)]));
        WriteLn('cap shared=', Shared, ' ended after ', Took, ' ms, count ', R.InstructionCount);
      finally
        Engine.Free;
      end;
    end;
  finally
    RTLEventDestroy(Sink.ReadyGate);
    Sink.Lines.Free;
    Sink.Free;
  end;
end;

const
  { object literals (opDefProp) and private members (opGetPriv, opSetPriv) in a function compiled on its first calls }
  BETWEEN_SETUP = 'class P { #x; constructor(v) { this.#x = v; } get x() { return this.#x; } }' + LineEnding +
    'function mk(i) { const o = { a: i, b: i + 1, c: new P(i) }; return o.a + o.b + o.c.x; }' + LineEnding +
    'globalThis.again = () => { let t = 0; for (let i = 0; i < 200; i++) t += mk(i); return t; };' + LineEnding +
    'console.log(String(again()));';
  BETWEEN_AGAIN = 'console.log(String(again()));';
  { 60 calls of hot and 60 back edges of the loop: compiled under a threshold of 50, not under one of 100 }
  THRESHOLD_SOURCE = 'function hot(i) { return (i * 3 + 1) | 0; }' + LineEnding +
    'let s = 0; for (let i = 0; i < 60; i++) s = (s + hot(i)) | 0; console.log(String(s));';
  BETWEEN_SUM = '59900';
  { a generator function compiled in an uncounted run, then started 3000 times in a counted one: its entry count
    runs out at a generator start (XJitGenStart), which must not build a region under the count }
  REUSE_SETUP = 'globalThis.g = function* (n = 3) { for (let i = 0; i < n; i++) { const v = i * i; yield v + 1; } };' +
    LineEnding +
    'let s = 0; for (let i = 0; i < 10; i++) for (const v of g()) s += v; console.log(String(s));';
  REUSE_COUNTED = 'let t = 0; for (let i = 0; i < 3000; i++) for (const v of g()) t = (t + v) | 0;' + LineEnding +
    'console.log(String(t));';

type
  TBetweenThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Failure: string;
  end;

procedure TBetweenThread.Execute;
var Engine: TGocciaEngine; Sink: TSink;
begin
  try
    Sink := TSink.Create;
    Sink.Lines := TStringList.Create;
    try
      Engine := NewEngine(Sink);
      try
        Engine.Run('second.js', BETWEEN_SETUP);
      finally
        Engine.Free;
      end;
      Check((Sink.Lines.Count = 1) and (Sink.Lines[0] = BETWEEN_SUM), 'the second engine printed ' + Sink.Lines.Text);
    finally
      Sink.Lines.Free;
      Sink.Free;
    end;
  except
    on E: Exception do Failure := E.Message;
  end;
end;

{ the first engine's compiled caches outlive another thread's engine that compiled meanwhile }
procedure RunBetween;
var
  Engine: TGocciaEngine; Sink: TSink; Second: TBetweenThread; Blocks: array of Pointer; I, J, Size, Changed: Integer;
begin
  Sink := TSink.Create;
  Sink.Lines := TStringList.Create;
  try
    Engine := NewEngine(Sink);
    try
      Engine.Run('first.js', BETWEEN_SETUP);
      Second := TBetweenThread.Create(True, 64 * 1024 * 1024);
      try
        Second.Start;
        Second.WaitFor;
        Check(Second.Failure = '', Second.Failure);
      finally
        Second.Free;
      end;
      { what the second engine freed is taken again and written over, as a freed cache's memory would be }
      SetLength(Blocks, 30000);
      for I := 0 to High(Blocks) do
      begin
        Size := 16 + (I mod 6) * 8;
        Blocks[I] := GetMem(Size);
        FillChar(Blocks[I]^, Size, $A5);
      end;
      Engine.Run('again.js', BETWEEN_AGAIN);
      { a cache freed under the first engine's code would be filled again by that code, into these blocks }
      Changed := 0;
      for I := 0 to High(Blocks) do
      begin
        Size := 16 + (I mod 6) * 8;
        for J := 0 to Size - 1 do
          if PByte(Blocks[I])[J] <> $A5 then
          begin
            Inc(Changed);
            Break;
          end;
        FreeMem(Blocks[I]);
      end;
      Check(Changed = 0, Format('the first engine''s code wrote into %d blocks it no longer owns', [Changed]));
    finally
      Engine.Free;
    end;
    Check((Sink.Lines.Count = 2) and (Sink.Lines[0] = BETWEEN_SUM) and (Sink.Lines[1] = BETWEEN_SUM),
      'the first engine printed ' + Sink.Lines.Text);
  finally
    Sink.Lines.Free;
    Sink.Free;
  end;
end;

{ an uncounted run, then a counted one on the same engine: the counted run's line }
function RunReuse: string;
var Engine: TGocciaEngine; Sink: TSink; R: TGocciaRunResult;
begin
  Sink := TSink.Create;
  Sink.Lines := TStringList.Create;
  try
    Engine := NewEngine(Sink);
    try
      R := Engine.Run('setup.js', REUSE_SETUP);
      Check(R.Ok, 'the uncounted run failed');
      Engine.MeasureInstructions := True;
      R := Engine.Run('counted.js', REUSE_COUNTED);
      Result := Format('ok=%s aborted=%d count=%d lines=%d out=%s',
        [BoolToStr(R.Ok, True), Ord(R.Aborted), R.InstructionCount, Sink.Lines.Count,
         IntToHex(OutputHash(Sink.Lines), 16)]);
    finally
      Engine.Free;
    end;
  finally
    Sink.Lines.Free;
    Sink.Free;
  end;
end;

{ a counted run, then an uncounted one that calls the functions it compiled, whose code has its charges inline and
  has to skip them: both runs' lines }
function RunUncounted: string;
const
  SETUP: UnicodeString = 'const add = (a, b) => a + b; globalThis.Point = class { constructor(x) { this.x = x; } get far() { return this.x + 1; } }; ' +
    'globalThis.steps = { *count(n) { for (let i = 0; i < n; i++) yield i; } }; ' +
    'const work = (n) => { let s = 0; for (let i = 0; i < n; i++) { s = add(s, i % 7); if (i % 3 === 0) s += new Point(i).far; } ' +
    'for (const v of steps.count(20)) s += v; try { null.missing; } catch { s++; } return s; }; ' +
    'globalThis.work = work; for (let k = 0; k < 60; k++) work(30); console.log(work(50));';
  AGAIN: UnicodeString = 'for (let k = 0; k < 60; k++) work(30); console.log(work(50), work(500));';
var Engine: TGocciaEngine; Sink: TSink; Counted, Plain: TGocciaRunResult;
begin
  Sink := TSink.Create;
  Sink.Lines := TStringList.Create;
  try
    Engine := NewEngine(Sink);
    try
      Engine.MeasureInstructions := True;
      Counted := Engine.Run('counted.js', SETUP);
      Check(Counted.Ok, 'the counted run failed');
      Engine.MeasureInstructions := False;
      Plain := Engine.Run('uncounted.js', AGAIN);
      Check(Plain.Ok, 'the uncounted run failed');
      Check(not Plain.HasInstructionCount, 'the uncounted run was counted');
      Result := Format('count=%d lines=%d out=%s', [Counted.InstructionCount, Sink.Lines.Count,
        IntToHex(OutputHash(Sink.Lines), 16)]);
    finally
      Engine.Free;
    end;
  finally
    Sink.Lines.Free;
    Sink.Free;
  end;
end;

procedure TStopsThread.Execute;
begin
  try
    RunStops;
  except
    on E: Exception do Failure := E.Message;
  end;
end;

var
  Stops: TStopsThread;
  Settings: TGocciaHostSettings;
begin
  try
    if ParamStr(1) = 'counts' then
    begin
      if ParamStr(3) = 'clone' then
      begin
        Settings := DefaultHostSettings;
        Settings.Profile := TestProfile;
        Template := TGocciaEngineTemplate.Create(Settings);
        Check(Template.Available or not EngineCloningSupported, 'template refused: ' + UTF8Encode(Template.Reason));
      end;
      try
        RunCounts(ParamStr(2));
      finally
        FreeAndNil(Template);
      end;
      if ParamStr(3) = 'clone' then WriteLn(ErrOutput, 'cloned ', ClonedEngines);
    end
    else if ParamStr(1) = 'stops' then
    begin
      Stops := TStopsThread.Create(True, 64 * 1024 * 1024);
      try
        Stops.Start;
        Stops.WaitFor;
        Check(Stops.Failure = '', Stops.Failure);
      finally
        Stops.Free;
      end;
      WriteLn('stops ok');
    end
    else if ParamStr(1) = 'between' then
    begin
      RunBetween;
      WriteLn('between ok');
    end
    else if ParamStr(1) = 'reuse' then WriteLn('reuse ', RunReuse)
    else if ParamStr(1) = 'uncounted' then WriteLn('uncounted ', RunUncounted)
    else if ParamStr(1) = 'threshold' then
    begin
      { a host's compile threshold (JitSetCompileThreshold): with GOCCIA_JITMAP, jit-limits-test.py sees what it
        compiled; a counted run's count is the interpreter's either way }
      JitSetCompileThreshold(StrToInt(ParamStr(2)));
      WriteLn('threshold ', ParamStr(2), ' ', RunOnce('threshold.js', THRESHOLD_SOURCE, 1000000, 0));
    end
    else
    begin
      WriteLn('usage: jit-limits-test counts DIR [clone] | stops | between | reuse | uncounted | threshold N');
      Halt(2);
    end;
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.Message);
      Halt(1);
    end;
  end;
end.
