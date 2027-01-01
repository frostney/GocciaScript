program EngineImageTest;

{ Engine images (Goccia.Clone, ADR 0274): an image of a bare engine (EngineInit) is captured, then clones run scripts
  on fresh threads and on threads that already had an engine, and must print what built engines print. Every clone's
  arena must be given back once its engine and thread end. The threadvars together stay small: every thread the process
  starts gets a zeroed copy of them. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  StrUtils,
  SysUtils,
  Goccia.Clone,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Engine,
  Goccia.Eval,
  Goccia.Instructions,
  Goccia.LazySetup,
  Goccia.Modules,
  Goccia.Sandbox.Context,
  Goccia.Sandbox.Modules,
  Goccia.VM,
  Goccia.ThreadCleanupRegistry,
  Goccia.ThreadState,
  Goccia.TimingUtils;

const
  SCRIPTS: array[0..3] of UnicodeString = (
    'String(1 + 1)',
    '[1, 2, 3].map(x => x * 2).join(",") + typeof Symbol.iterator + JSON.stringify({ a: [1, "b"] })',
    'class A { #x = 1; get x() { return this.#x; } } const o = new A(); o.y = 2; String(o.x + o.y) + Object.keys(o)',
    'let s = 0; for (let i = 0; i < 2000; i++) { const o = { i }; o["k" + (i % 7)] = i; s += o.i; } String(s) + ' +
      'new Map([[1, 2]]).get(1) + [..."héllo"].length + (123.456).toFixed(1) + Math.max(...[3, 9, 4])'
  );

function BuildBare(Data: Pointer; var Err: UnicodeString): Boolean;
begin
  EngineInit;
  Result := True;
end;

procedure TeardownBare(Data: Pointer);
begin
  EngineDone;
end;

var
  { a build that leaves a global pointing at its memory: the capture must refuse it where it scans globals }
  Leaked: Pointer;

function BuildLeaky(Data: Pointer; var Err: UnicodeString): Boolean;
begin
  EngineInit;
  Leaked := GetMem(64);
  Result := True;
end;

procedure TeardownLeaky(Data: Pointer);
begin
  FreeMem(Leaked);
  EngineDone;
end;

var
  { a number that reads as an address in the first arena by chance: no build's memory hangs on it }
  Chance: PtrUInt;

function BuildChance(Data: Pointer; var Err: UnicodeString): Boolean;
var P: Pointer;
begin
  EngineInit;
  P := GetMem(64);
  { the warm-up is call 1, outside every arena }
  if InterLockedIncrement(PLongInt(Data)^) = 2 then Chance := PtrUInt(P);
  FreeMem(P);
  Result := True;
end;

{ a build whose first capture alone leaves a global pointing at its memory }
function BuildLeakyOnce(Data: Pointer; var Err: UnicodeString): Boolean;
begin
  EngineInit;
  if InterLockedIncrement(PLongInt(Data)^) = 2 then Leaked := GetMem(64);
  Result := True;
end;

{ a build that fails after the warm-up (the first build of a capture), with a reason made as it fails }
function BuildFailing(Data: Pointer; var Err: UnicodeString): Boolean;
var N: LongInt;
begin
  EngineInit;
  N := InterLockedIncrement(PLongInt(Data)^);
  Result := N = 1;
  if not Result then Err := UnicodeString(Format('a build that fails, call %d', [N]));
end;

{ runs the script on the thread's engine: its completion value, or the error }
function RunOne(const Source: UnicodeString): UnicodeString;
var T: PFuncTemplate; Err: UnicodeString; V, S: TValue;
begin
  if not ParseAndCompile(Source, 'test.js', True, T, Err, 1) then Exit('compile: ' + Err);
  if not RunScriptRes(T, V) then
  begin
    if ToStringV(Pending, S) and IsString(S) then Exit('throw: ' + StrToUnicode(StrOf(S)));
    Exit('throw');
  end;
  if ToStringV(V, S) and IsString(S) then Result := StrToUnicode(StrOf(S)) else Result := '?';
end;

type
  TEngineThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Image: TEngineImage;
    Rounds: Integer;
    { odd rounds build their engine, so each clone follows a built engine's teardown }
    Alternate: Boolean;
    Results: array of UnicodeString;
    Err: UnicodeString;
    Cloned: Integer;
    Nanos: Int64;
  end;

procedure TEngineThread.Execute;
var R, I: Integer; E: UnicodeString; T0: Int64;
begin
  try
    for R := 1 to Rounds do
    begin
      T0 := GetNanoseconds;
      if (Image <> nil) and not (Alternate and Odd(R)) and Image.Clone(E) then Inc(Cloned)
      else
      begin
        if Image <> nil then Err := E;
        EngineInit;
      end;
      Inc(Nanos, GetNanoseconds - T0);
      for I := 0 to High(SCRIPTS) do
      begin
        SetLength(Results, Length(Results) + 1);
        Results[High(Results)] := RunOne(SCRIPTS[I]);
      end;
      EngineDone;
    end;
  except
    on X: Exception do Err := 'raised: ' + UnicodeString(X.Message);
  end;
  RunThreadvarCleanups;
end;

function RunThread(Image: TEngineImage; Rounds: Integer; out Nanos: Int64; out Cloned: Integer;
  out Err: UnicodeString; Alternate: Boolean = False): TArray<UnicodeString>;
var T: TEngineThread;
begin
  T := TEngineThread.Create(True, 64 * 1024 * 1024);
  try
    T.Image := Image;
    T.Rounds := Rounds;
    T.Alternate := Alternate;
    T.Start;
    T.WaitFor;
    Result := Copy(T.Results);
    Nanos := T.Nanos;
    Cloned := T.Cloned;
    Err := T.Err;
  finally
    T.Free;
  end;
end;

type
  { a clone, on a fresh thread or after a built engine on its thread: the registered threadvars right after it }
  TStateThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Image: TEngineImage;
    AfterBuilt: Boolean;
    { per registered threadvar: whether it holds anything (a nonzero byte); False for those a clone sets as it
      attaches, which differ from engine to engine by design }
    Holds: array of Boolean;
    Err: UnicodeString;
  end;

procedure TStateThread.Execute;
var I, J: Integer; V: TThreadStateVar; Tb: PByte; Attached: TArray<Pointer>; P: PByte;
begin
  try
    if AfterBuilt then
    begin
      EngineInit;
      for I := 0 to High(SCRIPTS) do RunOne(SCRIPTS[I]);
      EngineDone;
    end;
    if not Image.Clone(Err) then Exit;
    Tb := ThreadStateBase;
    SetLength(Holds, ThreadStateCount);
    for I := 0 to ThreadStateCount - 1 do
    begin
      V := ThreadStateAt(I);
      P := Tb + V.Offset;
      for J := 0 to V.Size - 1 do
        if P[J] <> 0 then
        begin
          Holds[I] := True;
          Break;
        end;
    end;
    Attached := EngineAttachedVars;
    for I := 0 to High(Attached) do
    begin
      J := ThreadStateFind(Attached[I]);
      if J >= 0 then Holds[J] := False;
    end;
    EngineDone;
  except
    on X: Exception do Err := 'raised: ' + UnicodeString(X.Message);
  end;
  RunThreadvarCleanups;
end;

{ the threadvars that hold something in a clone after a built engine and are all zeroes in a clone on a fresh
  thread: what the built engine left. Whole threadvars are compared, not bytes (a pointer into each clone's own arena,
  or a count, can have a zero byte in one and not the other), and those a clone sets as it attaches are left out }
function StaleAfterBuilt(Image: TEngineImage; out Err: UnicodeString): UnicodeString;
var T: array[Boolean] of TStateThread; B: Boolean; I: Integer;
begin
  Result := '';
  for B := False to True do
  begin
    T[B] := TStateThread.Create(True, 64 * 1024 * 1024);
    T[B].Image := Image;
    T[B].AfterBuilt := B;
    T[B].Start;
    T[B].WaitFor;
  end;
  try
    Err := T[False].Err + T[True].Err;
    if (Err <> '') or (Length(T[False].Holds) <> Length(T[True].Holds)) then Exit;
    for I := 0 to High(T[True].Holds) do
      if T[True].Holds[I] and not T[False].Holds[I] then
      begin
        if Result <> '' then Result := Result + ', ';
        Result := Result + UnicodeString(ThreadStateAt(I).Name);
      end;
  finally
    T[False].Free;
    T[True].Free;
  end;
end;

type
  { clones one after another on one thread, each running every script: the first in a fresh arena, the others in the
    arena it left; then one whose image is freed while it runs }
  TKeptThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Image: TEngineImage;
    Err: UnicodeString;
  end;

procedure TKeptThread.Execute;
const
  ROUNDS = 4;
  { cells for several times what a kept arena holds on to of the nursery }
  FILL = 'let n = 0; for (let i = 0; i < 40000; i++) { const o = { i, s: i }; n += o.i; } String(n)';
var R, I: Integer; Hash, First: QWord; Arena: Pointer; Want: array of UnicodeString; Got: UnicodeString;
begin
  First := 0;
  Arena := nil;
  try
    for R := 1 to ROUNDS do
    begin
      if not Image.Clone(Err) then Exit;
      Hash := EngineCloneArenaHash;
      if R = 1 then
      begin
        First := Hash;
        Arena := NurseryStart;
        if Hash = 0 then Err := 'a clone''s arena has no hash';
      end
      else if NurseryStart <> Arena then Err := UnicodeString(Format('clone %d took another arena than the kept one', [R]))
      else if Hash <> First then
        Err := UnicodeString(Format('clone %d started from other bytes in the kept arena than the first did in a fresh '
          + 'one', [R]));
      if Err <> '' then Exit;
      if R = ROUNDS then FreeAndNil(Image);
      for I := 0 to High(SCRIPTS) do
      begin
        Got := RunOne(SCRIPTS[I]);
        if R = 1 then
        begin
          SetLength(Want, Length(Want) + 1);
          Want[I] := Got;
        end
        else if Got <> Want[I] then
          Err := UnicodeString(Format('clone %d in the kept arena, script %d: %s, the first clone: %s', [R, I, Got,
            Want[I]]));
      end;
      if RunOne(FILL) <> '799980000' then Err := 'a clone''s script gives another result';
      EngineDone;
      RunThreadvarCleanups;
      if EngineCloneArenasHeld <> 0 then Err := UnicodeString(Format('clone %d ended and holds an arena', [R]));
      if EngineCloneArenasKept <> Ord(R < ROUNDS) then
        Err := UnicodeString(Format('%d arena(s) kept after clone %d', [EngineCloneArenasKept, R]));
      if Err <> '' then Exit;
    end;
  except
    on X: Exception do Err := 'raised: ' + UnicodeString(X.Message);
  end;
end;

type
  { a clone that ends its engine once it is let go }
  THeldThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Image: TEngineImage;
    Ready, LetGo: PRTLEvent;
    Err: UnicodeString;
  end;

procedure THeldThread.Execute;
begin
  try
    if Image.Clone(Err) then
    begin
      RTLEventSetEvent(Ready);
      RTLEventWaitFor(LetGo);
      if RunOne('String(1 + 1)') <> '2' then Err := 'a held clone does not run';
      EngineDone;
      RunThreadvarCleanups;
    end;
  except
    on X: Exception do Err := 'raised: ' + UnicodeString(X.Message);
  end;
  RTLEventSetEvent(Ready);
end;

{ Count clones of Image alive at once, then ended one after another: '' or what went wrong }
function HoldAtOnce(Image: TEngineImage; Count: Integer): UnicodeString;
var Threads: array of THeldThread; I: Integer;
begin
  Result := '';
  Threads := nil;
  SetLength(Threads, Count);
  for I := 0 to High(Threads) do
  begin
    Threads[I] := THeldThread.Create(True, 64 * 1024 * 1024);
    Threads[I].Image := Image;
    Threads[I].Ready := RTLEventCreate;
    Threads[I].LetGo := RTLEventCreate;
    Threads[I].Start;
    RTLEventWaitFor(Threads[I].Ready);
  end;
  if EngineCloneArenasHeld <> Count then
    Result := UnicodeString(Format('%d clones at once hold %d arenas', [Count, EngineCloneArenasHeld]));
  for I := 0 to High(Threads) do
  begin
    RTLEventSetEvent(Threads[I].LetGo);
    Threads[I].WaitFor;
    if Threads[I].Err <> '' then Result := Threads[I].Err;
    RTLEventDestroy(Threads[I].Ready);
    RTLEventDestroy(Threads[I].LetGo);
    Threads[I].Free;
  end;
end;

{ An arena given back is kept on Linux for the next clone of its image, which must start from the bytes a clone in a
  fresh arena starts from (ADR 0328). At most eight are kept, and a freed image keeps none. '' or what went wrong; run
  while no other image has clones }
function KeptArena: UnicodeString;
const KEPT_MOST = 8;
var T: TKeptThread; One, Other: TEngineImage; Kept: Integer;
begin
  T := TKeptThread.Create(True, 64 * 1024 * 1024);
  try
    T.Image := TEngineImage.Create(@BuildBare, @TeardownBare, nil);
    T.Start;
    T.WaitFor;
    Result := T.Err;
    T.Image.Free;
  finally
    T.Free;
  end;
  if Result <> '' then Exit;
  One := TEngineImage.Create(@BuildBare, @TeardownBare, nil);
  Other := TEngineImage.Create(@BuildBare, @TeardownBare, nil);
  try
    Result := HoldAtOnce(One, 2);
    if Result = '' then Result := HoldAtOnce(Other, 1);
    { the other image's clone takes none of the first's arenas and leaves one of its own }
    if (Result = '') and (EngineCloneArenasKept <> 3) then
      Result := UnicodeString(Format('two images keep %d arenas after three clones', [EngineCloneArenasKept]));
    if Result = '' then Result := HoldAtOnce(One, KEPT_MOST + 1);
    if (Result = '') and (EngineCloneArenasKept <> KEPT_MOST) then
      Result := UnicodeString(Format('%d arenas kept after %d clones at once', [EngineCloneArenasKept, KEPT_MOST + 1]));
  finally
    One.Free;
    Kept := EngineCloneArenasKept;
    Other.Free;
  end;
  if (Result = '') and (Kept <> 1) then
    Result := UnicodeString(Format('%d arenas kept for the image that is left', [Kept]));
end;

const
  HOST_SCRIPTS: array[0..4] of UnicodeString = (
    'const u = new URL("https://example.com/a?b=1"); u.searchParams.get("b") + u.host + ' +
      'new TextEncoder().encode("hé").length + structuredClone({ a: [1] }).a[0] + typeof setTimeout',
    'let out = ""; await new Promise(r => setTimeout(() => { out = "timer"; r(); }, 1)); ' +
      'out + typeof Temporal.Now.instant + typeof performance.now() + new Blob(["ab"]).size + typeof fetch',
    'console.log("from the clone"); String(typeof Math.random()) + [3, 1, 2].toSorted().join("")',
    { the job queue's segments (its threadvars in the image): 1,000 jobs fill several, in order }
    'const order = []; for (let i = 0; i < 1000; i++) { if (i % 3) queueMicrotask(() => order.push(i)); ' +
      'else Promise.resolve(i).then(v => order.push(v)); } await null; ' +
      'order.length + String(order.every((v, i) => v === i))',
    'String(Math.random())'
  );

type
  TOutput = class
  public
    Text: UnicodeString;
    procedure Console(const Method, Line: UnicodeString);
  end;

procedure TOutput.Console(const Method, Line: UnicodeString);
begin
  Text := Text + Line + #10;
end;

type
  { engines from a template (or built with its settings), one after another on one thread }
  THostThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Template: TGocciaEngineTemplate;
    Settings: TGocciaHostSettings;
    Rounds: Integer;
    ChangeTimers: Boolean;
    Results: array of UnicodeString;
    Err: UnicodeString;
    Cloned: Integer;
    Nanos: Int64;
  end;

procedure THostThread.Execute;
var R, I: Integer; E: TGocciaEngine; Res: TGocciaRunResult; Out_: TOutput; T0: Int64; PrepErr: UnicodeString;
begin
  Out_ := TOutput.Create;
  try
    try
      for R := 1 to Rounds do
        for I := 0 to High(HOST_SCRIPTS) do
        begin
          T0 := GetNanoseconds;
          if Template <> nil then E := Template.NewEngine
          else
          begin
            E := TGocciaEngine.Create;
            E.Profile := Settings.Profile;
            E.ConfigJson := Settings.ConfigJson;
            E.ExposeTimers := Settings.ExposeTimers;
            E.Deterministic := Settings.Deterministic;
          end;
          try
            if ChangeTimers then E.ExposeTimers := not E.ExposeTimers;
            if not E.PrepareHost(PrepErr) then raise Exception.Create(string(PrepErr));
            Inc(Nanos, GetNanoseconds - T0);
            if E.Cloned then Inc(Cloned);
            Out_.Text := '';
            E.OnConsole := Out_.Console;
            E.SourceKind := gskModule;
            E.ResultForm := grfString;
            Res := E.Run('/main.js', HOST_SCRIPTS[I]);
            SetLength(Results, Length(Results) + 1);
            if Res.Ok then Results[High(Results)] := Res.ResultText + '|' + Out_.Text
            else Results[High(Results)] := 'error: ' + UnicodeString(Res.ErrorMessage);
          finally
            E.Free;
          end;
        end;
    except
      on X: Exception do Err := 'raised: ' + UnicodeString(X.Message);
    end;
  finally
    Out_.Free;
  end;
  RunThreadvarCleanups;
end;

type
  { an engine of a deterministic template made nondeterministic before its host, then a built engine on the same
    thread, then one built after such an engine was freed unprepared: each reads the system's clock, not the
    template's frozen one }
  TClockThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Template: TGocciaEngineTemplate;
    Results: array[0..2] of UnicodeString;
    Err: UnicodeString;
  end;

procedure TClockThread.Execute;
var I: Integer; E: TGocciaEngine; Res: TGocciaRunResult; PrepErr: UnicodeString;
begin
  try
    for I := 0 to 2 do
    begin
      if I = 0 then
      begin
        E := Template.NewEngine;
        E.Deterministic := False;
      end
      else
      begin
        if I = 2 then
        begin
          { a template engine made nondeterministic, then freed before its host was prepared }
          E := Template.NewEngine;
          E.Deterministic := False;
          E.Free;
        end;
        E := TGocciaEngine.Create;
      end;
      try
        if not E.PrepareHost(PrepErr) then raise Exception.Create(string(PrepErr));
        E.SourceKind := gskModule;
        E.ResultForm := grfString;
        Res := E.Run('/main.js', 'String(Date.now() > 1e12) + String(performance.timeOrigin > 1e12) + ' +
          'Temporal.Now.timeZoneId()');
        if Res.Ok then Results[I] := Res.ResultText else Results[I] := 'error: ' + UnicodeString(Res.ErrorMessage);
      finally
        E.Free;
      end;
    end;
  except
    on X: Exception do Err := 'raised: ' + UnicodeString(X.Message);
  end;
  RunThreadvarCleanups;
end;

function RunHost(Template: TGocciaEngineTemplate; const Settings: TGocciaHostSettings; Rounds: Integer;
  ChangeTimers: Boolean; out Nanos: Int64; out Cloned: Integer; out Err: UnicodeString): TArray<UnicodeString>;
var T: THostThread;
begin
  T := THostThread.Create(True, 64 * 1024 * 1024);
  try
    T.Template := Template;
    T.Settings := Settings;
    T.Rounds := Rounds;
    T.ChangeTimers := ChangeTimers;
    T.Start;
    T.WaitFor;
    Result := Copy(T.Results);
    Nanos := T.Nanos;
    Cloned := T.Cloned;
    Err := T.Err;
  finally
    T.Free;
  end;
end;

{ a thread's own file source, set before its engine exists (SetFileReadHook): it serves /served.js only }
function ServeFile(const Path: UnicodeString; var B: RawByteString): Boolean;
begin
  Result := Path = '/served.js';
  if Result then B := 'export const v = "served";' else B := '';
end;

type
  { one thread, engines from a template in turn, its file source set before each: the clone (on a thread an engine
    used, from the second on) keeps it, as a built engine does }
  THookThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Template: TGocciaEngineTemplate;
    Results: array of UnicodeString;
    Clones: Integer;
  end;

procedure THookThread.Execute;
var
  K: Integer; E: TGocciaEngine; R: TGocciaRunResult; PrepErr: UnicodeString;
  Ctx: TGocciaSandboxContext; Resolver: TGocciaSandboxModuleResolver;
begin
  { the resolver finds /served.js in a file system of its own (no sandbox runs: the thread's source serves it) }
  Ctx := TGocciaSandboxContext.Create;
  Ctx.Fs.WriteAllText('/served.js', 'export const v = "from the resolver file system";');
  Resolver := TGocciaSandboxModuleResolver.Create(Ctx.Fs, '/');
  for K := 1 to 3 do
  begin
    SetFileReadHook(ServeFile);
    try
      if Template <> nil then E := Template.NewEngine else E := TGocciaEngine.Create;
      try
        if not E.PrepareHost(PrepErr) then
        begin
          SetLength(Results, Length(Results) + 1);
          Results[High(Results)] := 'prepare: ' + PrepErr;
          Continue;
        end;
        if E.Cloned then Inc(Clones);
        E.Resolver := Resolver;
        E.ProjectRoot := '/';
        E.SourceKind := gskModule;
        E.ResultForm := grfString;
        R := E.Run('/main.js', 'import { v } from "./served.js"; v;');
        SetLength(Results, Length(Results) + 1);
        if R.Ok then Results[High(Results)] := UnicodeString(R.ResultText)
        else Results[High(Results)] := 'error: ' + UnicodeString(R.ErrorMessage);
      finally
        E.Free;
      end;
    finally
      SetFileReadHook(nil);
    end;
  end;
  Resolver.Free;
  Ctx.Free;
  RunThreadvarCleanups;
end;

type
  { two clones in turn on one thread: each holds Blob (LazyHold, ADR 0273) as a hold of its own, and the second
    refuses the first's hold, as a built engine refuses another engine's }
  THoldThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Template: TGocciaEngineTemplate;
    Outcome: UnicodeString;
  end;

procedure THoldThread.Execute;
var E: TGocciaEngine; H1, H2: TLazyHold; V: TValue; PrepErr: UnicodeString; Refused: Boolean;
begin
  Outcome := '';
  try
    E := Template.NewEngine;
    try
      if not E.PrepareHost(PrepErr) then raise Exception.Create(string(PrepErr));
      H1 := Default(TLazyHold);
      if not LazyHold(GlobalObj, AtomOf('Blob'), H1) then raise Exception.Create('first clone: no hold of Blob');
      if not (LazyHeld(H1, V) and IsCallable(V)) then raise Exception.Create('first clone: Blob not held');
    finally
      E.Free;
    end;
    E := Template.NewEngine;
    try
      if not E.PrepareHost(PrepErr) then raise Exception.Create(string(PrepErr));
      H2 := Default(TLazyHold);
      if not LazyHold(GlobalObj, AtomOf('Blob'), H2) then raise Exception.Create('second clone: no hold of Blob');
      if H2.Engine = H1.Engine then raise Exception.Create('two clones share an engine number');
      if not (LazyHeld(H2, V) and IsCallable(V)) then raise Exception.Create('second clone: Blob not held');
      Refused := False;
      try
        LazyHeld(H1, V);
      except
        on EArgumentOutOfRangeException do Refused := True;
      end;
      if not Refused then raise Exception.Create('the second clone took the first clone''s hold');
    finally
      E.Free;
    end;
    Outcome := 'ok';
  except
    on X: Exception do Outcome := UnicodeString(X.Message);
  end;
  RunThreadvarCleanups;
end;

{ on the calling thread: a hot function over a new global AName, run on an engine from ATemplate (or built with its
  settings); its result and the function's JIT state. Where the JIT is
  built a clone must compile as a built engine does. }
function RunHot(ATemplate: TGocciaEngineTemplate; const ASettings: TGocciaHostSettings; const AName: UnicodeString;
  out ACloned: Boolean): UnicodeString;
var E: TGocciaEngine; R: TGocciaRunResult; Closure: TValue; T: PFuncTemplate; PrepErr: UnicodeString;
begin
  if ATemplate <> nil then E := ATemplate.NewEngine
  else
  begin
    E := TGocciaEngine.Create;
    E.Profile := ASettings.Profile;
  end;
  try
    if not E.PrepareHost(PrepErr) then Exit('prepare: ' + PrepErr);
    ACloned := E.Cloned;
    E.ResultForm := grfString;
    R := E.Run('hot-' + AName + '.js', 'globalThis.' + AName + ' = (n) => { const o = { n, s: "k" + (n % 5) }; ' +
      'return o.n + o.s.length; }; let sum = 0; for (let i = 0; i < 5000; i++) sum += ' + AName + '(i); ' +
      'String(sum) + [1, 2, 3].map((x) => x * sum).join(",");');
    if not R.Ok then Exit('error: ' + UnicodeString(R.ErrorMessage));
    Result := UnicodeString(R.ResultText);
    if GetV(GlobalObj, AtomOf(AName), Closure) and IsObject(Closure) and (ObjOf(Closure)^.OKind = okFunction) then
    begin
      T := PFuncTemplate(ObjOf(Closure)^.Native);
      if (T^.JitState = 1) and (T^.Jit <> nil) then Result := Result + ' compiled' else Result := Result + ' interpreted';
    end
    else Result := Result + ' no closure';
  finally
    E.Free;
  end;
end;

type
  { how much memory each engine left on a thread that runs one after another and never the thread's cleanups, as a
    host's own thread may }
  TLeftoverThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Left: array[0..3] of Int64;
    Err: UnicodeString;
  end;

procedure TLeftoverThread.Execute;
const DATE = '(Temporal.PlainDate.from("2024-01-01").withCalendar("%s").year > 0) + ""';
var I: Integer; Calendar, Got: UnicodeString;
begin
  try
    for I := 0 to High(Left) do
    begin
      if I = High(Left) then Calendar := 'chinese' else Calendar := 'gregory';
      EngineInit;
      Got := RunOne(UnicodeString(Format(string(DATE), [string(Calendar)])));
      EngineDone;
      if Got <> 'true' then Err := Calendar + ': ' + Got;
      Left[I] := GetFPCHeapStatus.CurrHeapUsed;
    end;
  except
    on X: Exception do Err := 'raised: ' + UnicodeString(X.Message);
  end;
  RunThreadvarCleanups;
end;

const
  { less than the calendars' caches take (491,520 bytes), and more than an engine leaves otherwise }
  LEFTOVER_MOST_BYTES = 256 * 1024;
  { the registered threadvars an engine image restores, together (docs/core-patterns.md, Thread State) }
  THREADVARS_MOST_BYTES = 128 * 1024;

var
  Image: TEngineImage;
  Template: TGocciaEngineTemplate;
  Settings: TGocciaHostSettings;
  Det: Boolean;
  Want, Got: TArray<UnicodeString>;
  Failures, I, K, Cloned: Integer;
  Nanos, BuildNs, CloneNs: Int64;
  Err, Stale: UnicodeString;
  ClockThread: TClockThread;
  Broken, Largest: Integer;
  Calls: LongInt;
  S: TEngineImageStats;
  Hot, HotClone: UnicodeString;
  HookThread: THookThread;
  HoldThread: THoldThread;
  Leftover: TLeftoverThread;
  WasCloned: Boolean;

procedure Fail(const Msg: UnicodeString);
begin
  WriteLn('FAIL: ', Msg);
  Inc(Failures);
end;

begin
  Failures := 0;
  Want := RunThread(nil, 1, Nanos, Cloned, Err);
  if Err <> '' then Fail('built engine: ' + Err);
  { the results compared below are the scripts' own }
  if (Length(Want) = 0) or (Want[0] <> '2') then Fail('a built engine gives no result for the first script');
  Leftover := TLeftoverThread.Create(True, 64 * 1024 * 1024);
  try
    Leftover.Start;
    Leftover.WaitFor;
    if Leftover.Err <> '' then Fail('engines one after another on a thread: ' + Leftover.Err);
    if Leftover.Left[3] - Leftover.Left[2] > LEFTOVER_MOST_BYTES then
      Fail(Format('an engine that read a Chinese date left %d bytes on its thread', [Leftover.Left[3] - Leftover.Left[2]]));
  finally
    Leftover.Free;
  end;
  Image := TEngineImage.Create(@BuildBare, @TeardownBare, nil);
  try
    if not EngineCloningSupported then
    begin
      if Image.Available then Fail('an image is available where cloning is not supported');
      WriteLn('cloning not supported here: ', Image.Reason);
    end
    else if not Image.Available then
      Fail('image refused: ' + Image.Reason)
    else
    begin
      S := Image.Stats;
      WriteLn(Format('image: arena %d bytes, kept %d in %d runs, %d arena and %d threadvar pointers, threadvars %d of %d '
        + 'bytes, captured in %.1f ms', [S.ArenaBytes, S.ImageBytes, S.Runs, S.ArenaPointers, S.ThreadPointers,
        S.ThreadBytes, S.ThreadSpan, S.CaptureNs / 1e6]));
      if S.ThreadSpan > THREADVARS_MOST_BYTES then
      begin
        Largest := 0;
        for K := 1 to ThreadStateCount - 1 do
          if ThreadStateAt(K).Size > ThreadStateAt(Largest).Size then Largest := K;
        Fail(Format('the threadvars span %d bytes, more than %d; the largest is %s with %d: make it on first use',
          [S.ThreadSpan, THREADVARS_MOST_BYTES, ThreadStateAt(Largest).Name, ThreadStateAt(Largest).Size]));
      end;
      { fresh threads, one engine each }
      BuildNs := 0;
      CloneNs := 0;
      for K := 1 to 20 do
      begin
        Got := RunThread(Image, 1, Nanos, Cloned, Err);
        Inc(CloneNs, Nanos);
        if Err <> '' then Fail('clone: ' + Err);
        if Cloned <> 1 then Fail('a fresh thread did not clone');
        for I := 0 to High(Want) do
          if (I > High(Got)) or (Got[I] <> Want[I]) then
            Fail(Format('fresh clone, script %d: %s, built: %s', [I, Got[I], Want[I]]));
        RunThread(nil, 1, Nanos, Cloned, Err);
        Inc(BuildNs, Nanos);
      end;
      WriteLn(Format('fresh thread: clone %.3f ms, build %.3f ms', [CloneNs / 20 / 1e6, BuildNs / 20 / 1e6]));
      { one thread, several engines in turn: each clone over what the last left }
      Got := RunThread(Image, 5, Nanos, Cloned, Err);
      if Err <> '' then Fail('reused thread: ' + Err);
      if Cloned <> 5 then Fail(Format('a reused thread cloned %d of 5', [Cloned]));
      for I := 0 to High(Got) do
        if Got[I] <> Want[I mod Length(Want)] then
          Fail(Format('reused thread, result %d: %s, built: %s', [I, Got[I], Want[I mod Length(Want)]]));
      { a clone after a built engine starts from what a clone on a fresh thread starts from }
      Stale := StaleAfterBuilt(Image, Err);
      if Err <> '' then Fail('clone after a built engine: ' + Err)
      else if Stale <> '' then Fail('a clone after a built engine kept its threadvars: ' + Stale);
      { one thread, built and cloned engines in turn: each clone over what a built engine left }
      Got := RunThread(Image, 6, Nanos, Cloned, Err, True);
      if Err <> '' then Fail('built then cloned: ' + Err);
      if Cloned <> 3 then Fail(Format('a thread alternating built and cloned engines cloned %d of 3', [Cloned]));
      for I := 0 to High(Got) do
        if Got[I] <> Want[I mod Length(Want)] then
          Fail(Format('built then cloned, result %d: %s, built: %s', [I, Got[I], Want[I mod Length(Want)]]));
      if EngineCloneArenasHeld <> 0 then
        Fail(Format('%d arena(s) still held after every clone ended', [EngineCloneArenasHeld]));
    end;
  finally
    Image.Free;
  end;
  if EngineCloneArenasKept <> 0 then
    Fail(Format('%d arena(s) still kept after their image was freed', [EngineCloneArenasKept]));
  {$IFDEF LINUX}
  if EngineCloningSupported then
  begin
    Err := KeptArena;
    if Err <> '' then Fail('a kept arena: ' + Err);
  end;
  {$ENDIF}
  { a global the builds set to their memory: refused on Linux, the one platform that scans the program's globals }
  {$IFDEF LINUX}
  if EngineCloningSupported then
  begin
    Image := TEngineImage.Create(@BuildLeaky, @TeardownLeaky, nil);
    try
      if Image.Available then Fail('an image whose builds left a global pointing at their memory was taken')
      else if Pos('globals', Image.Reason) = 0 then Fail('leaky image refused for another reason: ' + Image.Reason);
    finally
      Image.Free;
    end;
    Leaked := nil;
    Calls := 0;
    Image := TEngineImage.Create(@BuildLeakyOnce, @TeardownBare, @Calls);
    try
      if Image.Available then Fail('an image was taken whose first build alone left a global pointing at its memory');
    finally
      Image.Free;
    end;
    Leaked := nil;
    Calls := 0;
    Image := TEngineImage.Create(@BuildChance, @TeardownBare, @Calls);
    try
      if not Image.Available then Fail('a number that reads as an address refused an image: ' + Image.Reason);
    finally
      Image.Free;
    end;
  end;
  {$ENDIF}
  { a capture whose build fails is refused with the build's reason, and gives its arena back }
  if EngineCloningSupported then
  begin
    Broken := EngineCloneArenasBroken;
    for K := 1 to 3 do
    begin
      Calls := 0;
      Image := TEngineImage.Create(@BuildFailing, @TeardownBare, @Calls);
      try
        if Image.Available then Fail('an image whose build failed was taken')
        else if Pos('a build that fails', Image.Reason) = 0 then Fail('failed build refused for another reason: ' +
          Image.Reason);
      finally
        Image.Free;
      end;
    end;
    if EngineCloneArenasBroken <> Broken then
      Fail(Format('failed captures left %d arena(s) mapped for good', [EngineCloneArenasBroken - Broken]));
    if EngineCloneArenasHeld <> 0 then
      Fail(Format('failed captures hold %d arena(s)', [EngineCloneArenasHeld]));
  end;
  { templates: the host installed, in the default and the deterministic profile }
  for Det := False to True do
  begin
    Settings := DefaultHostSettings;
    Settings.Deterministic := Det;
    Want := RunHost(nil, Settings, 1, False, Nanos, Cloned, Err);
    BuildNs := Nanos;
    if Err <> '' then Fail('built host engine: ' + Err);
    Template := TGocciaEngineTemplate.Create(Settings);
    try
      if EngineCloningSupported and not Template.Available then Fail('template refused: ' + Template.Reason);
      if Template.Available then
        WriteLn(Format('template (deterministic %s): arena %d bytes, kept %d, captured in %.1f ms', [BoolToStr(Det, True),
          Template.Image.Stats.ArenaBytes, Template.Image.Stats.ImageBytes, Template.Image.Stats.CaptureNs / 1e6]));
      Got := RunHost(Template, Settings, 3, False, Nanos, Cloned, Err);
      if Err <> '' then Fail('template engine: ' + Err);
      if Template.Available and (Cloned <> 3 * Length(HOST_SCRIPTS)) then
        Fail(Format('%d of %d template engines were clones', [Cloned, 3 * Length(HOST_SCRIPTS)]));
      WriteLn(Format('host engine ready: template %.3f ms, built %.3f ms', [Nanos / Length(Got) / 1e6,
        BuildNs / Length(Want) / 1e6]));
      for I := 0 to High(Got) do
      begin
        K := I mod Length(Want);
        { Math.random differs from engine to engine unless the profile is deterministic }
        if (K = High(HOST_SCRIPTS)) and not Det then Continue;
        if Got[I] <> Want[K] then Fail(Format('template engine %d: %s, built: %s', [I, Got[I], Want[K]]));
      end;
      { a fixed setting changed after NewEngine: the engine is built again, and right }
      Got := RunHost(Template, Settings, 1, True, Nanos, Cloned, Err);
      if Err <> '' then Fail('changed template engine: ' + Err);
      if Cloned <> 0 then Fail('an engine whose fixed setting changed stayed a clone');
      if (Length(Got) > 0) and (Got[0] <> Want[0].Replace('function', 'undefined')) then
        Fail('changed template engine: ' + Got[0] + ', want ' + Want[0].Replace('function', 'undefined'));
      { the deterministic profile turned off after NewEngine: the system's clocks and time zone, for that engine and
        the next built one }
      if Det then
      begin
        ClockThread := TClockThread.Create(True, 64 * 1024 * 1024);
        try
          ClockThread.Template := Template;
          ClockThread.Start;
          ClockThread.WaitFor;
          if ClockThread.Err <> '' then Fail('nondeterministic engine of a deterministic template: ' + ClockThread.Err);
          for I := 0 to 2 do
            if not ClockThread.Results[I].StartsWith('truetrue') then
              Fail(Format('%s after a deterministic template engine turned nondeterministic: %s',
                [IfThen(I = 0, 'that engine', IfThen(I = 1, 'the next built engine',
                'a built engine after one freed unprepared')), ClockThread.Results[I]]));
          WriteLn('deterministic template engine made nondeterministic: ', ClockThread.Results[0], ', next built: ',
            ClockThread.Results[1], ', built after one freed unprepared: ', ClockThread.Results[2]);
        finally
          ClockThread.Free;
        end;
      end;
    finally
      Template.Free;
    end;
  end;
  { a thread's own file source, set before each engine, outlives the clones made over it as it outlives built engines }
  for Det := False to True do
  begin
    if Det then Template := TGocciaEngineTemplate.Create(DefaultHostSettings) else Template := nil;
    HookThread := THookThread.Create(True, 64 * 1024 * 1024);
    try
      HookThread.Template := Template;
      HookThread.Start;
      HookThread.WaitFor;
      if not Det then
      begin
        Want := Copy(HookThread.Results);
        for I := 0 to High(Want) do
          if Want[I] <> 'served' then Fail('a built engine over a thread''s file source: ' + Want[I]);
      end
      else
      begin
        WriteLn('over a thread''s file source: ', string.Join(', ', HookThread.Results));
        if Length(HookThread.Results) <> Length(Want) then Fail('the file source threads ran differently');
        for I := 0 to High(HookThread.Results) do
          if (I > High(Want)) or (HookThread.Results[I] <> Want[I]) then
            Fail(Format('engine %d over a thread''s file source: %s, built: %s', [I + 1, HookThread.Results[I],
              Want[I]]));
        if Template.Available and (HookThread.Clones <> 3) then
          Fail(Format('%d of 3 engines over a thread''s file source were clones', [HookThread.Clones]));
      end;
    finally
      HookThread.Free;
      Template.Free;
    end;
  end;
  { holds: each clone numbers itself }
  Template := TGocciaEngineTemplate.Create(DefaultHostSettings);
  HoldThread := THoldThread.Create(True, 64 * 1024 * 1024);
  try
    HoldThread.Template := Template;
    HoldThread.Start;
    HoldThread.WaitFor;
    if EngineCloningSupported and not Template.Available then Fail('hold template refused: ' + Template.Reason);
    if HoldThread.Outcome <> 'ok' then Fail('holds on clones: ' + HoldThread.Outcome);
  finally
    HoldThread.Free;
    Template.Free;
  end;
  { the main thread: clones and built engines in turn, then under GCStress (a collection at
    every allocation moves what a clone copied in) }
  Settings := DefaultHostSettings;
  Settings.Profile.ForLoop := True;
  Template := TGocciaEngineTemplate.Create(Settings);
  try
    for Det := False to True do
    begin
      GCStress := Det;
      try
        for K := 1 to 3 do
        begin
          Hot := RunHot(nil, Settings, 'built' + IntToStr(K), WasCloned);
          HotClone := RunHot(Template, Settings, 'clone' + IntToStr(K), WasCloned);
          if Template.Available and not WasCloned then Fail('a main-thread template engine was built');
          if HotClone <> Hot then
            Fail(Format('main thread (GCStress %s), engine %d: clone %s, built %s', [BoolToStr(Det, True), K, HotClone,
              Hot]));
          if K = 1 then
            WriteLn(Format('main thread (GCStress %s): %s', [BoolToStr(Det, True), HotClone]));
        end;
      finally
        GCStress := False;
      end;
    end;
    { JitInterpretThread is the thread's, not an engine's (ADR 0276): an image never restores it, so a clone on a
      thread that asked for the interpreter stays interpreted }
    JitInterpretThread(True);
    try
      HotClone := RunHot(Template, Settings, 'interpretonly', WasCloned);
      if (Pos(' interpreted', HotClone) = 0) or (Template.Available and not WasCloned) then
        Fail('main thread, JitInterpretThread(True): clone ' + HotClone);
    finally
      JitInterpretThread(False);
    end;
  finally
    Template.Free;
  end;
  { a thread's caches made by its last engine live in that engine's arena until the thread's cleanups run (a thread's
    end, or its next clone): the main thread runs them here }
  RunThreadvarCleanups;
  if EngineCloneArenasHeld <> 0 then
    Fail(Format('%d arena(s) still held after every template engine ended', [EngineCloneArenasHeld]));
  if EngineCloneArenasKept <> 0 then
    Fail(Format('%d arena(s) still kept after every template was freed', [EngineCloneArenasKept]));
  if Failures > 0 then
  begin
    WriteLn(Failures, ' failure(s)');
    Halt(1);
  end;
  WriteLn('engine image test passed');
end.
