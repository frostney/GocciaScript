program EngineImageTest;

{ Engine images (Goccia.Clone, ADR 0274): an image of a bare engine (EngineInit) is captured, then clones run scripts
  on fresh threads and on threads that already had an engine, and must print what built engines print. Every clone's
  arena must be given back once its engine and thread end. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Clone,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Engine,
  Goccia.Eval,
  Goccia.Instructions,
  Goccia.VM,
  Goccia.ThreadCleanupRegistry,
  TimingUtils;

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

{ runs the script on the thread's engine: its completion value, or the error }
function RunOne(const Source: UnicodeString): UnicodeString;
var T: PFuncTemplate; Err: UnicodeString; V, S: TValue;
begin
  if not ParseAndCompile(Source, 'test.js', False, T, Err, 1) then Exit('compile: ' + Err);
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
      if (Image <> nil) and Image.Clone(E) then Inc(Cloned)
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
  out Err: UnicodeString): TArray<UnicodeString>;
var T: TEngineThread;
begin
  T := TEngineThread.Create(True, 64 * 1024 * 1024);
  try
    T.Image := Image;
    T.Rounds := Rounds;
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

const
  HOST_SCRIPTS: array[0..3] of UnicodeString = (
    'const u = new URL("https://example.com/a?b=1"); u.searchParams.get("b") + u.host + ' +
      'new TextEncoder().encode("hé").length + structuredClone({ a: [1] }).a[0] + typeof setTimeout',
    'let out = ""; await new Promise(r => setTimeout(() => { out = "timer"; r(); }, 1)); ' +
      'out + typeof Temporal.Now.instant + typeof performance.now() + new Blob(["ab"]).size + typeof fetch',
    'console.log("from the clone"); String(typeof Math.random()) + [3, 1, 2].toSorted().join("")',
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

var
  Image: TEngineImage;
  Template: TGocciaEngineTemplate;
  Settings: TGocciaHostSettings;
  Det: Boolean;
  Want, Got: TArray<UnicodeString>;
  Failures, I, K, Cloned: Integer;
  Nanos, BuildNs, CloneNs: Int64;
  Err: UnicodeString;
  S: TEngineImageStats;

procedure Fail(const Msg: UnicodeString);
begin
  WriteLn('FAIL: ', Msg);
  Inc(Failures);
end;

begin
  Failures := 0;
  Want := RunThread(nil, 1, Nanos, Cloned, Err);
  if Err <> '' then Fail('built engine: ' + Err);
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
      if EngineCloneArenasHeld <> 0 then
        Fail(Format('%d arena(s) still held after every clone ended', [EngineCloneArenasHeld]));
    end;
  finally
    Image.Free;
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
    finally
      Template.Free;
    end;
  end;
  if EngineCloneArenasHeld <> 0 then
    Fail(Format('%d arena(s) still held after every template engine ended', [EngineCloneArenasHeld]));
  if Failures > 0 then
  begin
    WriteLn(Failures, ' failure(s)');
    Halt(1);
  end;
  WriteLn('engine image test passed');
end.
