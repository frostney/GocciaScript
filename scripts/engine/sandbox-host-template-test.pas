program SandboxHostTemplateTest;

{ TGocciaSandboxHost with engine templates (OnEngineTemplate, ADR 0274): a root run and its nested runScript runs, two
  deep, all on this thread, start as clones of one template and print what the same runs print on built engines, in the default and the deterministic profile. Every engine of a template run must be a clone, and no
  clone's arena may be held once the host is done. Prints "Sandbox host templates: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SyncObjs,
  SysUtils,

  Goccia.Clone,
  Goccia.Sandbox.Host,
  Goccia.Embed,
  Goccia.Sandbox,
  Goccia.Sandbox.Context,
  Goccia.Sandbox.Modules,
  Goccia.ThreadCleanupRegistry;

{ the scripts: with ARandom (the deterministic profile, where Math.random is seeded and a child's stream is forked
  from its caller's) each level also prints Math.random's values, which must then repeat }
function RandLine(ARandom: Boolean; const ALevel: string): string;
begin
  if ARandom then Result := 'console.log("rand ' + ALevel + '", Math.random(), Math.random());' + LineEnding
  else Result := '';
end;

function MainSource(ARandom: Boolean): string;
begin
  Result :=
    'import { runScript } from "goccia";' + LineEnding +
    'const results = [0, 1, 2].map((i) => runScript("/child.js"));' + LineEnding +
    'console.log("main", JSON.stringify(results), typeof setTimeout, new URL("a", "https://x.test/b/").href);' +
    LineEnding +
    'console.log("random", Math.random() < 1, [1, 2, 3].map((x) => x * 2).join());' + LineEnding +
    RandLine(ARandom, 'main');
end;

function ChildSource(ARandom: Boolean): string;
begin
  Result :=
    'import { runScript } from "goccia";' + LineEnding +
    'const inner = runScript("/grandchild.js");' + LineEnding +
    'console.log("child", new TextEncoder().encode("héllo").length, JSON.stringify(inner));' + LineEnding +
    RandLine(ARandom, 'child') +
    'class P { #v = 2; get v() { return this.#v; } }' + LineEnding +
    '({ ok: true, v: new P().v, inner });';
end;

function GrandchildSource(ARandom: Boolean): string;
begin
  Result := RandLine(ARandom, 'grandchild') +
    'console.log("grandchild", structuredClone({ a: [1, { b: 2 }] }).a[1].b, Temporal.PlainDate.from("2026-12-10").dayOfWeek);'
      + LineEnding +
    '"deep";';
end;

type
  TFixture = class
  public
    Template: TGocciaEngineTemplate;
    Lock: TCriticalSection;
    Lines: TStringList;
    Engines, Clones: Integer;
    PrepareError: string;
    constructor Create;
    destructor Destroy; override;
    function TemplateFor(const ARun: TGocciaSandboxRun): TGocciaEngineTemplate;
    procedure Configure(const ARun: TGocciaSandboxRun);
    procedure OnLine(const AMethod, ALine: string);
  end;

constructor TFixture.Create;
begin
  Lock := TCriticalSection.Create;
  Lines := TStringList.Create;
end;

destructor TFixture.Destroy;
begin
  Lines.Free;
  Lock.Free;
  inherited;
end;

function TFixture.TemplateFor(const ARun: TGocciaSandboxRun): TGocciaEngineTemplate;
begin
  Result := Template;
end;

procedure TFixture.Configure(const ARun: TGocciaSandboxRun);
var Err: UnicodeString;
begin
  ARun.LogLine := OnLine;
  { the host's own settings are in place: prepared now, the engine says whether it stayed a clone }
  if not ARun.Engine.PrepareHost(Err) then
  begin
    Lock.Enter;
    PrepareError := string(Err);
    Lock.Leave;
  end;
  Lock.Enter;
  try
    Inc(Engines);
    if ARun.Engine.Cloned then Inc(Clones);
  finally
    Lock.Leave;
  end;
end;

procedure TFixture.OnLine(const AMethod, ALine: string);
begin
  Lock.Enter;
  try
    Lines.Add(AMethod + ': ' + ALine);
  finally
    Lock.Leave;
  end;
end;

var
  Failures: Integer = 0;

procedure Fail(const AWhat: string);
begin
  WriteLn(ErrOutput, 'FAIL: ', AWhat);
  Inc(Failures);
end;

{ runs /main.js on a host, with engines from ATemplate when it is not nil: the console lines, the root's outcome and
  the engines' count }
function RunCase(ATemplate: TGocciaEngineTemplate; ADeterministic: Boolean; out AEngines, AClones: Integer): string;
var
  Host: TGocciaSandboxHost;
  Fixture: TFixture;
  R: TGocciaSandboxRunResult;
begin
  Fixture := TFixture.Create;
  Host := TGocciaSandboxHost.Create(DEFAULT_SANDBOX_BYTE_QUOTA, DEFAULT_SANDBOX_NODE_QUOTA);
  try
    Fixture.Template := ATemplate;
    Host.Context.Fs.WriteAllText('/main.js', MainSource(ADeterministic));
    Host.Context.Fs.WriteAllText('/child.js', ChildSource(ADeterministic));
    Host.Context.Fs.WriteAllText('/grandchild.js', GrandchildSource(ADeterministic));
    Host.TimeoutMilliseconds := 20000;
    Host.Deterministic := ADeterministic;
    Host.OnConfigureEngine := Fixture.Configure;
    if ATemplate <> nil then Host.OnEngineTemplate := Fixture.TemplateFor;
    R := Host.Run('/main.js');
    if Fixture.PrepareError <> '' then Fail('PrepareHost: ' + Fixture.PrepareError);
    Result := Fixture.Lines.Text + Format('ok %s exit %d %s', [BoolToStr(R.Ok, True), R.ExitCode, R.ErrorMessage]);
    AEngines := Fixture.Engines;
    AClones := Fixture.Clones;
  finally
    Host.Free;
    Fixture.Free;
  end;
end;

type
  { one thread, several engines in turn, its sandbox set before each: a clone on a thread an engine used keeps the
    thread's sandbox file source (a module import reads the sandbox's files) }
  TReuseThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Template: TGocciaEngineTemplate;
    Results: TStringList;
    Clones: Integer;
    Err: string;
  end;

procedure TReuseThread.Execute;
var
  Ctx: TGocciaSandboxContext;
  Resolver: TGocciaSandboxModuleResolver;
  E: TGocciaEngine;
  Out_: TFixture;
  R: TGocciaRunResult;
  K: Integer;
  PrepErr: UnicodeString;
begin
  Out_ := TFixture.Create;
  Ctx := TGocciaSandboxContext.Create;
  try
    try
      Ctx.Fs.WriteAllText('/m.js', 'export const v = 6 * 7;');
      for K := 1 to 3 do
      begin
        SetSandbox(Ctx);
        Resolver := TGocciaSandboxModuleResolver.Create(Ctx.Fs, '/');
        try
          E := Template.NewEngine;
          try
            E.Resolver := Resolver;
            E.ExposeTimers := False;
            if not E.PrepareHost(PrepErr) then raise Exception.Create(string(PrepErr));
            if E.Cloned then Inc(Clones);
            E.SourceKind := gskModule;
            E.ResultForm := grfString;
            R := E.Run('/main.js', 'import { v } from "./m.js"; import { readFileSync } from "fs"; ' +
              'String(v) + " " + readFileSync("/m.js", "utf8").length;');
            if R.Ok then Results.Add(string(R.ResultText)) else Results.Add('error: ' + R.ErrorMessage);
          finally
            E.Free;
          end;
        finally
          Resolver.Free;
          SetSandbox(nil);
        end;
      end;
    except
      on X: Exception do Err := X.Message;
    end;
  finally
    Ctx.Free;
    Out_.Free;
  end;
  RunThreadvarCleanups;
end;

{ one deterministic template serves every seed: its engines stay clones, and each draws its own seed's numbers }
procedure CheckSeeds(ATemplate: TGocciaEngineTemplate);
const
  SEEDS: array[0..3] of Int64 = (42, 0, 9007199254740991, 42);
  FIRST_DRAWS: array[0..3] of UnicodeString =
    ('0.7415648787718233', '0.8833108082136426', '0.1434526250083874', '0.7415648787718233');
var
  E: TGocciaEngine;
  R: TGocciaRunResult;
  K: Integer;
  Err: UnicodeString;
  Refused: Boolean;
begin
  for K := 0 to High(SEEDS) do
  begin
    E := ATemplate.NewEngine;
    try
      Refused := False;
      try
        if Odd(K) then E.DeterministicSeed := -1 else E.DeterministicSeed := 9007199254740992;
      except
        on EArgumentOutOfRangeException do Refused := True;
      end;
      if not Refused then Fail('a seed out of range was taken');
      E.DeterministicSeed := SEEDS[K];
      if not E.PrepareHost(Err) then Fail('PrepareHost: ' + string(Err));
      if ATemplate.Available and not E.Cloned then Fail('a seed made a template''s engine a built one');
      E.ResultForm := grfString;
      R := E.Run('/seed.js', 'String(Math.random());');
      if not R.Ok or (R.ResultText <> FIRST_DRAWS[K]) then
        Fail(Format('seed %d drew %s%s, want %s', [SEEDS[K], string(R.ResultText), R.ErrorMessage, string(FIRST_DRAWS[K])]));
    finally
      E.Free;
    end;
  end;
end;

var
  Settings: TGocciaHostSettings;
  Template: TGocciaEngineTemplate;
  Reuse: TReuseThread;
  Det: Boolean;
  Want, Got: string;
  Engines, Clones, BuiltEngines: Integer;
begin
  for Det := False to True do
  begin
    Want := RunCase(nil, Det, BuiltEngines, Clones);
    if Clones <> 0 then Fail('a run without a template was a clone');
    if Pos('ok True', Want) = 0 then Fail('the built run failed: ' + Want);
    if (Pos('grandchild', Want) = 0) or (Pos('child', Want) = 0) or (Pos('main', Want) = 0) then
      Fail('the built run printed no line of every level: ' + Want);
    if Det and (Pos('rand grandchild', Want) = 0) then Fail('the deterministic run printed no random values: ' + Want);
    { the settings a sandbox run's engine gets (Goccia.Sandbox.Host): timers hidden, the host's profile, a sandbox }
    Settings := DefaultHostSettings;
    Settings.ExposeTimers := False;
    Settings.Deterministic := Det;
    Settings.Sandbox := True;
    Template := TGocciaEngineTemplate.Create(Settings);
    try
      if EngineCloningSupported and not Template.Available then Fail('template refused: ' + string(Template.Reason));
      Got := RunCase(Template, Det, Engines, Clones);
      { Math.random differs from run to run unless the profile is deterministic; the line prints only a comparison }
      if Got <> Want then
        Fail(Format('deterministic %s: template runs printed'#10'%s'#10'built runs printed'#10'%s',
          [BoolToStr(Det, True), Got, Want]));
      if Engines <> BuiltEngines then Fail(Format('%d engines from the template, %d built', [Engines, BuiltEngines]));
      if Template.Available and (Clones <> Engines) then
        Fail(Format('deterministic %s: %d of %d engines were clones', [BoolToStr(Det, True), Clones, Engines]));
      WriteLn(Format('deterministic %s: %d runs, %d clones', [BoolToStr(Det, True), Engines, Clones]));
      if not Det then
      begin
        Reuse := TReuseThread.Create(True, 64 * 1024 * 1024);
        Reuse.Results := TStringList.Create;
        try
          Reuse.Template := Template;
          Reuse.Start;
          Reuse.WaitFor;
          if Reuse.Err <> '' then Fail('reused thread: ' + Reuse.Err);
          if Reuse.Results.Count <> 3 then Fail('reused thread ran ' + IntToStr(Reuse.Results.Count) + ' of 3');
          for Engines := 0 to Reuse.Results.Count - 1 do
            if Reuse.Results[Engines] <> '42 23' then
              Fail(Format('reused thread, engine %d: %s', [Engines + 1, Reuse.Results[Engines]]));
          if Template.Available and (Reuse.Clones <> 3) then
            Fail(Format('reused thread: %d of 3 engines were clones', [Reuse.Clones]));
          WriteLn(Format('reused thread: %d engines, %d clones, %s', [Reuse.Results.Count, Reuse.Clones,
            Reuse.Results.CommaText]));
        finally
          Reuse.Results.Free;
          Reuse.Free;
        end;
      end;
    finally
      Template.Free;
    end;
  end;
  Settings := DefaultHostSettings;
  Settings.Deterministic := True;
  Template := TGocciaEngineTemplate.Create(Settings);
  try
    CheckSeeds(Template);
  finally
    Template.Free;
  end;
  { the thread holds on to its last clone's arena until its next engine, or its end }
  RunThreadvarCleanups;
  if EngineCloneArenasHeld <> 0 then Fail(Format('%d arena(s) still held', [EngineCloneArenasHeld]));
  if Failures > 0 then
  begin
    WriteLn(Failures, ' failure(s)');
    Halt(1);
  end;
  WriteLn('Sandbox host templates: passed');
end.
