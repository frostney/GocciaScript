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

var
  Image: TEngineImage;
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
  if Failures > 0 then
  begin
    WriteLn(Failures, ' failure(s)');
    Halt(1);
  end;
  WriteLn('engine image test passed');
end.
