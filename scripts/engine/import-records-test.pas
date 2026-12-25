program ImportRecordsTest;

{ What an engine keeps of an import() goes once its promise has settled, or once a failed run dropped it, so a long-lived
  engine's memory follows the imports in flight (#3511). A native's data holds 24 bits, and more is refused. Prints
  "Import records: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.Modules,
  Goccia.VM;

const
  { more than the garbage a round leaves by chance, and far less than one small value kept for each import of the rounds }
  ALLOWED_GROWTH = 64 * 1024;

type
  TProvider = class
    function Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
  end;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ host:value is a module, host:bad one that throws, host:tla one that awaits, and host:later never comes }
function TProvider.Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  AAnswer.Kind := mpaSource;
  if ASpecifier = 'host:value' then AAnswer.Source := 'export const value = 1;'
  else if ASpecifier = 'host:bad' then AAnswer.Source := 'throw new Error("bad");'
  else if ASpecifier = 'host:tla' then AAnswer.Source := 'export const value = await Promise.resolve(2);'
  else AAnswer.Kind := mpaLater;
  Result := True;
end;

function LiveNow: Int64;
begin
  CollectMinor;
  CollectMajor;
  Result := HeapUsedBytes;
end;

function LiveNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
begin
  ARes := MkNumber(LiveNow);
  Result := True;
end;

procedure DefineGlobal(const AName: UnicodeString; AFunction: TNativeFn);
begin
  PushRoot(NewNativeFunction(AFunction, AName, 0));
  Check(InjectGlobalBinding(AName, RootAt(TempTop - 1)), 'define ' + AName);
  PopRoots(1);
end;

procedure CheckSettled(AEngine: TGocciaEngine);
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/settled.mjs',
    'const round = async () => {' +
    '  for (let i = 0; i < 1000; i++) {' +
    '    if ((await import("host:value")).value !== 1) throw new Error("wrong module");' +
    '    if ((await import("host:tla")).value !== 2) throw new Error("wrong module");' +
    '    if ((await import("host:bad").catch((e) => e.message)) !== "bad") throw new Error("wrong error");' +
    '  }' +
    '  const all = await Promise.all(Array.from({ length: 1000 }, (_, i) =>' +
    '    import(i % 2 ? "host:value" : "host:tla").then((m) => m.value === (i % 2 ? 1 : 2))));' +
    '  if (!all.every((ok) => ok)) throw new Error("an import settled with another module");' +
    '};' +
    'await round();' +
    'const before = live();' +
    'for (let i = 0; i < 5; i++) await round();' +
    'live() - before;');
  Check(R.Ok, 'settled imports: ' + R.ErrorMessage);
  Check(StrToInt64(string(R.ResultText)) < ALLOWED_GROWTH,
    '20,000 settled imports kept ' + R.ResultText + ' bytes');
end;

{ a run that throws drops its imports, those still queued as jobs (AAwait empty) and those waiting for a module,
  and none of their records stays }
procedure CheckDropped(AEngine: TGocciaEngine; const AAwait: UnicodeString);
var
  Source: UnicodeString;
  R: TGocciaRunResult;
  Before, Kept: Int64;
  I: Integer;
begin
  Source := 'for (let i = 0; i < 2000; i++) { import("host:value"); import("host:later"); }' + AAwait +
    'throw new Error("the run ends");';
  Before := 0;
  for I := 0 to 5 do
  begin
    R := AEngine.Run('/dropped.mjs', Source);
    Check(not R.Ok and (Pos('the run ends', string(R.ErrorMessage)) > 0), 'dropped imports: ' + R.ErrorMessage);
    Check(not AEngine.ImportsWaiting, 'an import waits after its run failed');
    if I = 0 then Before := LiveNow;
  end;
  Kept := LiveNow - Before;
  Check(Kept < ALLOWED_GROWTH, UnicodeString('20,000 dropped imports kept ' + IntToStr(Kept) + ' bytes'));
end;

function DataNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
begin
  ARes := MkNumber(NativeData);
  Result := True;
end;

procedure CheckNativeData(AEngine: TGocciaEngine);
var
  R: TGocciaRunResult;
  Refused: Boolean;
begin
  PushRoot(NewNativeFunctionData(DataNative, 'data', 0, MAX_NATIVE_DATA));
  Check(InjectGlobalBinding('data', RootAt(TempTop - 1)), 'define data');
  PopRoots(1);
  R := AEngine.Run('/data.js', 'data();');
  Check(R.Ok and (R.ResultText = '16777215'), 'the largest native data reads ' + R.ResultText + R.ErrorMessage);
  Refused := False;
  try
    NewNativeFunctionData(DataNative, 'data', 0, MAX_NATIVE_DATA + 1);
  except
    on E: EArgumentOutOfRangeException do Refused := Pos('16777216', E.Message) > 0;
  end;
  Check(Refused, 'a native took data that does not fit in 24 bits');
end;

var
  Engine: TGocciaEngine;
  Profile: TLangProfile;
  Provider: TProvider;
  ErrorText, Key: UnicodeString;
begin
  Provider := TProvider.Create;
  Engine := TGocciaEngine.Create;
  try
    Profile := Engine.Profile;
    Profile.ForLoop := True;
    Engine.Profile := Profile;
    Engine.ResultForm := grfString;
    Check(Engine.PrepareHost(ErrorText), ErrorText);
    for Key in ['host:value', 'host:bad', 'host:tla', 'host:later'] do
      Check(Engine.DefineModuleProvider(Key, Provider.Provide, ErrorText), ErrorText);
    DefineGlobal('live', LiveNative);
    CheckSettled(Engine);
    CheckDropped(Engine, '');
    CheckDropped(Engine, 'await import("host:tla");');
    CheckNativeData(Engine);
  finally
    Engine.Free;
    Provider.Free;
  end;
  WriteLn('Import records: passed');
end.
