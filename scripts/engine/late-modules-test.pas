program LateModulesTest;

{ Modules a host supplies later (ADR 0378, docs/late-modules.md): an entry whose static imports are not there yet
  waits, in steps and in a run, as a module, a Script and a bytecode file, and evaluates when they arrive. The host
  answers with TGocciaEngine.SupplyModule, also that a module cannot be had, and one callback supplies every name that
  nothing else knows (ModuleFallback), in its place among the other ways to find a module. What waits is pending work,
  one arrival serves everything that waits for it in the order it began to wait, and a failure, a limit and a stop
  request each end what they should and no more. Prints "Late modules: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.FileExtensions,
  Goccia.FileUtils,
  Goccia.HostAPI,
  Goccia.Modules.Resolver,
  Goccia.Promise,
  Goccia.VM,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

type
  TWakes = class(TThread)
  public
    WakeUp: IGocciaWakeHandle;
    procedure Execute; override;
  end;

  { a host's own resolver, which gives a name the address of a module that is no file }
  TMappingResolver = class(TGocciaModuleResolver)
  public
    function Resolve(const AModulePath, AImportingFilePath: string): string; override;
  end;

  THost = class;

  { host work that brings one module of Arrivals (name=source) each time the event loop waits }
  TArrivals = class(TGocciaEmbedderWork)
  public
    Host: THost;
    Arrivals: TStringList;
    { its next Pump resumes the waiting imports and then fails }
    Fails: Boolean;
    constructor Create(AHost: THost);
    destructor Destroy; override;
    function Mark: QWord; override;
    procedure DiscardFrom(AMark: QWord); override;
    function HasPending: Boolean; override;
    function Pump(ATimeoutMs: Cardinal): Boolean; override;
    procedure Discard; override;
  end;

  THost = class
  public
    Engine: TGocciaEngine;
    Lines: TStringList;
    { each module asked for, with < and the module that imports it when one does }
    Asked: string;
    { modules the callbacks have at once (name=source); one named in Early is supplied before the callback answers that
      it comes later }
    Ready, Early: TStringList;
    { the callbacks collect garbage }
    Collects: Boolean;
    { the callbacks know no module that is not in Ready, and keep no account of it }
    Refuses: Boolean;
    { a JavaScript manifest that the next callback loads }
    Manifest: UnicodeString;
    constructor Create(ABare: Boolean = False);
    destructor Destroy; override;
    procedure Console(const AMethod, ALine: UnicodeString);
    function Fallback(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    { the callback as a script's: the global function load answers with source text, or gives nothing and supplies the
      module from a promise callback }
    function Load(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Native(var AExports: TValue): Boolean;
    { the console's lines since the last look, and the modules asked for since then, with a space between them }
    function Printed: string;
    function TakeAsked: string;
    function Supply(const AName, ASource: UnicodeString): Boolean;
    function Fail(const AName, AErrorName, AMessage: UnicodeString): Boolean;
    function Unknown(const AName: UnicodeString): Boolean;
    function Step: TGocciaRunResult;
  end;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

procedure Expect(const AActual, AExpected, AWhat: string);
begin
  Check(AActual = AExpected, AWhat + ': expected "' + AExpected + '", got "' + AActual + '"');
end;

function Describe(const AResult: TGocciaRunResult): string;
begin
  Result := Format('ok=%s aborted=%d error="%s" at %s:%d:%d pending=%s due=%d waiting=%s', [BoolToStr(AResult.Ok, True),
    Ord(AResult.Aborted), string(AResult.ErrorMessage), string(AResult.ErrorFile), AResult.ErrorLine,
    AResult.ErrorColumn, BoolToStr(AResult.HasPending, True), AResult.NextDueMs, BoolToStr(AResult.Waiting, True)]);
end;

{ the step went well and leaves an entry that only the host can let go on }
procedure CheckWaits(const AResult: TGocciaRunResult; const AWhat: string);
begin
  Check(AResult.Ok and AResult.Waiting and AResult.HasPending and (AResult.NextDueMs = -1),
    AWhat + ' should wait for the host: ' + Describe(AResult));
end;

procedure CheckDone(const AResult: TGocciaRunResult; const AWhat: string);
begin
  Check(AResult.Ok and not AResult.HasPending and not AResult.Waiting and (AResult.NextDueMs = -1),
    AWhat + ' should leave nothing: ' + Describe(AResult));
end;

procedure CheckFailed(const AResult: TGocciaRunResult; const AMessage, AWhat: string);
begin
  Check(not AResult.Ok and (AResult.Aborted = gaNone) and (Pos(AMessage, string(AResult.ErrorMessage)) > 0),
    AWhat + ' should fail with ' + AMessage + ': ' + Describe(AResult));
end;

procedure CheckAt(const AResult: TGocciaRunResult; const AFile: string; ALine: Integer; const AWhat: string);
begin
  Check((string(AResult.ErrorFile) = AFile) and (AResult.ErrorLine = ALine), Format('%s should be located at %s:%d: %s',
    [AWhat, AFile, ALine, Describe(AResult)]));
end;

function SourceAnswer(const ASource: UnicodeString): TGocciaModuleProviderAnswer;
begin
  Result := Default(TGocciaModuleProviderAnswer);
  Result.Kind := mpaSource;
  Result.Source := ASource;
end;

procedure TWakes.Execute;
begin
  Sleep(50);
  WakeUp.Wake;
  WakeUp := nil;
end;

function TMappingResolver.Resolve(const AModulePath, AImportingFilePath: string): string;
begin
  if AModulePath = 'mapped-away' then Exit('app:mapped/away.js');
  if AModulePath = 'mapped-virtual' then Exit('app:virtual');
  Result := inherited Resolve(AModulePath, AImportingFilePath);
end;

constructor TArrivals.Create(AHost: THost);
begin
  inherited Create;
  Host := AHost;
  Arrivals := TStringList.Create;
  Host.Engine.SetHostWork(Self);
end;

destructor TArrivals.Destroy;
begin
  Host.Engine.SetHostWork(nil);
  Arrivals.Free;
  inherited Destroy;
end;

function TArrivals.Mark: QWord;
begin
  Result := 0;
end;

procedure TArrivals.DiscardFrom(AMark: QWord);
begin
end;

function TArrivals.HasPending: Boolean;
begin
  Result := Fails or (Arrivals.Count > 0);
end;

function TArrivals.Pump(ATimeoutMs: Cardinal): Boolean;
var Name, Source: string;
begin
  if Fails then
  begin
    Fails := False;
    Host.Engine.ResumeImports;
    Exit(ThrowTypeError('the pump fails'));
  end;
  Result := True;
  if (ATimeoutMs = 0) or (Arrivals.Count = 0) then Exit;
  Name := Arrivals.Names[0];
  Source := Arrivals.ValueFromIndex[0];
  Arrivals.Delete(0);
  Host.Supply(UnicodeString(Name), UnicodeString(Source));
end;

procedure TArrivals.Discard;
begin
  Arrivals.Clear;
end;

constructor THost.Create(ABare: Boolean);
var Err: UnicodeString; Profile: TLangProfile;
begin
  inherited Create;
  Lines := TStringList.Create;
  Ready := TStringList.Create;
  Early := TStringList.Create;
  Engine := TGocciaEngine.Create;
  Profile := Engine.Profile;
  Profile.WhileLoop := True;
  Profile.ShadowRealm := True;
  Engine.Profile := Profile;
  Engine.Bare := ABare;
  Engine.SourceKind := gskModule;
  Engine.ResultForm := grfString;
  Engine.OnConsole := Console;
  Engine.ModuleFallback := Fallback;
  Check(Engine.PrepareHost(Err), 'host setup: ' + string(Err));
end;

destructor THost.Destroy;
begin
  Engine.Free;
  Lines.Free;
  Ready.Free;
  Early.Free;
  inherited Destroy;
end;

procedure THost.Console(const AMethod, ALine: UnicodeString);
begin
  if ALine = 'raise' then raise Exception.Create('the console raises');
  if Copy(ALine, 1, 7) = 'supply ' then
  begin
    Check(Supply(Copy(ALine, 8, Pos('=', ALine) - 8), Copy(ALine, Pos('=', ALine) + 1, Length(ALine))), string(ALine));
    Exit;
  end;
  Lines.Add(string(ALine));
end;

function THost.Fallback(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var Path, Err: UnicodeString; Defined: Boolean;
begin
  if Refuses and (Ready.IndexOfName(string(ASpecifier)) < 0) then
  begin
    AAnswer.Kind := mpaUnknown;
    Exit(True);
  end;
  if Asked <> '' then Asked := Asked + ' ';
  Asked := Asked + string(ASpecifier);
  if AImporter <> '' then Asked := Asked + '<' + string(AImporter);
  if Collects then
  begin
    CollectMinor;
    CollectMajor;
  end;
  if Ready.IndexOfName(string(ASpecifier)) >= 0 then
    AAnswer := SourceAnswer(UnicodeString(Ready.Values[string(ASpecifier)]))
  else AAnswer.Kind := mpaLater;
  if Manifest <> '' then
  begin
    Path := Manifest;
    Manifest := '';
    Defined := Engine.DefineModuleManifestVirtualModules(Path, Err);
    Check(Defined, 'a manifest in a callback: ' + string(Err));
  end;
  if Early.IndexOfName(string(ASpecifier)) >= 0 then
    Check(Supply(ASpecifier, UnicodeString(Early.Values[string(ASpecifier)])), 'a module supplied while it is asked for');
  Result := True;
end;

function THost.Load(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var F, A, R: TValue;
begin
  if not GetV(GlobalObj, AtomOf('load'), F) then Exit(False);
  PushRoot(F);
  A := StrFromUnicode(ASpecifier);
  Result := CallValue(RootAt(TempTop - 1), VUndefined, @A, 1, R);
  PopRoots(1);
  if not Result then Exit;
  if IsString(R) then AAnswer := SourceAnswer(StrToUnicode(StrOf(R))) else AAnswer.Kind := mpaLater;
end;

function THost.Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  Result := Fallback(ASpecifier, 'the provider', AAnswer);
end;

function THost.Native(var AExports: TValue): Boolean;
begin
  AExports := MkPtr(NewArray(0, 2));
  PushRoot(AExports);
  ArrayPush(ObjOf(RootAt(TempTop - 1)), StrFromUnicode('from'));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), StrFromUnicode('native'));
  AExports := RootAt(TempTop - 1);
  PopRoots(1);
  Result := True;
end;

function THost.Printed: string;
var I: Integer;
begin
  Result := '';
  for I := 0 to Lines.Count - 1 do
  begin
    if I > 0 then Result := Result + ' ';
    Result := Result + Lines[I];
  end;
  Lines.Clear;
end;

function THost.TakeAsked: string;
begin
  Result := Asked;
  Asked := '';
end;

function THost.Supply(const AName, ASource: UnicodeString): Boolean;
begin
  Result := Engine.SupplyModule(AName, SourceAnswer(ASource));
end;

function THost.Fail(const AName, AErrorName, AMessage: UnicodeString): Boolean;
var Answer: TGocciaModuleProviderAnswer;
begin
  Answer := Default(TGocciaModuleProviderAnswer);
  Answer.Kind := mpaFailed;
  Answer.ErrorName := AErrorName;
  Answer.ErrorMessage := AMessage;
  Result := Engine.SupplyModule(AName, Answer);
end;

function THost.Unknown(const AName: UnicodeString): Boolean;
var Answer: TGocciaModuleProviderAnswer;
begin
  Answer := Default(TGocciaModuleProviderAnswer);
  Answer.Kind := mpaUnknown;
  Result := Engine.SupplyModule(AName, Answer);
end;

{ RunPending(0), which must not wait }
function THost.Step: TGocciaRunResult;
begin
  Result := Engine.RunPending(0);
end;

{ an entry started in steps: a module, whose graph is asked for as far as it is known, a Script and a bytecode file }
procedure CheckStart(Host: THost);
var R: TGocciaRunResult; Bytes: TBytes; Code: RawByteString; Engine: TGocciaEngine; Err: TGocciaRunResult;
  Answer: TGocciaModuleProviderAnswer;
begin
  Engine := Host.Engine;
  CheckWaits(Engine.Start('/main.mjs', 'import { a } from "app:a"; import { b } from "app:b"; console.log("main", a + b);'),
    'a module whose imports come later');
  Expect(Host.TakeAsked, 'app:a</main.mjs app:b</main.mjs', 'both imports asked for at once, for the module');
  Check(Engine.ImportsWaiting, 'ImportsWaiting does not see the entry');
  CheckWaits(Host.Step, 'a step before anything arrived');
  Expect(Host.TakeAsked, '', 'nothing is asked for twice');

  Check(Host.Supply('app:a', 'import { c } from "./sub/c.js"; console.log("a"); export const a = c;'), 'app:a is waited for');
  Check(not Host.Supply('app:a', ''), 'a second answer was taken');
  Check(not Host.Supply('app:never-asked', ''), 'an answer that nobody asked for was taken');
  CheckWaits(Host.Step, 'a module whose other imports are missing');
  Expect(Host.TakeAsked, 'app:sub/c.js<app:a', 'the import of the module that arrived');
  Expect(Host.Printed, '', 'nothing runs before the graph is there');
  Check(Host.Supply('app:sub/c.js', 'console.log("c"); export const c = 40;'), 'app:sub/c.js is waited for');
  Check(Host.Supply('app:b', 'console.log("b"); export const b = 2;'), 'app:b is waited for');
  R := Engine.Start('/between.mjs', 'console.log("between");');
  Check(R.Ok and R.Waiting and (R.NextDueMs = 0), 'arrived modules are ready work: ' + Describe(R));
  CheckDone(Host.Step, 'the last modules');
  Expect(Host.Printed, 'between c a b main 42', 'the graph evaluates in its usual order');
  Check(not Host.Supply('app:b', '') and not Engine.ImportsWaiting, 'a module is still waited for');

  { a Script's imports, with a top-level await in the module that comes }
  Engine.SourceKind := gskScript;
  CheckWaits(Engine.Start('/script.js', 'import { late } from "app:late"; console.log("script", late);'), 'a Script');
  Host.Supply('app:late', 'await null; export const late = 7;');
  CheckDone(Host.Step, 'the Script''s import');
  Expect(Host.Printed, 'script 7', 'the Script runs with its imports');
  Expect(Host.TakeAsked, 'app:late</script.js', 'asked for by the Script');
  CheckDone(Engine.Start('/uses.js', 'console.log(late);'), 'the Script''s binding');
  Expect(Host.Printed, '7', 'an import of a Script is a global binding');

  { a bytecode file, and a module that comes as one }
  Engine.SourceKind := gskModule;
  Check(Engine.CompileArtifact('/packed.mjs', 'import { x } from "app:packed-too"; console.log("packed", x);', Bytes, Err),
    'compile: ' + string(Err.ErrorMessage));
  SetString(Code, PAnsiChar(@Bytes[0]), Length(Bytes));
  CheckWaits(Engine.StartArtifact('/packed.gbc', Code), 'a bytecode file');
  Host.TakeAsked;
  Check(Engine.CompileArtifact('app:packed-too', 'export const x = "too";', Bytes, Err), 'compile a module');
  Answer := Default(TGocciaModuleProviderAnswer);
  Answer.Kind := mpaBytecode;
  Answer.Bytecode := Bytes;
  Check(Engine.SupplyModule('app:packed-too', Answer), 'app:packed-too is waited for');
  { the engine keeps an array of its own }
  FillChar(Bytes[0], Length(Bytes), 0);
  CheckDone(Host.Step, 'the bytecode module');
  Expect(Host.Printed, 'packed too', 'bytecode that imports bytecode');
end;

{ Run waits as long as something is left that could supply what its entry lacks, and says what is missing when nothing is }
procedure CheckRun(Host: THost);
var R: TGocciaRunResult; Work: TArrivals; Engine: TGocciaEngine; Bytes: TBytes; Code: RawByteString; I: Integer;
begin
  Engine := Host.Engine;
  Work := TArrivals.Create(Host);
  try
    for I := 1 to 3 do
    begin
      Work.Arrivals.Add('app:one=import { two } from "app:two"; export const one = two - 1;');
      Work.Arrivals.Add('app:two=console.log("two"); export const two = 2;');
      case I of
        1: R := Engine.Run('/run.mjs', 'import { one } from "app:one"; import { two } from "app:two"; one + ":" + two;');
        2:
          begin
            Engine.SourceKind := gskScript;
            R := Engine.Run('/run.js', 'import { three } from "app:three"; three + 1;');
            Engine.SourceKind := gskModule;
          end;
        3:
          begin
            Check(Engine.CompileArtifact('/run-packed.mjs', 'import { four } from "app:four"; four + 1;', Bytes, R),
              'compile: ' + string(R.ErrorMessage));
            SetString(Code, PAnsiChar(@Bytes[0]), Length(Bytes));
            Work.Arrivals.Add('app:four=export const four = 4;');
            R := Engine.RunArtifact('/run-packed.gbc', Code);
          end;
      end;
      Expect(string(R.ResultText), Trim(Copy('1:2  4    5    ', I * 5 - 4, 5)), 'run ' + IntToStr(I) + ' (' + Describe(R) + ')');
      Check(not Engine.ImportsWaiting, 'a run that ended still waits');
      Work.Arrivals.Clear;
      if I = 1 then Work.Arrivals.Add('app:three=export const three = 3;');
    end;
    Expect(Host.Printed, 'two', 'a module runs once');

    { nothing is left that could supply it: the import declaration that names it, in the module that has it }
    R := Engine.Run('/alone.mjs', '1;'#10'import "app:alone";');
    CheckFailed(R, 'The module ''app:alone'' never came, and nothing is left that could supply it', 'a run on its own');
    CheckAt(R, '/alone.mjs', 2, 'a run on its own');
    Host.Ready.Values['app:has-another'] := '1; import "app:another";';
    R := Engine.Run('/another.mjs', 'import "app:has-another";');
    CheckFailed(R, '''app:another'' never came', 'a module of the graph');
    CheckAt(R, 'app:has-another', 1, 'a module of the graph');
    Check(not Host.Supply('app:alone', '') and not Engine.ImportsWaiting, 'a failed run left its wait');
    Engine.SourceKind := gskScript;
    R := Engine.Run('/alone.js', #10#10'import { x } from "app:alone";');
    Engine.SourceKind := gskModule;
    CheckFailed(R, '''app:alone'' never came', 'a Script on its own');
    CheckAt(R, '/alone.js', 3, 'a Script on its own');
    { an async wait of an earlier step is left, and what follows it supplies the module }
    Check(Engine.Start('/waits.mjs', 'Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 20).value' +
      '.then(() => console.log("supply app:waited=export const v = 9;"));').Ok, 'an async wait');
    R := Engine.Run('/after-wait.mjs', 'import { v } from "app:waited"; v;');
    Expect(string(R.ResultText), '9', 'a run whose async wait supplies it: ' + Describe(R));

    { the entry of an earlier step waits on through a run, which does not wait for it }
    Host.TakeAsked;
    CheckWaits(Engine.Start('/earlier.mjs', 'import { v } from "app:earlier"; console.log("earlier", v);'), 'a step');
    R := Engine.Run('/later.mjs', '"later";');
    Check(R.Ok and (R.ResultText = 'later') and Engine.ImportsWaiting, 'a run beside a waiting step: ' + Describe(R));
    Work.Arrivals.Add('app:earlier=export const v = 1;');
    R := Engine.Run('/brings.mjs', '"brings";');
    Check(R.Ok, 'a run whose work supplies the step''s module: ' + Describe(R));
    Expect(Host.Printed, 'earlier 1', 'a run lets an earlier step go on');
  finally
    Work.Free;
  end;
end;

{ what the host says of a module that does not come is what the imports get, and only theirs }
procedure CheckFailures(Host: THost);
var R: TGocciaRunResult; Engine: TGocciaEngine;
begin
  Engine := Host.Engine;
  CheckWaits(Engine.Start('/bad.mjs', #10'import "app:bad";'), 'the entry that will fail');
  CheckWaits(Engine.Start('/good.mjs', 'import { v } from "app:good"; console.log("good", v);'), 'the one that will not');
  CheckWaits(Engine.Start('/catches.mjs', 'try { await import("app:bad"); } catch (e) {' +
    ' console.log(e instanceof RangeError, e.name, e.message); }'), 'an import() of the same module');
  Expect(Host.TakeAsked, 'app:bad</bad.mjs app:good</good.mjs', 'three entries, two modules');
  Check(Host.Fail('app:bad', 'RangeError', 'the server is too far away'), 'app:bad is waited for');
  R := Host.Step;
  CheckFailed(R, 'the server is too far away', 'the entry');
  CheckAt(R, '/bad.mjs', 2, 'the entry');
  Check(R.Waiting and R.HasPending, 'the other entries wait on: ' + Describe(R));
  Expect(Host.Printed, 'true RangeError the server is too far away', 'the import() gets the host''s error');
  CheckWaits(Host.Step, 'the last entry');
  Host.Supply('app:good', 'export const v = "yes";');
  CheckDone(Host.Step, 'the last entry');
  Expect(Host.Printed, 'good yes', 'the other entry');

  { there is no such module; an unknown error name; no message }
  CheckWaits(Engine.Start('/three.mjs', 'const m = (n) => import(n).catch((e) => console.log(e.name + ":", e.message));' +
    'await m("app:none"); await m("app:odd"); await m("app:silent"); await m("app:odd");'), 'three failures');
  Check(Host.Unknown('app:none'), 'app:none is waited for');
  Host.Step;
  Expect(Host.Printed, 'TypeError: Cannot find module ''app:none''', 'a module that does not exist');
  Check(Host.Fail('app:odd', 'NetworkError', 'offline'), 'app:odd is waited for');
  Host.Step;
  Expect(Host.Printed, 'Error: offline', 'an error name the language does not have');
  Check(Host.Fail('app:silent', '', ''), 'app:silent is waited for');
  Host.Step;
  Expect(Host.Printed, 'Error: The module app:silent could not be loaded', 'a failure without a message');
  Host.TakeAsked;
  Check(Host.Supply('app:odd', ''), 'a module that failed is asked for again by a later import');
  CheckDone(Host.Step, 'the second try');

  { a module of a graph fails while another is on its way: the graph fails at once, and the other import goes on }
  Host.Ready.Values['app:half'] := 'import "app:slow"; import "app:fails";';
  CheckWaits(Engine.Start('/half.mjs', 'import "app:half";'), 'half a graph');
  CheckWaits(Engine.Start('/slow.mjs', 'import "app:slow"; console.log("slow is there");'), 'the slow module');
  Host.Fail('app:fails', 'TypeError', 'no');
  R := Host.Step;
  CheckFailed(R, 'no', 'half a graph');
  Check(R.Waiting, 'the slow module is still waited for');
  Check(Host.Supply('app:slow', 'console.log("slow");'), 'app:slow is waited for');
  CheckDone(Host.Step, 'the slow module');
  Expect(Host.Printed, 'slow slow is there', 'the slow module');

  { source that does not compile, an error at link, a module that throws }
  Engine.Start('/syntax.mjs', 'import "app:syntax";');
  Host.Supply('app:syntax', 'export const = 1;');
  R := Host.Step;
  Check(not R.Ok and (R.ErrorName = 'SyntaxError') and not R.Waiting, 'a syntax error: ' + Describe(R));
  Engine.Start('/link.mjs', 'import { missing } from "app:link";');
  Host.Supply('app:link', '');
  R := Host.Step;
  CheckFailed(R, 'has no export named "missing"', 'a missing export');
  Check(not R.Waiting, 'the entry failed');
  Engine.Start('/throws.mjs', 'import "app:throws"; console.log("not here");');
  Host.Supply('app:throws', #10'throw new Error("at once");');
  R := Host.Step;
  CheckFailed(R, 'at once', 'a module that throws');
  CheckAt(R, 'app:throws', 2, 'a module that throws');
  CheckDone(Host.Step, 'after the failures');
  Expect(Host.Printed, '', 'nothing of a graph that failed runs');
end;

{ SupplyModule and ResumeImports beside each other }
procedure CheckBoth(Host: THost);
var Engine: TGocciaEngine; R: TGocciaRunResult; Work: TArrivals;
begin
  Engine := Host.Engine;
  { an answer that ResumeImports hands on is spent: a module that failed is asked for again }
  CheckWaits(Engine.Start('/slow.mjs', 'import "app:slow"; import("app:fails").catch((e) => console.log(e.message));'), 'slow');
  CheckWaits(Engine.Start('/tries.mjs', 'import("app:fails").catch((e) => console.log(e.message));'), 'tries');
  Host.TakeAsked;
  Check(Host.Fail('app:fails', '', 'not now'), 'app:fails is waited for');
  Engine.ResumeImports;
  CheckWaits(Host.Step, 'the slow module still waits');
  Expect(Host.Printed + '|' + Host.TakeAsked, 'not now|app:slow</slow.mjs', 'the failure is handed on, the other asked for');
  CheckWaits(Engine.Start('/retries.mjs', 'import("app:fails").catch((e) => console.log(e.message));'), 'retries');
  Expect(Host.TakeAsked, 'app:fails</retries.mjs', 'a module that failed is asked for again');
  { and so is a failure that came between ResumeImports and the step }
  Engine.ResumeImports;
  Check(Host.Fail('app:fails', '', 'not yet'), 'a failure after ResumeImports');
  CheckWaits(Host.Step, 'the slow module waits on');
  Expect(Host.Printed + '|' + Host.TakeAsked, 'not yet|app:slow</slow.mjs', 'a failure after ResumeImports');
  CheckWaits(Engine.Start('/retries-too.mjs', 'import("app:fails").then(() => console.log("now"));'), 'retries');
  Expect(Host.TakeAsked, 'app:fails</retries-too.mjs', 'it is asked for again as well');
  { an answer between ResumeImports and the step that asks is taken, and nobody is asked }
  Engine.ResumeImports;
  Check(Host.Supply('app:fails', '') and Host.Supply('app:slow', ''), 'an answer after ResumeImports');
  R := Host.Step;
  Check(R.Ok and (Host.TakeAsked = ''), 'an answer after ResumeImports: ' + Describe(R));
  if R.HasPending then R := Host.Step;
  Expect(Host.Printed, 'now', 'an answer after ResumeImports');
  Host.TakeAsked;

  { host work that resumes the imports and then fails undoes that attempt: the next step makes it, with the answer that
    came before, and asks for what has none }
  Work := TArrivals.Create(Host);
  try
    CheckWaits(Engine.Start('/pumped.mjs', 'import { v } from "app:pumped"; import "app:asked"; console.log(v);'), 'pumped');
    Host.TakeAsked;
    Check(Host.Supply('app:pumped', 'export const v = "pumped";'), 'app:pumped is waited for');
    Work.Fails := True;
    R := Host.Step;
    CheckFailed(R, 'the pump fails', 'a pump');
    Check(R.Waiting and (R.NextDueMs = 0), 'the entry goes on in the next step: ' + Describe(R));
    Expect(Host.TakeAsked, '', 'the attempt was undone');
    Host.Ready.Values['app:asked'] := 'console.log("asked");';
    CheckDone(Host.Step, 'the step after the pump that failed');
    Expect(Host.Printed + '|' + Host.TakeAsked, 'asked pumped|app:asked</pumped.mjs', 'the step after the pump that failed');
  finally
    Work.Free;
  end;
end;

{ a script can make up any number of names: one that gets no module leaves nothing behind that it would not leave in an
  engine without a callback }
procedure CheckMemory(Host: THost);
var Engine: TGocciaEngine; Before, Kept, Usual: Int64;

  { what COUNT imports of new names keep, in the engine and beside it }
  function Keeps(const APrefix, AOptions: string): Int64;
  const
    COUNT = 200;
  var Start: Int64;
  begin
    CheckDone(Engine.Start(UnicodeString('/first-' + APrefix + '.mjs'), UnicodeString(Format('tries(5, "first-%s", %s);',
      [APrefix, AOptions]))), APrefix);
    CollectMinor;
    CollectMajor;
    Start := Int64(GetFPCHeapStatus.CurrHeapUsed) + HeapNativeBytes;
    CheckDone(Engine.Start(UnicodeString('/tries-' + APrefix + '.mjs'), UnicodeString(Format('tries(%d, "%s", %s);',
      [COUNT, APrefix, AOptions]))), APrefix);
    Expect(Host.Printed, '5 ' + IntToStr(COUNT), APrefix);
    CollectMinor;
    CollectMajor;
    Result := Int64(GetFPCHeapStatus.CurrHeapUsed) + HeapNativeBytes - Start;
  end;

begin
  Engine := Host.Engine;
  CheckDone(Engine.Start('/tries.mjs', 'const big = "x".repeat(50000); globalThis.tries = async (n, prefix, options) => {' +
    ' let refused = 0; let i = 0; while (i < n) {' +
    ' try { await import(prefix + i + big, options); } catch (e) { if (!(e instanceof RangeError)) refused += 1; } i += 1; }' +
    ' console.log(refused); };'), 'tries');
  Engine.ModuleFallback := nil;
  Usual := Keeps('without', 'undefined');
  Engine.ModuleFallback := Host.Fallback;
  Host.Refuses := True;
  Kept := Keeps('app:plain', 'undefined');
  Check(Kept < Usual + 2 * 1024 * 1024, Format('names without a module keep %d bytes, %d without a callback', [Kept, Usual]));
  Kept := Keeps('app:typed', '{ with: { type: "json" } }');
  Check(Kept < Usual + 2 * 1024 * 1024, Format('names of typed imports keep %d bytes, %d without a callback', [Kept, Usual]));
  { while imports wait for them the names count as the engine's memory }
  Host.Refuses := False;
  Before := HeapNativeBytes - HeapPermanentBytes;
  Check(Engine.Start('/waiting.mjs', 'let i = 0; while (i < 20) { tries(1, "app:waiting" + i); i += 1; }').Ok, 'names that wait');
  Kept := HeapNativeBytes - HeapPermanentBytes - Before;
  Check(Kept > 20 * 100000, Format('names that wait count %d bytes', [Kept]));
  Engine.MaxInstructions := 100000;
  Engine.Start('/spins.mjs', 'while (true);');
  Engine.MaxInstructions := 0;
  Kept := HeapNativeBytes - HeapPermanentBytes - Before;
  Check(Kept < 1000000, Format('names whose wait was dropped count %d bytes', [Kept]));
  Host.TakeAsked;
end;

{ a module that sets the engine up may be the callback's, which has to have it at once }
procedure CheckEnvironment(Host: THost);
const
  SOURCE = 'export const epochNanoseconds = () => 5000000n; export const monotonicNanoseconds = () => 0n;' +
    'export const timeZoneIdentifier = () => "UTC"; export const random = () => 0.5;';
var R: TGocciaRunResult; Dir: string; F: TStringList;
begin
  Dir := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-late-environment-'));
  F := TStringList.Create;
  try
    F.Text := 'export * from "app:environment";';
    F.SaveToFile(Dir + 'environment.mjs');
    Host.Engine.HostEnvironment := UnicodeString(Dir + 'environment.mjs');
    R := Host.Engine.Start('/main.mjs', 'console.log(Date.now());');
    CheckFailed(R, '''app:environment'' comes later, and nothing can wait for it here', 'a host environment');
    Host.Ready.Values['app:environment'] := SOURCE;
    CheckDone(Host.Engine.Start('/main2.mjs', 'console.log(Date.now());'), 'a host environment the callback has');
    Expect(Host.Printed, '5', 'a host environment the callback has');
  finally
    F.Free;
    RemoveTempTree(Dir);
  end;
end;

{ one arrival and everything that waits for it }
procedure CheckShared(Host: THost);
var R: TGocciaRunResult; Engine: TGocciaEngine; I: Integer;
begin
  Engine := Host.Engine;
  { a cycle through two late modules, a shared one, and what waits in the order it began to wait }
  CheckWaits(Engine.Start('/first.mjs', 'import "app:left"; console.log("first");'), 'first');
  CheckWaits(Engine.Start('/second.mjs', 'import("app:right").then(() => console.log("import()"));'), 'second');
  CheckWaits(Engine.Start('/third.mjs', 'import "app:shared"; import "app:left"; console.log("third");'), 'third');
  Expect(Host.TakeAsked, 'app:left</first.mjs app:right</second.mjs app:shared</third.mjs', 'each asked for once');
  Host.Supply('app:left', 'import "app:right"; import "app:shared"; console.log("left");');
  Check(Host.Step.Ok, 'left');
  Host.Supply('app:right', 'import "app:left"; import "app:shared"; console.log("right");');
  Check(Host.Step.Ok, 'right');
  Expect(Host.TakeAsked + '|' + Host.Printed, '|', 'the shared module is on its way');
  Host.Supply('app:shared', 'console.log("shared");');
  CheckDone(Host.Step, 'shared');
  Expect(Host.Printed, 'shared right left first third import()', 'each module once, the entries in their order');

  { import defer: loaded with the graph, evaluated when it is used }
  CheckWaits(Engine.Start('/defer.mjs', 'import defer * as lazy from "app:lazy"; console.log("before"); console.log(lazy.v);'),
    'import defer');
  Host.Supply('app:lazy', 'console.log("lazy"); export const v = "used";');
  CheckDone(Host.Step, 'import defer');
  Expect(Host.Printed, 'before lazy used', 'a deferred module evaluates when it is used');

  { a realm of its own has a module of its own from the same arrival }
  CheckWaits(Engine.Start('/realms.mjs', 'import { v } from "app:realms"; console.log(v);' +
    'const r = new ShadowRealm();'), 'two realms');
  R := Engine.Start('/realm.mjs', 'new ShadowRealm().importValue("app:realms", "v").then((v) => console.log("realm", v));');
  Check(R.Ok and R.HasPending, 'importValue: ' + Describe(R));
  Host.TakeAsked;
  Host.Supply('app:realms', 'export const v = "both";');
  CheckDone(Host.Step, 'two realms');
  Expect(Host.Printed + '|' + Host.TakeAsked, 'both realm both|', 'one arrival serves both realms');

  { supplied before the callback answered; the answer of an import that no step ran yet }
  Host.Early.Values['app:early'] := 'export const v = "early";';
  R := Engine.Start('/early.mjs', 'import { v } from "app:early"; console.log(v);');
  Check(R.Ok, 'supplied from inside the callback: ' + Describe(R));
  if R.HasPending then R := Host.Step;
  CheckDone(R, 'supplied from inside the callback');
  Expect(Host.Printed, 'early', 'supplied from inside the callback');

  { ResumeImports asks again for what is missing }
  CheckWaits(Engine.Start('/again.mjs', 'import { v } from "app:again"; console.log(v);'), 'again');
  Host.TakeAsked;
  Engine.ResumeImports;
  CheckWaits(Host.Step, 'asked again');
  Expect(Host.TakeAsked, 'app:again</again.mjs', 'asked again');
  Host.Ready.Values['app:again'] := 'export const v = "again";';
  Engine.ResumeImports;
  CheckDone(Host.Step, 'the callback has it now');
  Expect(Host.Printed, 'again', 'the callback has it now');
  Host.TakeAsked;

  { many at once }
  for I := 1 to 50 do Engine.Start('/many' + IntToStr(I) + '.mjs', UnicodeString(Format(
    'import "app:many%d"; import "app:many"; if (%d === 50) console.log("many");', [I, I])));
  Host.Supply('app:many', '');
  for I := 50 downto 1 do Check(Host.Supply(UnicodeString('app:many' + IntToStr(I)), ''), 'many');
  CheckDone(Host.Step, 'many');
  Expect(Host.Printed, 'many', 'many');
  Host.TakeAsked;
end;

{ what a limit, a stop request and an exception of the host's do to an entry that waits }
procedure CheckStops(Host: THost);
var R: TGocciaRunResult; Engine: TGocciaEngine; Thread: TWakes; Raised: Boolean; I: Integer;
begin
  Engine := Host.Engine;
  for I := 1 to 3 do
  begin
    CheckWaits(Engine.Start('/waits' + IntToStr(I) + '.mjs', 'import "app:dropped"; console.log("no");'), 'waits');
    case I of
      1: Engine.MaxInstructions := 100000;
      2: Engine.TimeoutMs := 50;
      3: Engine.MaxMemory := Engine.Memory.LiveBytes + 4 * 1024 * 1024;
    end;
    { a refused allocation is an error the script can catch, and one that goes on after it is ended }
    if I < 3 then R := Engine.Start('/spins' + IntToStr(I) + '.mjs', 'while (true);')
    else R := Engine.Start('/fills.mjs', 'const a = []; while (true) try { a.push(new Array(999).fill(0)); } catch {}');
    Check(not R.Ok and (R.Aborted <> gaNone) and not R.Waiting and not R.HasPending, 'a limit: ' + Describe(R));
    Engine.MaxInstructions := 0;
    Engine.TimeoutMs := 0;
    Engine.MaxMemory := 0;
    Check(not Host.Supply('app:dropped', '') and not Engine.ImportsWaiting, 'a limit drops what waits');
    CheckDone(Host.Step, 'after a limit');
    Host.TakeAsked;
    { the same entry waits again when it is started again }
    CheckWaits(Engine.Start('/waits' + IntToStr(I) + '.mjs', 'import "app:dropped"; console.log("no");'), 'again');
    Expect(Host.TakeAsked, 'app:dropped</waits' + IntToStr(I) + '.mjs', 'asked for again');
    Check(Host.Unknown('app:dropped'), 'app:dropped is waited for');
    CheckFailed(Host.Step, 'Cannot find module ''app:dropped''', 'again');
  end;

  { the time an entry waits is not on its limit, and a wake ends the wait }
  Engine.TimeoutMs := 20;
  CheckWaits(Engine.Start('/patient.mjs', 'import "app:patient"; console.log("patient");'), 'patient');
  Thread := TWakes.Create(True);
  Thread.WakeUp := Engine.WakeHandle;
  Thread.Start;
  CheckWaits(Engine.RunPending(-1), 'a wait that a wake ends');
  Thread.WaitFor;
  Thread.Free;
  Engine.TimeoutMs := 0;
  Host.Supply('app:patient', '');
  CheckDone(Engine.RunPending(-1), 'patient');
  Expect(Host.Printed, 'patient', 'patient');

  { an exception of the host's ends the entry it passes, whether the import was the entry's or its module's }
  for I := 1 to 2 do
  begin
    Engine.Start('/raises' + IntToStr(I) + '.mjs', UnicodeString(Format('import "app:raises%d"; %s console.log("raise");',
      [I, Copy('           await null;', I * 11 - 10, 11)])));
    Engine.Start('/other' + IntToStr(I) + '.mjs', UnicodeString(Format('import "app:raises%d"; import "app:other%0:d";' +
      'console.log("other");', [I])));
    Host.Supply(UnicodeString('app:raises' + IntToStr(I)), '');
    Raised := False;
    try
      Host.Step;
    except
      on E: Exception do Raised := E.Message = 'the console raises';
    end;
    Check(Raised, 'the exception reaches the host');
    CheckWaits(Host.Step, 'the other entry');
    Host.Supply(UnicodeString('app:other' + IntToStr(I)), '');
    CheckDone(Host.Step, 'the entry the exception ended is gone, and the other one');
    Expect(Host.Printed, 'other', 'the other entry');
  end;
  Host.TakeAsked;
end;

{ a callback that runs the script's own loader: what it throws is what the import gets, a limit and an exception of the
  host's end it for good, and a promise callback may supply the module }
procedure CheckScriptLoader(Host: THost);
var R: TGocciaRunResult; Engine: TGocciaEngine; Raised: Boolean; I: Integer;
begin
  Engine := Host.Engine;
  Engine.ModuleFallback := Host.Load;
  CheckDone(Engine.Start('/loader.mjs', 'globalThis.mark = { message: "mine" }; globalThis.spins = true;'#10 +
    'globalThis.load = (name) => {'#10 +
    '  if (name === "app:throws") throw mark;'#10 +
    '  if (name === "app:now") return "export const v = 1;";'#10 +
    '  if (name.startsWith("app:spins")) while (spins);'#10 +
    '  if (name.startsWith("app:raises") && spins) console.log("raise");'#10 +
    '  const supply = () => console.log("supply " + name + "=export const v = 2;");'#10 +
    '  if (name.startsWith("app:timer")) setTimeout(supply, 0); else Promise.resolve().then(() => null).then(supply);'#10 +
    '};'), 'the loader');

  CheckDone(Engine.Start('/thrown.mjs', 'await import("app:throws").catch((e) => console.log(e === mark));' +
    'console.log((await import("app:now")).v);'), 'an error the loader threw');
  Expect(Host.Printed, 'true 1', 'the import gets the value the loader threw');
  R := Engine.Start('/thrown-static.mjs', 'import "app:throws"; console.log("no");');
  Check(not R.Ok and (R.Aborted = gaNone) and not R.Waiting and not R.HasPending, 'a static import: ' + Describe(R));

  { the promise callbacks of the entry's own step supply it }
  R := Engine.Start('/promised.mjs', 'import { v } from "app:promised"; console.log("promised", v);');
  Check(R.Ok and R.Waiting and R.HasPending and (R.NextDueMs = 0), 'supplied by a promise callback: ' + Describe(R));
  CheckDone(Host.Step, 'supplied by a promise callback');
  Expect(Host.Printed, 'promised 2', 'supplied by a promise callback');
  { and those of a run }
  R := Engine.Run('/promised-run.mjs', 'import { v } from "app:promised-run"; import { v as w } from "app:timer"; v + w;');
  Expect(string(R.ResultText), '4', 'a run whose own callbacks supply it: ' + Describe(R));

  for I := 1 to 2 do
  begin
    { a limit goes past every catch, whether an import() or the entry asks }
    Engine.MaxInstructions := 200000;
    if I = 1 then R := Engine.Start('/spins.mjs', 'try { await import("app:spins"); } catch { } console.log("caught");')
    else R := Engine.Start('/spins-static.mjs', 'import "app:spins2"; console.log("no");');
    Engine.MaxInstructions := 0;
    Check(not R.Ok and (R.Aborted = gaInstructionLimit) and not R.HasPending and not R.Waiting,
      'a limit in the loader: ' + Describe(R));
    Raised := False;
    try
      if I = 1 then Engine.Start('/raises.mjs', 'try { await import("app:raises"); } catch { } console.log("caught");')
      else Engine.Start('/raises-static.mjs', 'import "app:raises2"; console.log("no");');
    except
      on E: Exception do Raised := E.Message = 'the console raises';
    end;
    Check(Raised, 'the exception reaches the host through the loader');
    R := Host.Step;
    Check(R.Ok and not R.Waiting, 'after the exception: ' + Describe(R));
    Expect(Host.Printed, '', 'nothing goes on after a limit or an exception');
  end;

  { the same modules load once their loader answers }
  CheckDone(Engine.Start('/calm.mjs', 'spins = false;'), 'the loader calms down');
  R := Engine.Run('/loads.mjs', 'import * as a from "app:spins"; import * as b from "app:spins2";' +
    'import * as c from "app:raises"; import * as d from "app:raises2"; a.v + b.v + c.v + d.v;');
  Expect(string(R.ResultText), '8', 'the loader is asked again: ' + Describe(R));
end;

{ which names are the callback's, and which are not }
procedure CheckNames(Host: THost);
var R: TGocciaRunResult; Engine: TGocciaEngine; Resolver: TGocciaModuleResolver; Err: UnicodeString; Dir: string;
  Count: Integer; Done: Boolean;

  procedure Write(const AName, AText: string);
  var F: TStringList;
  begin
    F := TStringList.Create;
    try
      F.Text := AText;
      F.SaveToFile(Dir + AName);
    finally
      F.Free;
    end;
  end;

  { AModule asks for ANames, and the console says APrinted }
  procedure Names(const AModule: string; const ANames, APrinted: string);
  begin
    Inc(Count);
    R := Engine.Start(Dir + 'entry' + IntToStr(Count) + '.mjs', UnicodeString(AModule));
    if R.HasPending then R := Host.Step;
    Expect(StringReplace(Host.TakeAsked, Dir + 'entry' + IntToStr(Count) + '.mjs', 'entry', [rfReplaceAll]), ANames,
      AModule + ' asks (' + Describe(R) + ')');
    Expect(Host.Printed, APrinted, AModule);
  end;

const
  SAYS = 'const say = (n) => import(n).then((m) => console.log(m.from), (e) => console.log("no")); ';
begin
  Engine := Host.Engine;
  Count := 0;
  Dir := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-late-modules-'));
  Resolver := TMappingResolver.Create(Dir);
  try
    Write('file.mjs', 'export { from } from "./beside.mjs";');
    Write('beside.mjs', 'export const from = "file";');
    Write('aliased.mjs', 'export const from = "alias";');
    Resolver.SetExtensions(ModuleImportExtensions);
    Resolver.AddAlias('mapped', './aliased.mjs');
    Resolver.AddAlias('mapped-to-nothing', './nothing.mjs');
    Engine.Resolver := Resolver;
    { every import here is a computed one }
    Engine.Capabilities := TGocciaCapabilities.None.Allow(gcRead, Dir);
    Check(Engine.DefineModuleProvider('app:listed', Host.Provide, Err), string(Err));
    Check(Engine.DefineNativeModule('app:native', Host.Native, Err), string(Err));
    Check(Engine.DefineInlineVirtualModule('app:virtual=export { from } from "./beside-virtual.js";', '', Err), string(Err));
    Host.Ready.Values['app:listed'] := 'export const from = "provider";';
    Host.Ready.Values['app:beside-virtual.js'] := 'export const from = "beside the virtual module";';
    Host.Ready.Values['app:dir/main.js'] := 'export { from } from "../up.js";';
    Host.Ready.Values['app:up.js'] := 'export const from = "supplied";';
    Host.Ready.Values['bare'] := 'export const from = "bare"; export const url = import.meta.url;';
    Host.Ready.Values['pkg/main'] := 'export { from } from "./part.js";';
    Host.Ready.Values['pkg/part.js'] := 'export const from = "part";';
    Host.Ready.Values['https://example.test/lib.js'] := 'export { from } from "/other.js";';

    { what else knows the name has it }
    Names(SAYS + 'await say("app:listed"); await say("app:native"); await say("mapped"); await say("./file.mjs");' +
      'await say("goccia:semver");', 'app:listed<the provider', 'provider native alias file undefined');
    { a file's names, and the runtime's }
    Names(SAYS + 'await say("./nothing.mjs"); await say("/nothing.mjs"); await say("mapped-to-nothing");' +
      'await say("goccia:nothing"); await say("GOCCIA:nothing"); await say("file:///nothing.mjs"); await say("");' +
      'await say("a\0b"); await say("lone\ud800"); await say("..");', '', 'no no no no no no no no no no');
    { what is beside a supplied module is the callback's too, never a file }
    R := Engine.Run(Dir + 'beside-all.mjs', SAYS + 'await say("app:virtual"); await say("app:dir/main.js"); await say("bare");' +
      'await say("pkg/main");');
    Expect(string(R.ErrorMessage), '', 'supplied modules');
    Expect(Host.Printed, 'beside the virtual module supplied bare part', 'supplied modules');
    Expect(StringReplace(Host.TakeAsked, Dir, '', [rfReplaceAll]), 'app:beside-virtual.js<app:virtual ' +
      'app:dir/main.js<beside-all.mjs app:up.js<app:dir/main.js bare<beside-all.mjs pkg/main<beside-all.mjs ' +
      'pkg/part.js<pkg/main', 'supplied modules');
    { however the relative specifier is written }
    Host.Ready.Values['app:dir/slashes.js'] := 'export { from } from ".//file.mjs";';
    Host.Ready.Values['bare-slashes'] := 'export { from } from ".//file.mjs";';
    Host.Ready.Values['app:dir//file.mjs'] := 'export const from = "supplied";';
    Names(SAYS + 'await say("app:dir/slashes.js"); await say("bare-slashes");', 'app:dir/slashes.js<entry ' +
      'app:dir//file.mjs<app:dir/slashes.js bare-slashes<entry', 'supplied no');
    { an address the resolver gives, and what is beside it }
    Host.Ready.Values['app:mapped/away.js'] := 'export { from } from "./beside.js";';
    Host.Ready.Values['app:mapped/beside.js'] := 'export const from = "mapped";';
    Names(SAYS + 'await say("mapped-away");', 'app:mapped/away.js<entry app:mapped/beside.js<app:mapped/away.js', 'mapped');
    { a cycle through the entry that waits }
    Write('ring.mjs', 'import { get } from "app:ring"; export const v = 5; console.log(get());');
    CheckWaits(Engine.Start(Dir + 'ring.mjs', 'import { get } from "app:ring"; export const v = 5; console.log(get());'), 'ring');
    Host.Supply('app:ring', UnicodeString('import { v } from "' + Dir + 'ring.mjs"; export const get = () => v;'));
    CheckDone(Host.Step, 'a cycle through the entry');
    Expect(Host.Printed, '5', 'a cycle through the entry');
    Host.TakeAsked;
    { a provider that loads a manifest before it says that its module comes later }
    Write('manifest.mjs', 'export default { "app:from-manifest": { content: "export const m = 1;" } };');
    Host.Manifest := UnicodeString(Dir + 'manifest.mjs');
    CheckWaits(Engine.Start(Dir + 'nests.mjs', 'import { v } from "app:nests"; import { m } from "app:from-manifest";' +
      'console.log(v + m);'), 'a callback that loads a manifest');
    Check(Host.Supply('app:nests', 'export const v = 6;'), 'app:nests is waited for');
    CheckDone(Host.Step, 'a callback that loads a manifest');
    Expect(Host.Printed, '7', 'a callback that loads a manifest');
    Host.TakeAsked;
    { a name the callback supplied is taken }
    Check(not Engine.DefineModuleProvider('app:up.js', Host.Provide, Err) and (Pos('already loaded', string(Err)) > 0),
      'a loaded module was registered: ' + string(Err));
    { a path in a module from the network is a file's, and read by the rules of one }
    Names(SAYS + 'await say("https://example.test/lib.js");', 'https://example.test/lib.js<entry', 'no');
    { no source phase, no typed import; import.meta names the module, whether or not it is there }
    Names('try { await import("app:typed", { with: { type: "json" } }); } catch (e) { console.log(e.name); }' +
      'console.log(import.meta.resolve("bare"), import.meta.resolve("app:x/y.js"), import.meta.resolve("mapped") ===' +
      'import.meta.resolve("./aliased.mjs"));', '', 'TypeError bare app:x/y.js true');
    Names('console.log((await import("bare")).url);', '', 'bare');

    { a virtual module keeps its source phase, also under a name that was refused before }
    Host.Refuses := True;
    Names(SAYS + 'await say("app:virtual-later");', '', 'no');
    Host.Refuses := False;
    Check(Engine.DefineInlineVirtualModule('app:virtual-later=export const from = 1;', '', Err), string(Err));
    Engine.JSModuleSources := True;
    Names('for (const n of ["app:virtual", "mapped-virtual", "app:virtual-later", "bare"])' +
      'await import.source(n).then((s) => console.log(typeof s), (e) => console.log(e.name));', '',
      'object object object SyntaxError');
    Engine.JSModuleSources := False;

    { a globals module sets the engine up: it asks nobody }
    Write('globals.mjs', 'import "app:for-globals"; export const g = 1;');
    Done := Engine.InjectModuleGlobals(UnicodeString(Dir + 'globals.mjs'), Err);
    Check(not Done and (Host.TakeAsked = ''), 'a set-up load asked the callback: ' + string(Err));
    Write('late-globals.mjs', 'import "app:comes-later"; export const g = 1;');
    Check(Engine.DefineModuleProvider('app:comes-later', Host.Provide, Err), string(Err));
    Done := Engine.InjectModuleGlobals(UnicodeString(Dir + 'late-globals.mjs'), Err);
    Check(not Done and (Pos('''app:comes-later'' comes later, and nothing can wait for it here', string(Err)) > 0),
      'a set-up load cannot wait: ' + string(Err));
    CheckWaits(Engine.Start(Dir + 'owed.mjs', 'import "app:comes-later"; console.log("owed");'), 'an entry beside it');
    Host.Ready.Values['app:comes-later'] := 'export { };';
    Done := Engine.InjectModuleGlobals(UnicodeString(Dir + 'late-globals.mjs'), Err);
    Check(Done, 'the provider is asked again: ' + string(Err));
    CheckDone(Host.Step, 'an entry that waited for what a set-up load was given');
    Expect(Host.Printed, 'owed', 'an entry that waited for what a set-up load was given');
    Host.TakeAsked;

    { no callback any more: the names are unknown again, and a module it supplied stays }
    Engine.ModuleFallback := nil;
    Names(SAYS + 'await say("bare"); await say("app:unknown"); await say("bare-too");', '', 'bare no no');
    Engine.ModuleFallback := Host.Fallback;
  finally
    Engine.Resolver := nil;
    Resolver.Free;
    RemoveTempTree(Dir);
  end;
end;

type
  TPart = procedure(Host: THost);

var
  Failures: Integer;

procedure Part(const AName: string; ARun: TPart; ABare: Boolean = False);
var Host: THost; Collects: Boolean;
begin
  for Collects := False to True do
    try
      Host := THost.Create(ABare);
      try
        Host.Collects := Collects;
        ARun(Host);
      finally
        Host.Free;
      end;
    except
      on E: Exception do
      begin
        Inc(Failures);
        WriteLn('Late modules, ', AName, ': ', E.Message);
        Flush(Output);
      end;
    end;
end;

{ a program held in memory, in an engine that loads no files }
procedure CheckBare(Host: THost);
var R: TGocciaRunResult;
begin
  Host.Ready.Values['app:/main.js'] := 'import { v } from "./lib/util.js"; import { w } from "library"; v + w;';
  Host.Ready.Values['app:/lib/util.js'] := 'export const v = 40;';
  R := Host.Engine.Start('main', 'export { };'#10'import "app:/main.js"; "started";');
  CheckWaits(R, 'a program in memory');
  Expect(StringReplace(Host.TakeAsked, ExpandFileName('main'), 'main', []), 'app:/main.js<main app:/lib/util.js<app:/main.js library<app:/main.js', 'a program in memory');
  Host.Supply('library', 'export const w = 2;');
  CheckDone(Host.Step, 'a program in memory');
  R := Host.Engine.Run('files.mjs', 'import "./file.mjs";');
  Check(not R.Ok and (Host.TakeAsked = ''), 'a file is not the callback''s: ' + Describe(R));
end;

begin
  Part('steps', @CheckStart);
  Part('Run', @CheckRun);
  Part('failures', @CheckFailures);
  Part('one arrival for all', @CheckShared);
  Part('both ways to answer', @CheckBoth);
  Part('limits and exceptions', @CheckStops);
  Part('names without a module', @CheckMemory);
  Part('a host environment', @CheckEnvironment);
  Part('a script''s loader', @CheckScriptLoader);
  Part('names', @CheckNames);
  Part('a program in memory', @CheckBare, True);
  if Failures > 0 then Halt(1);
  WriteLn('Late modules: passed');
end.
