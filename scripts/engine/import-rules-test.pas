program ImportRulesTest;

{ Whose rules a module load follows (docs/embedding.md, Module resolution): an import() a script makes uses its
  engine's resolver, content check, compiled module cache, provider package check and read policy whenever it runs,
  between two runs and while the host's own set-up loads a module included; a set-up load between runs reaches none of
  them; and a mock leaves the host's resolver as the host set it. Prints "Import rules: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Capabilities,
  Goccia.CapabilityAudit,
  Goccia.Core,
  Goccia.Embed,
  Goccia.FileExtensions,
  Goccia.HostAPI,
  Goccia.ModuleResolver,
  Goccia.Modules.Resolver,
  Goccia.ObjModel,
  Goccia.VM,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

type
  ECheckFailed = class(Exception);

  { an engine with every import setting a host can give it, which notes each call of one in Log }
  THost = class
  public
    Engine: TGocciaEngine;
    Resolver: TGocciaModuleResolver;
    Log: TStringList;
    Runs: Integer;
    { a manifest that Audit defines the modules of, once, while the import it is told of is being resolved, and what
      became of it }
    DuringAudit: string;
    DuringAuditError: UnicodeString;
    constructor Create;
    destructor Destroy; override;
    procedure ContentCheck(const Path: UnicodeString; const B: RawByteString);
    function Lookup(const Path, Source: UnicodeString; Completion: Boolean; out Bytes: RawByteString): Boolean;
    procedure Store(const Path, Source: UnicodeString; Completion: Boolean; const Bytes: RawByteString);
    { the provider package check: it admits packaged.mjs, which no grant covers }
    function InPackage(const Path, ImportingFile, PackageRoot: string): Boolean;
    procedure Audit(const Event: TGocciaCapabilityAuditEvent);
    { the node_modules grant: all of it }
    function Grant(const Specifier, ImportingDirectory: string; out Ceiling: string): Boolean;
    { each run is an entry of its own: a module is evaluated once in an engine }
    procedure Run(const Source: UnicodeString);
    { calls the script's global function Name, as a host does between runs }
    procedure Call(const Name: UnicodeString);
    { the text of the script's global Name }
    function Global(const Name: UnicodeString): UnicodeString;
    { the calls in Log that name FileName }
    function Calls(const FileName: string): string;
    procedure SetUp(const FileName: string);
    { a module provider that defines the modules of project/manifest.mjs, a set-up call made during a run }
    function ProvideAfterSetUp(const Specifier: UnicodeString; var Answer: TGocciaModuleProviderAnswer): Boolean;
  end;

  TCase = procedure(Host: THost);

const
  { imports made when the host calls start(), whose outcome is in the global result }
  START = 'globalThis.start = () => { import("%s").then(' +
    '(m) => { globalThis.result = "loaded " + m.value; }, ' +
    '(e) => { globalThis.result = e.name + ": " + e.message; }); };';

var
  Dir: string;
  Cases, Failures: Integer;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise ECheckFailed.Create(UTF8Encode(AMessage));
end;

procedure CheckEqual(const AExpected, AActual, AWhat: UnicodeString);
begin
  Check(AExpected = AActual, AWhat + ': expected "' + AExpected + '", got "' + AActual + '"');
end;

procedure WriteFile(const Name, Text: string);
var F: TStringList;
begin
  ForceDirectories(ExtractFileDir(Dir + Name));
  F := TStringList.Create;
  try
    F.Text := Text;
    F.SaveToFile(Dir + Name);
  finally
    F.Free;
  end;
end;

constructor THost.Create;
begin
  inherited Create;
  Log := TStringList.Create;
  Resolver := TGocciaModuleResolver.Create(Dir + 'project');
  Resolver.SetExtensions(ModuleImportExtensions);
  Resolver.AddAlias('@lib/', 'lib/');
  Engine := TGocciaEngine.Create;
  Engine.SourceKind := gskModule;
  Engine.Resolver := Resolver;
  Engine.ModuleContentCheck := ContentCheck;
  Engine.ModuleCacheLookup := Lookup;
  Engine.ModuleCacheStore := Store;
  Engine.ProviderGraph := InPackage;
  Engine.Capabilities := TGocciaCapabilities.None;
  Engine.ProjectRoot := Dir + 'project';
  Engine.AuditSink := Audit;
end;

destructor THost.Destroy;
begin
  Engine.Free;
  Resolver.Free;
  Log.Free;
  inherited;
end;

procedure THost.ContentCheck(const Path: UnicodeString; const B: RawByteString);
begin
  Log.Add('check ' + ExtractFileName(UTF8Encode(Path)));
end;

function THost.Lookup(const Path, Source: UnicodeString; Completion: Boolean; out Bytes: RawByteString): Boolean;
begin
  Log.Add('lookup ' + ExtractFileName(UTF8Encode(Path)));
  Bytes := '';
  Result := False;
end;

procedure THost.Store(const Path, Source: UnicodeString; Completion: Boolean; const Bytes: RawByteString);
begin
  Log.Add('store ' + ExtractFileName(UTF8Encode(Path)));
end;

function THost.InPackage(const Path, ImportingFile, PackageRoot: string): Boolean;
begin
  Result := ExtractFileName(Path) = 'packaged.mjs';
  if Result then Log.Add('package ' + ExtractFileName(Path));
end;

procedure THost.Audit(const Event: TGocciaCapabilityAuditEvent);
var Manifest: string;
begin
  if Event.Decision = gcdAllow then Log.Add('allow ' + ExtractFileName(Event.Subject))
  else Log.Add('deny ' + ExtractFileName(Event.Subject));
  if DuringAudit = '' then Exit;
  Manifest := Dir + DuringAudit;
  DuringAudit := '';
  if Engine.DefineModuleManifestVirtualModules(UnicodeString(Manifest), DuringAuditError) then DuringAuditError := 'loaded';
end;

function THost.Grant(const Specifier, ImportingDirectory: string; out Ceiling: string): Boolean;
begin
  Ceiling := '';
  Result := True;
end;

procedure THost.Run(const Source: UnicodeString);
var R: TGocciaRunResult;
begin
  Inc(Runs);
  R := Engine.Run(Dir + 'project' + PathDelim + 'main' + IntToStr(Runs) + '.mjs', Source);
  Check(R.Ok, 'the run failed: ' + R.ErrorMessage);
end;

procedure THost.Call(const Name: UnicodeString);
var F, R: TValue;
begin
  Check(GetV(GlobalObj, AtomOf(Name), F) and IsCallable(F), 'no function ' + Name);
  Check(CallValue(F, VUndefined, nil, 0, R), Name + ' threw');
end;

function THost.Global(const Name: UnicodeString): UnicodeString;
var V, S: TValue;
begin
  Check(GetV(GlobalObj, AtomOf(Name), V) and ToStringV(V, S), 'no global ' + Name);
  Result := StrToUnicode(StrOf(S));
end;

function THost.Calls(const FileName: string): string;
var I: Integer;
begin
  Result := '';
  for I := 0 to Log.Count - 1 do
    if Copy(Log[I], Pos(' ', Log[I]) + 1, MaxInt) = FileName then
    begin
      if Result <> '' then Result := Result + ', ';
      Result := Result + Copy(Log[I], 1, Pos(' ', Log[I]) - 1);
    end;
end;

procedure THost.SetUp(const FileName: string);
var Err: UnicodeString;
begin
  Err := '';
  Check(Engine.InjectModuleGlobals(UnicodeString(Dir + FileName), Err), FileName + ' did not load: ' + Err);
end;

function THost.ProvideAfterSetUp(const Specifier: UnicodeString; var Answer: TGocciaModuleProviderAnswer): Boolean;
var Err: UnicodeString;
begin
  Err := '';
  if not Engine.DefineModuleManifestVirtualModules(UnicodeString(Dir + 'project/manifest.mjs'), Err) then
    raise ECheckFailed.Create('the manifest did not load: ' + UTF8Encode(Err));
  Answer.Kind := mpaSource;
  Answer.Source := 'export { default as value } from "host:from-manifest";';
  Result := True;
end;

function StartOf(const Specifier: string): UnicodeString;
begin
  Result := UnicodeString(StringReplace(START, '%s', Specifier, []));
end;

{ ---- a script's import() between runs ---- }

procedure ImportBetweenRuns(Host: THost);
begin
  Host.Run(StartOf('@lib/answer.mjs'));
  Host.Call('start');
  Host.Log.Clear;
  Check(RunEventLoop, 'the event loop failed');
  CheckEqual('loaded 42', Host.Global('result'), 'an aliased import');
  CheckEqual('check, lookup, store', UnicodeString(Host.Calls('answer.mjs')), 'the host''s calls');
end;

procedure PackageBetweenRuns(Host: THost);
begin
  Host.Run(StartOf('../outside/packaged.mjs'));
  Host.Call('start');
  Check(RunEventLoop, 'the event loop failed');
  CheckEqual('loaded packaged', Host.Global('result'), 'an import the provider package check admits');
end;

procedure RefusalBetweenRuns(Host: THost);
begin
  Host.Run(StartOf('../outside/secret.mjs'));
  Host.Call('start');
  Host.Log.Clear;
  Check(RunEventLoop, 'the event loop failed');
  CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('result'), 'an import outside the project');
  CheckEqual('deny', UnicodeString(Host.Calls('secret.mjs')), 'the host''s calls');
end;

{ what import.meta.resolve answered ends with Ending }
procedure CheckResolved(const Answer, Ending: UnicodeString);
begin
  Check(Copy(Answer, Length(Answer) - Length(Ending) + 1, MaxInt) = Ending,
    'import.meta.resolve answered "' + Answer + '", not a path that ends with ' + Ending);
end;

procedure MetaResolveBetweenRuns(Host: THost);
begin
  Host.Run('globalThis.start = () => { try { globalThis.result = import.meta.resolve("@lib/answer.mjs"); } ' +
    'catch (e) { globalThis.result = e.message; } };');
  Host.Call('start');
  CheckResolved(Host.Global('result'), 'project/lib/answer.mjs');
end;

{ a setting changed between runs holds from then on, so a host may free what it takes away }
procedure SettingsChangedBetweenRuns(Host: THost);
begin
  Host.Run(StartOf('@lib/answer.mjs'));
  Host.Engine.Resolver := nil;
  FreeAndNil(Host.Resolver);
  Host.Engine.ModuleContentCheck := nil;
  Host.Engine.ModuleCacheLookup := nil;
  Host.Engine.ModuleCacheStore := nil;
  Host.Engine.ProviderGraph := nil;
  Host.Log.Clear;
  Host.Call('start');
  Check(RunEventLoop, 'the event loop failed');
  Check(Pos('@lib/answer.mjs', Host.Global('result')) > 0, 'the import answered ' + Host.Global('result'));
  Host.Run('import "./lib/answer.mjs";');
  CheckEqual('', UnicodeString(Host.Calls('answer.mjs')), 'the calls of what the host took away');
  Host.Engine.Capabilities := TGocciaCapabilities.None.Allow(gcRead, Dir + 'outside');
  Host.Run(StartOf('../outside/secret.mjs'));
  Host.Engine.Capabilities := TGocciaCapabilities.None;
  Host.Call('start');
  Check(RunEventLoop, 'the event loop failed');
  CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('result'), 'an import the host stopped allowing');
  Host.Engine.ProjectRoot := Dir + 'outside';
  Host.Call('start');
  Check(RunEventLoop, 'the event loop failed');
  CheckEqual('loaded secret', Host.Global('result'), 'an import inside the project the host changed to');
end;

{ importValue() is a computed import: a file of the project needs a read grant as well, whose use is audited }
procedure RealmImportBetweenRuns(Host: THost);
var Profile: TLangProfile;
begin
  Profile := Host.Engine.Profile;
  Profile.ShadowRealm := True;
  Host.Engine.Profile := Profile;
  Host.Engine.Capabilities := TGocciaCapabilities.None.Allow(gcRead, Dir + 'project');
  Host.Run('globalThis.start = () => { new ShadowRealm().importValue("@lib/answer.mjs", "value").then(' +
    '(v) => { globalThis.result = "loaded " + v; }, (e) => { globalThis.result = e.name + ": " + e.message; }); };');
  Host.Call('start');
  Host.Log.Clear;
  Check(RunEventLoop, 'the event loop failed');
  CheckEqual('loaded 42', Host.Global('result'), 'importValue');
  CheckEqual('allow, check, lookup, store', UnicodeString(Host.Calls('answer.mjs')), 'the host''s calls');
end;

{ a function a globals module left, called before the first run }
procedure ImportBeforeFirstRun(Host: THost);
begin
  Host.SetUp('setup/start.mjs');
  Host.Log.Clear;
  Host.Call('start');
  Check(RunEventLoop, 'the event loop failed');
  CheckEqual('loaded 42', Host.Global('result'), 'an aliased import');
  CheckEqual('check, lookup, store', UnicodeString(Host.Calls('answer.mjs')), 'the host''s calls');
end;

{ ---- the host's set-up loads ---- }

procedure SetUpReachesNoCallback(Host: THost);
begin
  Host.SetUp('setup/globals.mjs');
  CheckEqual('', UnicodeString(Host.Log.CommaText), 'the calls of a set-up load before the first run');
  Host.Run('globalThis.seen = ready;');
  CheckEqual('part', Host.Global('seen'), 'the injected global');
  Host.Log.Clear;
  Host.SetUp('setup/later.mjs');
  CheckEqual('', UnicodeString(Host.Log.CommaText), 'the calls of a set-up load after a run');
  { its own import.meta.resolve is the set-up's as well: it knows no alias }
  CheckResolved(Host.Global('laterAlias'), 'setup/@lib/answer.mjs');
end;

{ a set-up call a host's callback makes during a run loads as a part of that run }
procedure SetUpDuringRun(Host: THost);
var Err: UnicodeString;
begin
  Err := '';
  Check(Host.Engine.DefineModuleProvider('host:provided', Host.ProvideAfterSetUp, Err), 'no provider: ' + Err);
  Host.Run('globalThis.seen = (await import("host:provided")).value;');
  CheckEqual('42', Host.Global('seen'), 'the manifest''s module');
  CheckEqual('check, lookup, store', UnicodeString(Host.Calls('manifest.mjs')), 'the calls for the manifest');
  CheckEqual('check, lookup, store', UnicodeString(Host.Calls('answer.mjs')), 'the calls for its aliased import');
end;

{ a set-up load that waits runs the script's queued work: each import keeps the rules of the code that made it }
procedure ScriptImportDuringSetUp(Host: THost);
begin
  Host.Run(StartOf('@lib/answer.mjs'));
  Host.Call('start');
  Host.Log.Clear;
  Host.SetUp('setup/globals.mjs');
  CheckEqual('loaded 42', Host.Global('result'), 'the script''s import');
  CheckEqual('check, lookup, store', UnicodeString(Host.Calls('answer.mjs')), 'the host''s calls for the script''s import');
  CheckEqual('', UnicodeString(Host.Calls('globals.mjs') + Host.Calls('part.mjs')), 'the calls of the set-up load');
end;

procedure ScriptRefusedDuringSetUp(Host: THost);
begin
  Host.Run(StartOf('../outside/secret.mjs'));
  Host.Call('start');
  Host.SetUp('setup/globals.mjs');
  CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('result'), 'the script''s import');
end;

{ a set-up module that calls a script's function lends it nothing: not a function of its source, nor one made from a
  string, whose import() is its caller's (DynamicFunctionCalledBySetUp) }
procedure ScriptFunctionCalledBySetUp(Host: THost);
begin
  Host.Run(StartOf('../outside/secret.mjs'));
  Host.SetUp('setup/calls-start.mjs');
  CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('result'), 'the script''s import');
end;

{ a function an earlier set-up load left does not lend a script the rules of a later one: not for an import asked
  before that load, nor for one asked in a job it runs }
procedure SetUpFunctionCalledByScript(Host: THost);
const JOBS: array[0..1] of UnicodeString = ('load("../outside/secret.mjs");',
  'Promise.resolve("../outside/secret.mjs").then(load);');
var I: Integer;
begin
  for I := 0 to High(JOBS) do
  begin
    Host.Run('globalThis.result = "none"; globalThis.start = () => { ' + JOBS[I] + ' };');
    if I = 0 then Host.SetUp('setup/load.mjs');
    Host.Call('start');
    Host.SetUp(Format('setup/wait%d.mjs', [I]));
    CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('result'), JOBS[I]);
  end;
  Host.Run('globalThis.result = "none";');
  Host.Call('start');
  Host.Engine.HostEnvironment := UnicodeString(Dir + 'setup/environment.mjs');
  Host.Log.Clear;
  Host.Run('');
  CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('duringEnvironment'),
    'while the host environment loads');
  CheckEqual('deny', UnicodeString(Host.Calls('secret.mjs')), 'the host''s calls');
end;

{ what a host module's function imports from code made of a string is the host's as well, so a script's error does not
  show its source }
procedure StringImportOfHostModule(Host: THost);
var Profile: TLangProfile;
begin
  Profile := Host.Engine.Profile;
  Profile.FunctionCtor := True;
  Host.Engine.Profile := Profile;
  Host.Engine.Capabilities := TGocciaCapabilities.None.Allow(gcRead, Dir + 'setup');
  Host.SetUp('setup/by-string.mjs');
  Host.Run('import "./lib/answer.mjs"; globalThis.seen = (await byString()).value;');
  CheckEqual('private', Host.Global('seen'), 'the import');
  Check(Host.Engine.ModuleLoaded(UnicodeString(Dir + 'project/lib/answer.mjs')), 'the script''s module is not the run''s');
  Check(not Host.Engine.ModuleLoaded(UnicodeString(Dir + 'setup/private.mjs')), 'the host''s module is shown to the script');
end;

procedure DynamicFunctionCalledBySetUp(Host: THost);
var Profile: TLangProfile;
begin
  Profile := Host.Engine.Profile;
  Profile.FunctionCtor := True;
  Host.Engine.Profile := Profile;
  Host.Run('globalThis.start = new Function(''import("../outside/secret.mjs").then(' +
    '(m) => { globalThis.result = "loaded " + m.value; }, ' +
    '(e) => { globalThis.result = e.name + ": " + e.message; });'');');
  Host.SetUp('setup/calls-start.mjs');
  CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('result'), 'the function''s import');
end;

{ a config's load may read the config's own directory; a script's import it runs may not }
procedure ScriptImportDuringConfigLoad(Host: THost);
begin
  Host.Run(StartOf('../outside/secret.mjs'));
  Host.Call('start');
  Host.Engine.BeginGuestLoads;
  try
    Host.Engine.GuestScope(Dir + 'outside');
    Host.SetUp('outside/config.mjs');
  finally
    Host.Engine.EndGuestLoads;
  end;
  CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('result'), 'the script''s import');
  Host.Run('globalThis.seen = fromConfig;');
  CheckEqual('config', Host.Global('seen'), 'the config''s global');
  { its module is of the set-up, in a realm of its own }
  CheckResolved(Host.Global('configAlias'), 'outside/@lib/answer.mjs');
end;

{ the host environment's module loads without the read policy and through the run's resolver and checks; a script's
  import it runs keeps the policy }
procedure ScriptImportDuringHostEnvironment(Host: THost);
begin
  Host.Run(StartOf('../outside/secret.mjs'));
  Host.Call('start');
  Host.Engine.HostEnvironment := UnicodeString(Dir + 'setup/environment.mjs');
  Host.Log.Clear;
  Host.Run('');
  CheckEqual('PermissionDenied: read: ../outside/secret.mjs', Host.Global('duringEnvironment'), 'the script''s import');
  CheckEqual('check, lookup, store', UnicodeString(Host.Calls('part.mjs')), 'the calls for what the environment imports');
  CheckEqual('check, lookup, store', UnicodeString(Host.Calls('answer.mjs')), 'the calls for its aliased import');
end;

function ReplacesNothing(const Path: string): Boolean;
begin
  Result := False;
end;

{ a CommonJS package that has a .gbc companion too: refused, unless a mock replaces it. The host's resolver keeps the
  replacement test the host gave it, after an answer and after a refusal }
procedure MockOfCommonJS(Host: THost);
const SOURCE = 'import { vi } from "vitest"; import { v } from "cjs"; vi.mock("cjs", () => ({ v: 2 })); ' +
  'import { w } from "../outside/plain.cjs"; vi.mock("../outside/plain.cjs", () => ({ w: 3 })); ' +
  'globalThis.seen = [v, w].join(); globalThis.result = await import("cjs-real").then(() => "loaded", (e) => e.message);';
var Err: UnicodeString; Kept: TModuleResolverReplacementTest;
begin
  Err := '';
  Host.Resolver.NodeModulesGrant := Host.Grant;
  Host.Resolver.PreferBytecodeCompanions := True;
  Host.Resolver.ReplacementTest := ReplacesNothing;
  Host.Engine.Capabilities := TGocciaCapabilities.None.Allow(gcRead, Dir + 'outside');
  Host.Engine.TestMode := True;
  Check(Host.Engine.PrepareHost(Err) and InstallTestingAPI(Err), 'no testing API: ' + Err);
  try
    { the read of the second mock's file is audited while its specifier is resolved: an import of a .cjs file made then
      is one as any other }
    Host.DuringAudit := 'project/imports-cjs.mjs';
    HoistTestMocks(Dir + 'project' + PathDelim + 'main1.mjs', SOURCE);
    Host.Run(SOURCE);
    CheckEqual('2,3', Host.Global('seen'), 'the mocked modules');
    CheckEqual('Package "cjs-real" resolved to a CommonJS file (index.js); GocciaScript loads only ES modules',
      Host.Global('result'), 'the package without a mock');
    Check(Pos('Module "./lib/plain.cjs" is a CommonJS file', Host.DuringAuditError) > 0,
      'an import while a mock''s specifier is resolved: ' + Host.DuringAuditError);
    Kept := Host.Resolver.ReplacementTest;
    Check(@Kept = @ReplacesNothing, 'the resolver lost the host''s replacement test');
  finally
    Host.Engine.EndTests;
  end;
end;

{ an import made while another is resolved leaves that one its type, and is judged by its own }
procedure TypeOfAnInterruptedImport(Host: THost);
const IMPORTS = 'globalThis.result = await import("../outside/%s", { with: { type: "text" } }).then(' +
  '(m) => typeof m.default === "string" ? m.default.trim() : "evaluated", (e) => e.message);';
begin
  Host.Engine.Capabilities := TGocciaCapabilities.None.Allow(gcRead, Dir + 'outside');
  Host.DuringAudit := 'project/imports-text.mjs';
  Host.Run(UnicodeString(Format(IMPORTS, ['secret.mjs'])));
  CheckEqual('loaded', Host.DuringAuditError, 'the text import made meanwhile');
  CheckEqual('export const value = "secret";', Host.Global('result'), 'the text import of a module');
  Host.DuringAudit := 'project/imports-cjs.mjs';
  Host.Run(UnicodeString(Format(IMPORTS, ['text.cjs'])));
  Check(Pos('Module "./lib/plain.cjs" is a CommonJS file', Host.DuringAuditError) > 0,
    'an import without a type made while one with a type is resolved: ' + Host.DuringAuditError);
  CheckEqual('module.exports = "text";', Host.Global('result'), 'the text import of a .cjs file');
end;

procedure RunCase(const Name: string; Test: TCase);
var Host: THost;
begin
  Inc(Cases);
  try
    Host := THost.Create;
    try
      Test(Host);
    finally
      Host.Free;
    end;
    WriteLn('ok   ', Name);
  except
    on E: ECheckFailed do
    begin
      Inc(Failures);
      WriteLn(ErrOutput, 'FAIL ', Name, ': ', E.Message);
    end;
  end;
end;

begin
  Dir := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-import-rules-'));
  try
    WriteFile('project/lib/answer.mjs', 'export const value = 42;');
    WriteFile('project/manifest.mjs', 'import { value } from "@lib/answer.mjs"; ' +
      'export default { "host:from-manifest": { content: `export default ${value};` } };');
    WriteFile('outside/plain.cjs', 'module.exports = { w: 1 };');
    WriteFile('outside/text.cjs', 'module.exports = "text";');
    WriteFile('project/lib/plain.cjs', 'export const v = 1;');
    WriteFile('project/imports-cjs.mjs', 'import "./lib/plain.cjs"; export default {};');
    WriteFile('project/imports-text.mjs', 'import text from "./lib/note.txt" with { type: "text" }; ' +
      'export default { "host:note": { content: `export default "${text}";` } };');
    WriteFile('project/lib/note.txt', 'note');
    WriteFile('project/node_modules/cjs/package.json', '{"main":"./index.js"}');
    WriteFile('project/node_modules/cjs/index.js', 'module.exports = { v: 1 };');
    WriteFile('project/node_modules/cjs/index.gbc', 'never read');
    WriteFile('project/node_modules/cjs-real/package.json', '{"main":"./index.js"}');
    WriteFile('project/node_modules/cjs-real/index.js', 'module.exports = { v: 1 };');
    WriteFile('project/node_modules/cjs-real/index.gbc', 'never read');
    WriteFile('outside/secret.mjs', 'export const value = "secret";');
    WriteFile('outside/packaged.mjs', 'export const value = "packaged";');
    WriteFile('outside/config.mjs', 'import "./config-part.mjs"; for (const i of [1, 2, 3, 4, 5, 6, 7, 8]) await i; ' +
      'export const fromConfig = "config"; export const configAlias = import.meta.resolve("@lib/answer.mjs");');
    WriteFile('outside/config-part.mjs', 'export {};');
    WriteFile('setup/part.mjs', 'export const part = "part";');
    WriteFile('setup/globals.mjs', 'import { part } from "./part.mjs"; for (const i of [1, 2, 3, 4, 5, 6, 7, 8]) await i; ' +
      'const late = await import("./late.mjs"); export const ready = late.value && part;');
    WriteFile('setup/late.mjs', 'export const value = true;');
    WriteFile('setup/later.mjs', 'import "./later-part.mjs"; await 0; ' +
      'export const laterAlias = import.meta.resolve("@lib/answer.mjs");');
    WriteFile('setup/later-part.mjs', 'import "../outside/packaged.mjs";');
    WriteFile('setup/load.mjs', 'export const load = (s) => { import(s).then(' +
      '(m) => { globalThis.result = "loaded " + m.value; }, (e) => { globalThis.result = e.name + ": " + e.message; }); };');
    WriteFile('setup/wait0.mjs', 'for (const i of [1, 2, 3, 4, 5, 6, 7, 8]) await i; export {};');
    WriteFile('setup/wait1.mjs', 'for (const i of [1, 2, 3, 4, 5, 6, 7, 8]) await i; export {};');
    WriteFile('setup/by-string.mjs', 'export const byString = () => new Function(''return import("./private.mjs")'')();');
    WriteFile('setup/private.mjs', 'export const value = "private";');
    WriteFile('setup/start.mjs', 'export const start = () => { import("@lib/answer.mjs").then(' +
      '(m) => { globalThis.result = "loaded " + m.value; }, (e) => { globalThis.result = e.message; }); };');
    WriteFile('setup/calls-start.mjs', 'start(); for (const i of [1, 2, 3, 4, 5, 6, 7, 8]) await i; export {};');
    WriteFile('setup/environment.mjs', 'import "./part.mjs"; import "@lib/answer.mjs"; for (const i of [1, 2, 3, 4, 5, 6, 7, 8]) await i; ' +
      'globalThis.duringEnvironment = globalThis.result; ' +
      'export const epochNanoseconds = () => 0n; export const monotonicNanoseconds = () => 0n; ' +
      'export const timeZoneIdentifier = () => "UTC"; export const random = () => 0.5;');
    RunCase('an import between runs uses the engine''s resolver, content check and cache', ImportBetweenRuns);
    RunCase('an import between runs reaches a provider package', PackageBetweenRuns);
    RunCase('an import between runs is judged by the read policy', RefusalBetweenRuns);
    RunCase('import.meta.resolve between runs uses the engine''s resolver', MetaResolveBetweenRuns);
    RunCase('a ShadowRealm''s importValue between runs uses the engine''s settings', RealmImportBetweenRuns);
    RunCase('a setting changed between runs holds from then on', SettingsChangedBetweenRuns);
    RunCase('an import before the first run uses the engine''s settings', ImportBeforeFirstRun);
    RunCase('a set-up load reaches none of the callbacks', SetUpReachesNoCallback);
    RunCase('a set-up call during a run loads as part of the run', SetUpDuringRun);
    RunCase('a script''s import during a set-up load uses the engine''s settings', ScriptImportDuringSetUp);
    RunCase('a script''s import during a set-up load is judged', ScriptRefusedDuringSetUp);
    RunCase('a script''s function called by a set-up module is judged', ScriptFunctionCalledBySetUp);
    RunCase('a set-up module''s function called by a script is judged during a later load', SetUpFunctionCalledByScript);
    RunCase('what a host module imports from a string''s code is the host''s', StringImportOfHostModule);
    RunCase('a Function made of a string called by a set-up module is judged', DynamicFunctionCalledBySetUp);
    RunCase('a script''s import while a config''s globals load is judged', ScriptImportDuringConfigLoad);
    RunCase('a script''s import while the host environment loads is judged', ScriptImportDuringHostEnvironment);
    RunCase('a mock replaces a CommonJS package and leaves the host''s resolver as it was', MockOfCommonJS);
    RunCase('an import keeps its type when another is resolved meanwhile', TypeOfAnInterruptedImport);
  finally
    RemoveTempTree(Dir);
  end;
  if Failures > 0 then
  begin
    WriteLn(ErrOutput, Format('Import rules: %d of %d cases failed', [Failures, Cases]));
    ExitCode := 1;
  end
  else WriteLn('Import rules: passed');
end.
