program ModuleReadDefaultTest;

{ What an engine lets a script import from disk (docs/embedding.md, Capabilities and Audit): nothing until the host
  names a folder (ProjectRoot) or grants read, with a refusal that says which to set; modules the host supplies and
  the loads that set the engine up need neither; and what a malformed path (ADR 0372) names. Prints
  "Module read default: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Capabilities,
  Goccia.CapabilityAudit,
  Goccia.Embed,
  Goccia.Sandbox.Context,
  Goccia.HostAPI,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

type
  ECheckFailed = class(Exception);

  THost = class
  public
    Reads: Integer;
    { the read decisions, as "deny <path>: <reason>" }
    Decisions: UnicodeString;
    procedure Audit(const AEvent: TGocciaCapabilityAuditEvent);
    procedure ContentCheck(const Path: UnicodeString; const B: RawByteString);
    function Provide(const Specifier: UnicodeString; var Answer: TGocciaModuleProviderAnswer): Boolean;
  end;

const
  STATIC_IMPORT = 'import { value } from "./lib/value.mjs"; value;';
  LITERAL_IMPORT = '(await import("./lib/value.mjs")).value;';
  COMPUTED_IMPORT = 'const name = "value"; (await import(`./lib/${name}.mjs`)).value;';
  OUTSIDE_IMPORT = 'import { value } from "../outside/value.mjs"; value;';

var
  Dir: string;
  Host: THost;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise ECheckFailed.Create(UTF8Encode(AMessage));
end;

procedure THost.ContentCheck(const Path: UnicodeString; const B: RawByteString);
begin
  Inc(Reads);
end;

procedure THost.Audit(const AEvent: TGocciaCapabilityAuditEvent);
begin
  if AEvent.Kind <> gckReadFile then Exit;
  if AEvent.Decision = gcdDeny then Decisions := Decisions + 'deny ' else Decisions := Decisions + 'allow ';
  Decisions := Decisions + UnicodeString(AEvent.Subject + ': ' + AEvent.Reason) + ';';
end;

function THost.Provide(const Specifier: UnicodeString; var Answer: TGocciaModuleProviderAnswer): Boolean;
begin
  Answer.Kind := mpaSource;
  Answer.Source := 'export const value = "provided";';
  Result := True;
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

{ Engine set up for a run that reports its value, and Host's count of the module files read from zero }
procedure Prepare(Engine: TGocciaEngine);
begin
  Engine.SourceKind := gskModule;
  Engine.ResultForm := grfString;
  Engine.ModuleContentCheck := Host.ContentCheck;
  Host.Reads := 0;
end;

function RunEntry(Engine: TGocciaEngine; const Source: UnicodeString; const Entry: string = 'app/main.mjs'): TGocciaRunResult;
begin
  Result := Engine.Run(Dir + Entry, Source);
end;

procedure CheckLoads(Engine: TGocciaEngine; const Source, What: UnicodeString);
var R: TGocciaRunResult;
begin
  try
    Prepare(Engine);
    R := RunEntry(Engine, Source);
    Check(R.Ok and (R.ResultText = 'inside'), What + ' did not load: ' + R.ErrorMessage + R.ResultText);
    Check(Host.Reads = 1, What + ' loaded without the content check that counts the files read');
  finally
    Engine.Free;
  end;
  WriteLn('ok   ', What, ' loads');
end;

{ Suggests: what the refusal's suggestion names; SuggestsNot: what it does not ('' for no check) }
procedure CheckRefused(Engine: TGocciaEngine; const Source, What, Suggests, SuggestsNot: UnicodeString);
var R: TGocciaRunResult;
begin
  try
    Prepare(Engine);
    R := RunEntry(Engine, Source);
    Check(not R.Ok and (R.ErrorName = 'PermissionDenied'), What + ' was not refused: ' + R.ErrorMessage + R.ResultText);
    Check(Host.Reads = 0, What + ' read a module file');
    Check(Pos(Suggests, R.ErrorSuggestion) > 0, What + ' does not suggest ' + Suggests + ': ' + R.ErrorSuggestion);
    Check((SuggestsNot = '') or (Pos(SuggestsNot, R.ErrorSuggestion) = 0),
      What + ' suggests ' + SuggestsNot + ': ' + R.ErrorSuggestion);
  finally
    Engine.Free;
  end;
  WriteLn('ok   ', What, ' is refused');
end;

function WithRoot(const Root: string): TGocciaEngine;
begin
  Result := TGocciaEngine.Create;
  Result.ProjectRoot := Root;
end;

function WithRead(const Scope: string): TGocciaEngine;
begin
  Result := TGocciaEngine.Create;
  Result.Capabilities := TGocciaCapabilities.None.Allow(gcRead, Scope);
end;

function WithNoCapability: TGocciaEngine;
begin
  Result := TGocciaEngine.Create;
  Result.Capabilities := TGocciaCapabilities.None;
end;

{ what the host supplies or loads itself needs no folder }
procedure CheckHostModules;
var Engine: TGocciaEngine; R: TGocciaRunResult; Err: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Prepare(Engine);
    Err := '';
    Check(Engine.DefineModuleProvider('host:provided', Host.Provide, Err), Err);
    Check(Engine.DefineInlineVirtualModule('host:inline=export const value = "inline";', '', Err), Err);
    Check(Engine.InjectModuleGlobals(UnicodeString(Dir + 'outside/globals.mjs'), Err), 'the globals module: ' + Err);
    R := RunEntry(Engine, 'import * as a from "host:provided"; import * as b from "host:inline"; ' +
      '[a.value, b.value, fromGlobals].join();');
    Check(R.Ok and (R.ResultText = 'provided,inline,outside'), 'the host''s modules: ' + R.ErrorMessage + R.ResultText);
  finally
    Engine.Free;
  end;
  WriteLn('ok   what the host supplies or loads itself needs no folder');
end;

{ a refusal with nothing set, in full: the suggestion names the file and its folder, and an audit sink is told }
procedure CheckRefusalNames;
var Engine: TGocciaEngine; R: TGocciaRunResult; Folder: string;
begin
  Folder := CanonicalCapabilityPath(Dir + 'app' + PathDelim + 'lib');
  Engine := TGocciaEngine.Create;
  try
    Prepare(Engine);
    Host.Decisions := '';
    Engine.AuditSink := Host.Audit;
    R := RunEntry(Engine, STATIC_IMPORT);
    Check(R.ErrorSuggestion = UnicodeString('the host named no project directory, so nothing covers ' + Folder + PathDelim +
      'value.mjs; set the engine''s ProjectRoot to the directory a script''s literal imports may read, or grant gcRead for ' +
      Folder + ' in its Capabilities'), 'the refusal suggests: ' + R.ErrorSuggestion);
    Check(Host.Decisions = UnicodeString('deny ' + Folder + PathDelim + 'value.mjs: the host named no project directory ' +
      'and no read grant covers the path;'), 'the audit sink got: ' + Host.Decisions);
  finally
    Engine.Free;
  end;
  WriteLn('ok   the refusal names the file, its folder and both settings, and is audited');
end;

{ what a config names is read as a script's: from the config's own tree alone, with nothing set }
procedure CheckConfigLoads;
var Engine: TGocciaEngine; Err: UnicodeString; Loaded: Boolean;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.BeginGuestLoads;
    try
      Engine.GuestScope(Dir + 'app');
      Err := '';
      Loaded := Engine.InjectModuleGlobals(UnicodeString(Dir + 'outside/globals.mjs'), Err);
      Check(not Loaded and Err.StartsWith('read: '), 'a file outside the config''s tree: ' + Err);
      Err := '';
      Loaded := Engine.InjectModuleGlobals(UnicodeString(Dir + 'app/globals.mjs'), Err);
      Check(not Loaded and (Err = 'read: ../outside/value.mjs'),
        'a config''s import from outside its tree: ' + Err);
      Engine.GuestScope(Dir);
      Err := '';
      Loaded := Engine.InjectModuleGlobals(UnicodeString(Dir + 'app/globals.mjs'), Err);
      Check(Loaded, 'a config''s import from its tree: ' + Err);
    finally
      Engine.EndGuestLoads;
    end;
  finally
    Engine.Free;
  end;
  WriteLn('ok   what a config names is read from its own tree only');
end;

{ an entry in the root directory, with no config beside it, has that directory as its project, not the current one }
procedure CheckRootProject;
const ROOT = {$IFDEF MSWINDOWS}'C:\'{$ELSE}'/'{$ENDIF};
var Found: string;
begin
  Found := DiscoverProjectRoot(ROOT + 'no-such-entry.mjs');
  Check(Found = ROOT, 'an entry in ' + ROOT + ' found the project "' + Found + '"');
  WriteLn('ok   an entry in the root directory has it as its project');
end;

{ a directory with an embedded NUL or an unpaired surrogate in its path holds no file (ADR 0372): the project is found
  above it, never in the file or directory its name begins with }
procedure CheckMalformedProject;
const HIGH_SURROGATE = #$D800;

  procedure Finds(const Entry, Expected: string; const What: UnicodeString);
  var Found: string;
  begin
    Found := DiscoverProjectRoot(Entry);
    Check(Found = Expected, What + ' found the project "' + Found + '", not "' + Expected + '"');
  end;

var Project: string;
begin
  Project := CanonicalCapabilityPath(Dir);
  WriteFile('named/goccia.json', '{}');
  Finds(Dir + 'named/main.mjs', Project + PathDelim + 'named', 'a config beside the entry');
  Finds(Dir + 'app/lib/value.mjs'#0'x/main.mjs', Project, 'a directory that begins with a file''s name and has a NUL');
  Finds(Dir + 'named' + HIGH_SURROGATE + '/main.mjs', Project, 'a directory that is a project''s but for a surrogate');
  Finds('/no-project'#0'x/main.mjs', '', 'a directory with a NUL and no config above it');
  Finds('/no-project' + HIGH_SURROGATE + '/main.mjs', '', 'a directory with a surrogate and no config above it');
  WriteLn('ok   a malformed directory is no project');
end;

{ what a sandbox's module at a path with an unpaired surrogate names by './x': its own last name goes, whatever it
  holds, and the names above it stay, a '..' after the surrogate too (ADR 0372) }
procedure CheckMalformedSandboxModules;
const
  HIGH_SURROGATE = #$D800;
  ADDRESSES = '[import.meta.url, import.meta.resolve("./y.mjs"), import.meta.resolve("../y.mjs")].join(" ");';

  procedure Gives(Context: TGocciaSandboxContext; const Entry: string; const Expected: UnicodeString);
  var Engine: TGocciaEngine; R: TGocciaRunResult;
  begin
    Engine := WithRoot(Dir);
    try
      Engine.Sandbox := Context;
      Prepare(Engine);
      R := Engine.Run(Entry, ADDRESSES);
      Check(R.Ok and (R.ResultText = Expected), 'the module gave: ' + R.ErrorMessage + R.ResultText + ', not: ' + Expected);
    finally
      Engine.Free;
    end;
  end;

var Context: TGocciaSandboxContext;
begin
  Context := TGocciaSandboxContext.Create;
  try
    Gives(Context, '/dir/main.mjs', 'file:///dir/main.mjs file:///dir/y.mjs file:///y.mjs');
    Gives(Context, '/main.mjs', 'file:///main.mjs file:///y.mjs file:///y.mjs');
    Gives(Context, '/dir/bad' + HIGH_SURROGATE + '.mjs',
      'file:///dir/bad%EF%BF%BD.mjs file:///dir/y.mjs file:///y.mjs');
    Gives(Context, '/dir' + HIGH_SURROGATE + '/../main.mjs',
      'file:///dir%EF%BF%BD/../main.mjs file:///dir%EF%BF%BD/../y.mjs file:///dir%EF%BF%BD/../../y.mjs');
  finally
    Context.Free;
  end;
  WriteLn('ok   a relative specifier in a sandbox module at a malformed path keeps the names above it');
end;

procedure CheckTemplate;
var Template: TGocciaEngineTemplate;
begin
  Template := TGocciaEngineTemplate.Create(DefaultHostSettings);
  try
    CheckRefused(Template.NewEngine, STATIC_IMPORT, 'an import in an engine from a template', 'ProjectRoot', '--allow-read');
  finally
    Template.Free;
  end;
end;

begin
  Dir := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-module-read-'));
  Host := THost.Create;
  try
    try
      { the config the command-line programs find the project by: the engine does not look for one }
      WriteFile('goccia.json', '{}');
      WriteFile('app/lib/value.mjs', 'export const value = "inside";');
      WriteFile('outside/value.mjs', 'export const value = "outside";');
      WriteFile('app/globals.mjs', 'import { value } from "../outside/value.mjs"; export const fromConfig = value;');
      WriteFile('outside/globals.mjs', 'import { value } from "./value.mjs"; export const fromGlobals = value;');

      CheckRefused(TGocciaEngine.Create, STATIC_IMPORT, 'a static import with nothing set', 'ProjectRoot', '--allow-read');
      CheckRefused(TGocciaEngine.Create, LITERAL_IMPORT, 'a literal import() with nothing set', 'ProjectRoot', '--allow-read');
      CheckRefused(WithNoCapability, STATIC_IMPORT, 'an import with an empty capability set', 'ProjectRoot', '--allow-read');
      CheckRefused(TGocciaEngine.Create, COMPUTED_IMPORT, 'a computed import() with nothing set', 'allow gcRead for', '--allow-read');
      CheckLoads(WithRoot(Dir + 'app'), STATIC_IMPORT, 'a static import inside ProjectRoot');
      CheckLoads(WithRoot(Dir + 'app'), LITERAL_IMPORT, 'a literal import() inside ProjectRoot');
      CheckLoads(WithRoot(DiscoverProjectRoot(Dir + 'app/main.mjs')), STATIC_IMPORT, 'an import inside a discovered project');
      CheckRefused(WithRoot(Dir + 'app'), OUTSIDE_IMPORT, 'an import outside ProjectRoot', 'read capability', 'ProjectRoot');
      CheckRefused(WithRoot(Dir + 'app'), COMPUTED_IMPORT, 'a computed import() inside ProjectRoot', '--allow-read', 'ProjectRoot');
      CheckLoads(WithRead(Dir + 'app'), STATIC_IMPORT, 'a static import under a read grant');
      CheckLoads(WithRead(Dir + 'app'), COMPUTED_IMPORT, 'a computed import() under a read grant');
      CheckRefused(WithRead(Dir + 'app'), OUTSIDE_IMPORT, 'an import outside a read grant', 'ProjectRoot', '--allow-read');
      CheckRefusalNames;
      CheckHostModules;
      CheckConfigLoads;
      CheckRootProject;
    CheckMalformedProject;
      CheckMalformedSandboxModules;
      CheckTemplate;
      WriteLn('Module read default: passed');
    except
      on E: ECheckFailed do
      begin
        WriteLn(ErrOutput, 'FAIL ', E.Message);
        ExitCode := 1;
      end;
    end;
  finally
    Host.Free;
    RemoveTempTree(Dir);
  end;
end.
