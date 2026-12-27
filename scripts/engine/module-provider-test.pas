program ModuleProviderTest;

{ Modules an embedder supplies on first import (TGocciaEngine.DefineModuleProvider): a source answer and a bytecode
  answer link and keep one namespace; a module never imported never asks its provider; a bytecode file compiled under
  another profile is refused; a failed answer is asked again by a later import; registration follows the native
  modules' rules; registrations end with the engine; and an import() waits for a module whose provider answers that it
  comes later. Prints "Module providers: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.Instructions,
  Goccia.Modules,
  Goccia.VM;

type
  TProvider = class
  public
    Calls, NeverCalls, FailCalls, CycleCalls, DamagedCalls, SlowCalls: Integer;
    Source: UnicodeString;
    Bytecode: TBytes;
    { Nested: the engine and a manifest module it defines from inside its provider, during a run }
    Engine: TGocciaEngine;
    NestedManifest, GlobalsPath, SetupError: UnicodeString;
    function Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Never(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Fail(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Silent(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function ProvideDamaged(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Cyclic(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Nested(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Transitive(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function InjectsGlobals(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Slow(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function DefinesInStep(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function InjectsValues(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
  end;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ host:source answers with source text, host:bytecode and host:other with the bytecode file in Bytecode }
function TProvider.Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  Inc(Calls);
  if (ASpecifier = 'host:bytecode') or (ASpecifier = 'host:other') then
  begin
    AAnswer.Kind := mpaBytecode;
    AAnswer.Bytecode := Bytecode;
  end
  else
  begin
    AAnswer.Kind := mpaSource;
    AAnswer.Source := Source;
  end;
  Result := True;
end;

{ a source whose compile alone takes far longer than a few milliseconds on any machine: 200,000 statements in a
  block that never runs }
function TProvider.Slow(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Text: TStringBuilder;
  I: Integer;
begin
  Inc(SlowCalls);
  Text := TStringBuilder.Create;
  try
    Text.Append('let total = 0;'#10'if (globalThis.neverSet) {'#10);
    for I := 1 to 200000 do Text.Append('  total = total + 1;'#10);
    Text.Append('}'#10'export const ran = "yes";'#10);
    AAnswer.Kind := mpaSource;
    AAnswer.Source := Text.ToString;
  finally
    Text.Free;
  end;
  Result := True;
end;

function TProvider.Never(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  Inc(NeverCalls);
  AAnswer.Kind := mpaSource;
  AAnswer.Source := 'export const unused = true;';
  Result := True;
end;

{ fails with an error of its own, then answers }
function TProvider.Fail(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  Inc(FailCalls);
  if FailCalls = 1 then
  begin
    ThrowTypeError('the library is not installed');
    Exit(False);
  end;
  AAnswer.Kind := mpaSource;
  AAnswer.Source := 'export const installed = "yes";';
  Result := True;
end;

{ defines a manifest module synchronously (a setup call inside a run), then answers with Bytecode }
function TProvider.Nested(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Err: UnicodeString;
begin
  if not Engine.DefineModuleManifestVirtualModules(NestedManifest, Err) then
    raise Exception.Create('the nested manifest failed: ' + string(Err));
  AAnswer.Kind := mpaBytecode;
  AAnswer.Bytecode := Bytecode;
  Result := True;
end;

{ evaluates a module that imports the module whose import it is supplying, whose imports are still loading }
function TProvider.Transitive(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Namespace: TValue;
begin
  if EvaluateModuleNamespace('host:loop', Namespace) then
    raise Exception.Create('a graph still loading its imports was linked');
  Result := False;
end;

{ defines a module while a set-up step imports this one (a set-up call inside a set-up step), then answers }
function TProvider.DefinesInStep(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Err: UnicodeString;
begin
  Inc(Calls);
  if not Engine.DefineInlineVirtualModule('host:in-step=export const inner = 2;', '', Err) then
    SetupError := Err;
  AAnswer.Kind := mpaSource;
  AAnswer.Source := 'export const x = 1;';
  Result := True;
end;

{ injects a value the memory limit refuses to parse, then a plain text one, during a run, recording what each call
  answered in SetupError }
function TProvider.InjectsValues(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Big, Err: UnicodeString;
  I: Integer;
begin
  Inc(Calls);
  Big := '[';
  for I := 1 to 300000 do Big := Big + '[1],';
  Big := Big + '1]';
  Err := '';
  if Engine.InjectInlineGlobal('big', Big, Err) then SetupError := 'big accepted;'
  else if Pos('memory limit', Err) = 0 then SetupError := 'big: ' + Err + ';';
  Err := '';
  if not Engine.InjectInlineGlobal('plain', 'plain text', Err) then SetupError := SetupError + 'plain: ' + Err;
  AAnswer.Kind := mpaSource;
  AAnswer.Source := 'export const x = 1;';
  Result := True;
end;

{ tries InjectModuleGlobals inside the run, then answers }
function TProvider.InjectsGlobals(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Err: UnicodeString;
begin
  Err := '';
  if Engine.InjectModuleGlobals(GlobalsPath, Err) then
    SetupError := 'accepted'
  else
    SetupError := Err;
  AAnswer.Kind := mpaSource;
  AAnswer.Source := 'export const ready = true;';
  Result := True;
end;

function TProvider.ProvideDamaged(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  Inc(DamagedCalls);
  AAnswer.Kind := mpaBytecode;
  AAnswer.Bytecode := Bytecode;
  Result := True;
end;

{ loads a module that imports this same one while the provider runs: the first call sees that load refused and
  fails with it; later calls answer }
function TProvider.Cyclic(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Namespace: TValue;
begin
  Inc(CycleCalls);
  if CycleCalls = 1 then
  begin
    if EvaluateModuleNamespace('host:cycle-dependency', Namespace) then
      raise Exception.Create('a recursive load reached the module provider again');
    Exit(False);
  end;
  AAnswer.Kind := mpaSource;
  AAnswer.Source := 'export const answer = 42;';
  Result := True;
end;

function TProvider.Silent(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  Result := False;
end;

{ the bytecode file of ASource compiled as a module, for the address ASpecifier, by an engine of its own (one engine
  per thread at a time: before the engine under test exists); AOtherProfile flips one compatibility flag }
function CompileModule(const ASpecifier: string; const ASource: UnicodeString; AOtherProfile: Boolean): TBytes;
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
  Profile: TLangProfile;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    if AOtherProfile then
    begin
      Profile := Engine.Profile;
      Profile.WhileLoop := not Profile.WhileLoop;
      Engine.Profile := Profile;
    end;
    Check(Engine.CompileArtifact(ASpecifier, ASource, Result, R), 'compile failed: ' + R.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

procedure CheckProviders;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
  OtherBytecode, Saved: TBytes;
begin
  Provider := TProvider.Create;
  Provider.Source := 'import { twice } from "host:bytecode"; export const answer = twice(21);';
  Provider.Bytecode := CompileModule('host:bytecode', 'export const twice = (n) => n * 2;', False);
  OtherBytecode := CompileModule('host:other', 'globalThis.otherRan = true; export const x = 1;', True);
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskModule;

    // registration follows the native modules' rules
    Check(not Engine.DefineModuleProvider('/file.mjs', Provider.Provide, ErrorText) and
      (Pos('virtual address', ErrorText) > 0), 'a file name was accepted: ' + ErrorText);
    Check(not Engine.DefineModuleProvider('goccia:json5', Provider.Provide, ErrorText) and
      (Pos('goccia:', ErrorText) > 0), 'the runtime''s namespace was accepted: ' + ErrorText);
    Check(not Engine.DefineModuleProvider('host:none', nil, ErrorText) and (Pos('required', ErrorText) > 0),
      'a missing provider was accepted: ' + ErrorText);
    Check(Engine.DefineModuleProvider('host:source', Provider.Provide, ErrorText), ErrorText);
    Check(Engine.DefineModuleProvider('host:bytecode', Provider.Provide, ErrorText), ErrorText);
    Check(Engine.DefineModuleProvider('host:never', Provider.Never, ErrorText), ErrorText);
    Check(not Engine.DefineModuleProvider('host:source', Provider.Provide, ErrorText) and
      (Pos('already registered', ErrorText) > 0), 'a duplicate was accepted: ' + ErrorText);
    Check(not Engine.DefineInlineVirtualModule('host:source=export const value = 1;', '', ErrorText),
      'a source module replaced a provided module');
    Check(Engine.DefineInlineVirtualModule('host:inline=export const value = 1;', '', ErrorText), ErrorText);
    Check(not Engine.DefineModuleProvider('host:inline', Provider.Provide, ErrorText),
      'a provided module replaced a source module');

    // a source answer importing a bytecode answer: both link, one namespace each, each provider asked once
    RunResult := Engine.Run('/first.mjs',
      'import * as lib from "host:source"; import * as bc from "host:bytecode"; globalThis.firstLib = lib; ' +
      'globalThis.firstBc = bc; lib.answer + ":" + bc.twice(5);');
    Check(RunResult.Ok and (RunResult.ResultText = '42:10'),
      'the provided modules did not link: ' + RunResult.ResultText + RunResult.ErrorMessage);
    Check(Provider.Calls = 2, Format('the providers were asked %d times for two modules', [Provider.Calls]));
    RunResult := Engine.Run('/second.mjs',
      'import * as lib from "host:source"; const bc = await import("host:bytecode"); ' +
      '(globalThis.firstLib === lib) + ":" + (globalThis.firstBc === bc);');
    Check(RunResult.Ok and (RunResult.ResultText = 'true:true') and (Provider.Calls = 2),
      'a provided module''s namespace changed or its provider was asked again: ' + RunResult.ResultText +
      RunResult.ErrorMessage);
    Check(Provider.NeverCalls = 0, 'a module no script imported asked its provider');

    // no source phase and no typed lookup: the provider is not asked
    RunResult := Engine.Run('/source-phase.mjs', 'import source original from "host:never"; original;');
    Check(not RunResult.Ok and (RunResult.ErrorName = 'SyntaxError') and (Provider.NeverCalls = 0) and
      (Pos('Module source is not available for "host:never"', RunResult.ErrorText) > 0),
      'a source phase import asked a provider: ' + RunResult.ErrorText);
    RunResult := Engine.Run('/typed.mjs', 'import value from "host:never" with { type: "text" }; value;');
    Check(not RunResult.Ok and (Provider.NeverCalls = 0), 'a typed import asked a provider');

    // a failed answer fails the import with its error and is asked again by a later import
    Check(Engine.DefineModuleProvider('host:fails', Provider.Fail, ErrorText), ErrorText);
    RunResult := Engine.Run('/fails.mjs',
      'const first = await import("host:fails").then(() => "loaded", e => e instanceof TypeError && e.message); ' +
      'const second = await import("host:fails").then(m => m.installed, e => "failed again"); first + ":" + second;');
    Check(RunResult.Ok and (RunResult.ResultText = 'the library is not installed:yes') and (Provider.FailCalls = 2),
      'a failed answer was not reported or not asked again: ' + RunResult.ResultText + RunResult.ErrorMessage);
    Check(Engine.DefineModuleProvider('host:silent', Provider.Silent, ErrorText), ErrorText);
    RunResult := Engine.Run('/silent.mjs',
      'await import("host:silent").then(() => "loaded", e => e instanceof TypeError && e.message);');
    Check(RunResult.Ok and (Pos('The module provider for host:silent failed without an error', RunResult.ResultText) > 0),
      'a silent failure was not reported: ' + RunResult.ResultText + RunResult.ErrorMessage);

    // a load that reaches the provider's module while the provider runs is refused; a later import loads it once
    Check(Engine.DefineModuleProvider('host:cycle', Provider.Cyclic, ErrorText), ErrorText);
    Check(Engine.DefineInlineVirtualModule(
      'host:cycle-dependency=import { answer } from "host:cycle"; export const value = answer;', '', ErrorText),
      ErrorText);
    RunResult := Engine.Run('/cycle.mjs',
      'await import("host:cycle").then(() => "loaded", e => e instanceof TypeError && e.message);');
    Check(RunResult.Ok and (Pos('host:cycle is still being supplied', RunResult.ResultText) > 0) and
      (Provider.CycleCalls = 1), 'a recursive load was not refused: ' + RunResult.ResultText + RunResult.ErrorMessage);
    RunResult := Engine.Run('/cycle-retry.mjs',
      'import * as first from "host:cycle"; const second = await import("host:cycle"); (first === second) + ":" + first.answer;');
    Check(RunResult.Ok and (RunResult.ResultText = 'true:42') and (Provider.CycleCalls = 2),
      'a retried provider did not publish one module: ' + RunResult.ResultText + RunResult.ErrorMessage);

    // an answer whose compile the run's deadline stops is no refusal: the run ends as a timeout, and the next
    // import asks the provider again and loads the module
    Check(Engine.DefineModuleProvider('host:slow', Provider.Slow, ErrorText), ErrorText);
    Engine.TimeoutMs := 20;
    RunResult := Engine.Run('/slow.mjs', 'import { ran } from "host:slow"; ran;');
    Check(not RunResult.Ok and (RunResult.Aborted = gaTimeout) and (Provider.SlowCalls = 1),
      Format('a provided module compiled past the deadline did not end the run as a timeout (%d calls): ',
        [Provider.SlowCalls]) + RunResult.ErrorName + ': ' + RunResult.ErrorMessage);
    Engine.TimeoutMs := 0;
    RunResult := Engine.Run('/slow-again.mjs', 'import { ran } from "host:slow"; ran;');
    Check(RunResult.Ok and (RunResult.ResultText = 'yes') and (Provider.SlowCalls = 2),
      Format('a provided module the deadline stopped did not load again (%d calls): ', [Provider.SlowCalls]) +
      RunResult.ResultText + RunResult.ErrorMessage);

    // with module sources on, a provided module still has no source phase, even when the same entry evaluates it
    Engine.JSModuleSources := True;
    RunResult := Engine.Run('/mixed.mjs',
      'import source original from "host:never"; import { unused } from "host:never"; unused;');
    Check(not RunResult.Ok and (RunResult.ErrorName = 'SyntaxError'),
      'a provided module had a source phase: ' + RunResult.ErrorName + ': ' + RunResult.ErrorText);
    Engine.JSModuleSources := False;

    // an answer past the bytecode file bound is refused before it is copied
    Saved := Provider.Bytecode;
    SetLength(Provider.Bytecode, 64 * 1024 * 1024 + 1);
    Check(Engine.DefineModuleProvider('host:huge', Provider.ProvideDamaged, ErrorText), ErrorText);
    Provider.DamagedCalls := 0;
    RunResult := Engine.Run('/huge.mjs', 'const a = await import("host:huge").then(() => "loaded", e => e.message); ' +
      'const b = await import("host:huge").then(() => "loaded", e => e.message); a === b ? a : a + " / " + b;');
    Check(RunResult.Ok and (Pos('Cannot load bytecode module ''host:huge''', RunResult.ResultText) > 0) and
      (Pos('byte limit', RunResult.ResultText) > 0) and (Provider.DamagedCalls = 1),
      Format('an oversized answer was not refused once and kept (%d calls): ', [Provider.DamagedCalls]) +
      RunResult.ResultText);
    Provider.Bytecode := Saved;

    // a bytecode file compiled under another profile is refused before any of it runs, never compiled from source
    Provider.Bytecode := OtherBytecode;
    Check(Engine.DefineModuleProvider('host:other', Provider.Provide, ErrorText), ErrorText);
    RunResult := Engine.Run('/other.mjs',
      'const r = await import("host:other").then(() => "loaded", e => e.message); ' +
      'r + ":" + (globalThis.otherRan === true);');
    Check(RunResult.Ok and (Pos('Cannot load bytecode module ''host:other''', RunResult.ResultText) > 0) and
      (Pos('Bytecode compile profile does not match the engine', RunResult.ResultText) > 0) and
      (Pos(':false', RunResult.ResultText) > 0) and (Provider.Calls = 3),
      'a bytecode file of another profile was not refused: ' + RunResult.ResultText + RunResult.ErrorMessage);
    // damaged bytes are refused the same way
    SetLength(Provider.Bytecode, 8);
    Check(Engine.DefineModuleProvider('host:damaged', Provider.ProvideDamaged, ErrorText), ErrorText);
    RunResult := Engine.Run('/damaged.mjs',
      'await import("host:damaged").then(() => "loaded", e => e.message);');
    Check(RunResult.Ok and (Pos('Cannot load bytecode module ''host:damaged''', RunResult.ResultText) > 0),
      'damaged bytecode was not refused: ' + RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.Free;
    Provider.Free;
  end;
  // registrations end with their engine
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    RunResult := Engine.Run('/next.mjs', 'import "host:source";');
    Check(not RunResult.Ok, 'a provided module survived engine teardown');
  finally
    Engine.Free;
  end;
end;

{ a provider registered for a 256 KiB module holds nothing in the heap until an import asks it; the same source
  defined inline holds at least its text there (the measurement's own check) }
procedure CheckHeapCost;
const
  BIG = 256 * 1024;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  Before, Provided, Inline: Int64;
begin
  Provider := TProvider.Create;
  Provider.Source := 'export const text = "' + StringOfChar('x', BIG) + '";';
  Engine := TGocciaEngine.Create;
  try
    Check(Engine.PrepareHost(ErrorText), ErrorText);
    CollectMinor;
    CollectMajor;
    Before := HeapUsedBytes;
    Check(Engine.DefineModuleProvider('host:big', Provider.Provide, ErrorText), ErrorText);
    CollectMinor;
    CollectMajor;
    Provided := HeapUsedBytes - Before;
    Check(Engine.DefineInlineVirtualModule('host:big-inline=' + Provider.Source, '', ErrorText), ErrorText);
    CollectMinor;
    CollectMajor;
    Inline := HeapUsedBytes - Before - Provided;
    Check(Inline >= BIG, Format('an inline 256 KiB module held only %d bytes: the measurement sees nothing', [Inline]));
    Check(Provided < 4096, Format('a provider registration held %d bytes of the heap', [Provided]));
    Check(Provider.Calls = 0, 'a registration asked its provider');
  finally
    Engine.Free;
    Provider.Free;
  end;
end;

{ a globals module the engine imports during setup, before any run, checks a provided bytecode file's profile too }
procedure CheckSetupImport;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
  Path: string;
  Lines: TStringList;
begin
  Provider := TProvider.Create;
  Provider.Bytecode := CompileModule('host:other', 'globalThis.otherRan = true; export const x = 1;', True);
  Path := IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(ParamStr(0)))) + 'provider-setup-globals.mjs';
  Lines := TStringList.Create;
  Engine := TGocciaEngine.Create;
  try
    Lines.Text := 'import { x } from "host:other"; export const fromSetup = x;';
    Lines.SaveToFile(Path);
    Engine.ResultForm := grfString;
    Check(Engine.DefineModuleProvider('host:other', Provider.Provide, ErrorText), ErrorText);
    Check(not Engine.InjectModuleGlobals(UnicodeString(Path), ErrorText) and
      (Pos('Bytecode compile profile does not match the engine', ErrorText) > 0),
      'a setup import took another profile''s bytecode: ' + ErrorText);
    RunResult := Engine.Run('/after-setup.js', 'globalThis.otherRan === true;');
    Check(RunResult.Ok and (RunResult.ResultText = 'false'), 'another profile''s bytecode ran during setup');
  finally
    Engine.Free;
    Provider.Free;
    Lines.Free;
    DeleteFile(Path);
  end;
end;

{ a config's JavaScript manifest imports a provided module during setup: another profile's file is refused there too }
procedure CheckConfigSetupImport;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
  Dir, Manifest, Config: string;
  Lines: TStringList;
begin
  Provider := TProvider.Create;
  Provider.Bytecode := CompileModule('host:other', 'globalThis.otherRan = true; export const x = 1;', True);
  Dir := IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(ParamStr(0))));
  Manifest := Dir + 'provider-config-manifest.mjs';
  Config := Dir + 'provider-config.json';
  Lines := TStringList.Create;
  Engine := TGocciaEngine.Create;
  try
    Lines.Text := 'import { x } from "host:other"; export default { "host:from-config": { content: "export default 1;" } };';
    Lines.SaveToFile(Manifest);
    Lines.Text := '{ "modules": "./provider-config-manifest.mjs" }';
    Lines.SaveToFile(Config);
    Engine.ResultForm := grfString;
    Check(Engine.DefineModuleProvider('host:other', Provider.Provide, ErrorText), ErrorText);
    Check(not Engine.DefineConfigVirtualModules(UnicodeString(Config), ErrorText) and
      (Pos('Bytecode compile profile does not match the engine', ErrorText) > 0),
      'a config''s manifest took another profile''s bytecode: ' + ErrorText);
    RunResult := Engine.Run('/after-config.js', 'globalThis.otherRan === true;');
    Check(RunResult.Ok and (RunResult.ResultText = 'false'), 'another profile''s bytecode ran during config setup');
  finally
    Engine.Free;
    Provider.Free;
    Lines.Free;
    DeleteFile(Manifest);
    DeleteFile(Config);
  end;
end;

{ a provider that makes a setup call during a run (DefineModuleManifestVirtualModules) leaves the run's check in
  force: its answer of another profile's file is still refused }
procedure CheckNestedSetup;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
  Manifest: string;
  Lines: TStringList;
begin
  Provider := TProvider.Create;
  Provider.Bytecode := CompileModule('host:nested', 'globalThis.otherRan = true; export const x = 1;', True);
  Manifest := IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(ParamStr(0)))) + 'provider-nested-manifest.mjs';
  Lines := TStringList.Create;
  Engine := TGocciaEngine.Create;
  { a set-up call made during a run is part of the run, so its file is judged as the run's }
  Engine.ProjectRoot := ExtractFileDir(Manifest);
  try
    Lines.Text := 'export default { "host:from-nested": { content: "export default 1;" } };';
    Lines.SaveToFile(Manifest);
    Provider.Engine := Engine;
    Provider.NestedManifest := UnicodeString(Manifest);
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskModule;
    Check(Engine.DefineModuleProvider('host:nested', Provider.Nested, ErrorText), ErrorText);
    RunResult := Engine.Run('/nested.mjs',
      'const r = await import("host:nested").then(() => "loaded", e => e.message); r + ":" + (globalThis.otherRan === true);');
    Check(RunResult.Ok and (Pos('Bytecode compile profile does not match the engine', RunResult.ResultText) > 0) and
      (Pos(':false', RunResult.ResultText) > 0),
      'a setup call inside a provider dropped the run''s check: ' + RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.Free;
    Provider.Free;
    Lines.Free;
    DeleteFile(Manifest);
  end;
end;

{ a provider that defines a module while a globals module imports its own (a set-up step inside a set-up step) leaves
  the globals module under the run's limits: the loop after the import still ends at the timeout, which names the
  globals module (ADR 0367) }
procedure CheckSetUpStepInStep;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
  Path: string;
  Lines: TStringList;
begin
  Provider := TProvider.Create;
  Path := IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(ParamStr(0)))) + 'provider-step-globals.mjs';
  Lines := TStringList.Create;
  Engine := TGocciaEngine.Create;
  try
    Lines.Text := 'import { x } from "host:step"; export const fromStep = x;' + LineEnding +
      'for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: false }) }) }) {}';
    Lines.SaveToFile(Path);
    Provider.Engine := Engine;
    Engine.ResultForm := grfString;
    Engine.TimeoutMs := 300;
    Check(Engine.DefineModuleProvider('host:step', Provider.DefinesInStep, ErrorText), ErrorText);
    ErrorText := '';
    Check(not Engine.InjectModuleGlobals(UnicodeString(Path), ErrorText) and (Engine.SetupAborted = gaTimeout),
      'a set-up call inside a globals module''s import took its timeout away: ' + ErrorText);
    Check((Provider.Calls = 1) and (Provider.SetupError = ''),
      'the provider did not define its module during the step: ' + Provider.SetupError);
    Check(Engine.SetupAbortFile = UnicodeString(ExpandFileName(Path)),
      'the spent timeout named ' + Engine.SetupAbortFile + ', not the globals module');
    // the step's limits are disarmed after it: a run gets its own
    Engine.TimeoutMs := 0;
    RunResult := Engine.Run('/after-step.js', '1 + 1;');
    Check(RunResult.Ok and (RunResult.ResultText = '2'), 'a run after the step failed: ' + RunResult.ErrorMessage);
  finally
    Engine.Free;
    Provider.Free;
    Lines.Free;
    DeleteFile(Path);
  end;
end;

{ a value the memory limit refused to parse inside a run (a set-up step under the run's limits) fails that call
  alone: the next value the provider injects is text again, not refused with it }
procedure CheckRefusedValueInRun;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
begin
  Provider := TProvider.Create;
  Engine := TGocciaEngine.Create;
  try
    Provider.Engine := Engine;
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskModule;
    Engine.MaxMemory := 8 * 1024 * 1024;
    Check(Engine.DefineModuleProvider('host:values', Provider.InjectsValues, ErrorText), ErrorText);
    RunResult := Engine.Run('/values.mjs', 'import { x } from "host:values"; typeof globalThis.big + ":" + plain;');
    Check((Provider.Calls = 1) and (Provider.SetupError = ''), 'a refused value inside a run: ' + Provider.SetupError);
    Check(RunResult.Ok and (RunResult.ResultText = 'undefined:plain text'),
      'the run after a refused value: ' + RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.Free;
    Provider.Free;
  end;
end;

{ a set-up step between a test file's entry and its suites runs under the suites' limits: it does not disarm them,
  so the endless test still ends at the timeout }
procedure CheckStepBeforeSuites;
var
  Engine: TGocciaEngine;
  ErrorText, Report: UnicodeString;
  RunResult: TGocciaRunResult;
  Aborted: TGocciaAbort;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    Engine.TestMode := True;
    Engine.TimeoutMs := 1000;
    Check(Engine.PrepareHost(ErrorText), ErrorText);
    Check(InstallTestingAPI(ErrorText), ErrorText);
    RunResult := Engine.Run('/endless.test.mjs', 'const endless = { [Symbol.iterator]: () => ({ next: () => ' +
      '({ done: false }) }) }; test("ends", () => { for (const _ of endless); });');
    Check(RunResult.Ok, 'the test file: ' + RunResult.ErrorMessage);
    Check(Engine.InjectInlineGlobal('between', '1', ErrorText), 'the step between: ' + ErrorText);
    Check(not Engine.RunTests(Report, ErrorText, Aborted) and (Aborted = gaTimeout),
      'a step between a test file and its suites dropped their timeout: ' + ErrorText + Report);
  finally
    Engine.Free;
  end;
end;

{ a provider that evaluates a module importing the graph it is supplying a dependency of gets a load error, not a
  fault; an ordinary cycle still loads }
procedure CheckTransitiveLoad;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
begin
  Provider := TProvider.Create;
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskModule;
    Check(Engine.DefineModuleProvider('host:dep', Provider.Transitive, ErrorText), ErrorText);
    Check(Engine.DefineInlineVirtualModule('host:parent=import "host:dep"; export const parent = 1;', '', ErrorText),
      ErrorText);
    Check(Engine.DefineInlineVirtualModule('host:loop=import { parent } from "host:parent"; export const loop = parent;',
      '', ErrorText), ErrorText);
    Check(Engine.DefineInlineVirtualModule('host:a=import { b } from "host:b"; export const a = 1; export const viaB = () => b;',
      '', ErrorText), ErrorText);
    Check(Engine.DefineInlineVirtualModule('host:b=import { a } from "host:a"; export const b = 2; export const viaA = () => a;',
      '', ErrorText), ErrorText);
    RunResult := Engine.Run('/transitive.mjs',
      'await import("host:parent").then(() => "loaded", e => e instanceof TypeError && e.message);');
    Check(RunResult.Ok and (Pos('is still loading its imports', RunResult.ResultText) > 0),
      'a graph still loading its imports was not refused: ' + RunResult.ResultText + RunResult.ErrorMessage);
    RunResult := Engine.Run('/cycle-ok.mjs', 'import { a, viaB } from "host:a"; import { b, viaA } from "host:b"; ' +
      'a + viaB() + b + viaA();');
    Check(RunResult.Ok and (RunResult.ResultText = '6'), 'an ordinary cycle did not load: ' + RunResult.ResultText +
      RunResult.ErrorMessage);
  finally
    Engine.Free;
    Provider.Free;
  end;
end;

{ InjectModuleGlobals inside a run (from a provider) is refused before it changes anything: the run's instruction
  cap still ends it }
procedure CheckGlobalsInsideRun;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
  Path: string;
  Lines: TStringList;
begin
  Provider := TProvider.Create;
  Path := IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(ParamStr(0)))) + 'provider-run-globals.mjs';
  Lines := TStringList.Create;
  Engine := TGocciaEngine.Create;
  try
    Lines.Text := 'export const injected = true;';
    Lines.SaveToFile(Path);
    Provider.Engine := Engine;
    Provider.GlobalsPath := UnicodeString(Path);
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskModule;
    Engine.MaxInstructions := 5000000;
    Check(Engine.DefineModuleProvider('host:injects', Provider.InjectsGlobals, ErrorText), ErrorText);
    RunResult := Engine.Run('/globals-inside.mjs', 'import { ready } from "host:injects"; ' +
      'const forever = { [Symbol.iterator]() { return { next: () => ({ value: 1, done: false }) }; } }; ' +
      'for (const x of forever) {} ready;');
    Check(Pos('cannot be called while the engine runs an entry', Provider.SetupError) > 0,
      'InjectModuleGlobals inside a run was not refused: ' + Provider.SetupError);
    Check(RunResult.Aborted = gaInstructionLimit, Format('the run lost its instruction cap (abort %d) %s',
      [Ord(RunResult.Aborted), RunResult.ErrorMessage]));
  finally
    Engine.Free;
    Provider.Free;
    Lines.Free;
    DeleteFile(Path);
  end;
end;

{ setup imports follow the engine's JSModuleSources, as its runs do, and leave the setting they found }
procedure CheckSetupModuleSources;
var
  Engine: TGocciaEngine;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
  Path: string;
  Lines: TStringList;
begin
  Path := IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(ParamStr(0)))) + 'provider-source-globals.mjs';
  Lines := TStringList.Create;
  Engine := TGocciaEngine.Create;
  try
    Lines.Text := 'import source plain from "host:plain"; export const sourceKind = typeof plain;';
    Lines.SaveToFile(Path);
    Engine.ResultForm := grfString;
    Engine.JSModuleSources := True;
    Check(Engine.DefineInlineVirtualModule('host:plain=export const v = 1;', '', ErrorText), ErrorText);
    Check(Engine.InjectModuleGlobals(UnicodeString(Path), ErrorText),
      'a setup import did not follow JSModuleSources: ' + ErrorText);
    Check(not JSModuleSourcesEnabled, 'setup left module sources on');
    RunResult := Engine.Run('/kind.js', 'sourceKind;');
    Check(RunResult.Ok and (RunResult.ResultText = 'object'), 'the source phase value was not kept: ' +
      RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.Free;
    Lines.Free;
    DeleteFile(Path);
  end;
end;

{ the hash a bytecode record keeps is its file's: the same bytes in another engine give the same hash, other code
  under the same specifier another (a heap snapshot's restore compares them) }
function RecordHash(const ABytecode: TBytes): QWord;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText, RecordPath: UnicodeString;
  RunResult: TGocciaRunResult;
  I: Integer;
  Tpl: PFuncTemplate;
  Hash: QWord;
begin
  Result := 0;
  Provider := TProvider.Create;
  Provider.Bytecode := ABytecode;
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    Check(Engine.DefineModuleProvider('host:bytecode', Provider.Provide, ErrorText), ErrorText);
    RunResult := Engine.Run('/hash.mjs', 'import "host:bytecode";');
    Check(RunResult.Ok, 'the hashed module did not load: ' + RunResult.ErrorMessage);
    I := 0;
    while ModuleTemplateAt(I, RecordPath, Tpl, Hash) do
    begin
      if RecordPath = 'host:bytecode' then Result := Hash;
      Inc(I);
    end;
  finally
    Engine.Free;
    Provider.Free;
  end;
end;

procedure CheckRecordHash;
var
  First, Second: TBytes;
  H1, H2, H3: QWord;
begin
  First := CompileModule('host:bytecode', 'export const twice = (n) => n * 2;', False);
  Second := CompileModule('host:bytecode', 'export const twice = (n) => n + n;', False);
  H1 := RecordHash(First);
  H2 := RecordHash(Second);
  H3 := RecordHash(First);
  Check((H1 <> 0) and (H1 = H3) and (H1 <> H2),
    Format('bytecode record hashes do not follow the file: %u, %u, %u', [H1, H2, H3]));
end;

{ a Bare engine (no host modules of its own) takes provided modules too }
procedure CheckBare;
var
  Engine: TGocciaEngine;
  Provider: TProvider;
  ErrorText: UnicodeString;
  RunResult: TGocciaRunResult;
begin
  Provider := TProvider.Create;
  Provider.Source := 'export const answer = 42;';
  Engine := TGocciaEngine.Create;
  try
    Engine.Bare := True;
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskModule;
    Check(Engine.DefineModuleProvider('host:source', Provider.Provide, ErrorText), ErrorText);
    RunResult := Engine.Run('/bare.mjs', 'import { answer } from "host:source"; answer;');
    Check(RunResult.Ok and (RunResult.ResultText = '42') and (Provider.Calls = 1),
      'a Bare engine did not load a provided module: ' + RunResult.ResultText + RunResult.ErrorMessage);
  finally
    Engine.Free;
    Provider.Free;
  end;
end;

var
  { the engine and the arrived modules of the natives below }
  PreloadingEngine: TGocciaEngine;
  ArrivedModules: TStringList;

{ arrived(specifier): whether the module is there }
function ArrivedNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
begin
  ARes := MkBool(ArrivedModules.IndexOf(string(StrToUnicode(StrOf(AArgs[1])))) >= 0);
  Result := True;
end;

{ bring(specifier): the module arrives now }
function BringNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
begin
  ArrivedModules.Add(string(StrToUnicode(StrOf(AArgs[1]))));
  PreloadingEngine.ResumeImports;
  ARes := VUndefined;
  Result := True;
end;

{ preload(specifier): TGocciaEngine.PreloadModule }
function PreloadNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
begin
  ARes := PreloadingEngine.PreloadModule(StrToUnicode(StrOf(AArgs[1])));
  Result := True;
end;

type
  { modules that arrive over time: a provider that answers "later" for the sources that are not in Arrived yet, and the
    work source that brings them, one more key of Arrivals each time the event loop waits. With Serves it brings every
    module it was asked for by then instead, as a server does that all requests of a round trip reach at once. }
  TLaterWork = class(TGocciaEmbedderWork)
  public
    Engine: TGocciaEngine;
    Sources, Arrivals, Arrived, Asked: TStringList;
    { asks in all, the times modules arrived, and the keys asked for when the first one did }
    Asks, Rounds: Integer;
    FirstWave: string;
    { collect garbage before the imports try again }
    Serves, Collects: Boolean;
    { how long a pump goes on after it resumed them }
    LingersMs: Cardinal;
    { a module answered as this bytecode file }
    PackedKey: UnicodeString;
    PackedBytes: TBytes;
    constructor Create(AEngine: TGocciaEngine);
    destructor Destroy; override;
    procedure DefineNatives;
    procedure Define(const AKey, ASource: UnicodeString);
    procedure Bring(const AKeys: array of string);
    function Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    function Mark: QWord; override;
    procedure DiscardFrom(AMark: QWord); override;
    function HasPending: Boolean; override;
    function Pump(ATimeoutMs: Cardinal): Boolean; override;
    procedure Discard; override;
  end;

constructor TLaterWork.Create(AEngine: TGocciaEngine);
begin
  inherited Create;
  Engine := AEngine;
  Sources := TStringList.Create;
  Arrivals := TStringList.Create;
  Arrived := TStringList.Create;
  Asked := TStringList.Create;
end;

destructor TLaterWork.Destroy;
begin
  Sources.Free;
  Arrivals.Free;
  Arrived.Free;
  Asked.Free;
  inherited;
end;

{ preload(), arrived() and bring() as globals of this work's engine }
procedure TLaterWork.DefineNatives;

  procedure DefineGlobal(const AName: UnicodeString; AFunction: TNativeFn);
  begin
    PushRoot(NewNativeFunction(AFunction, AName, 1));
    Check(DefineOwn(GlobalObj, AtomOf(AName), RootAt(TempTop - 1), pfDefault), 'define ' + AName);
    PopRoots(1);
  end;

begin
  PreloadingEngine := Engine;
  ArrivedModules := Arrived;
  DefineGlobal('preload', PreloadNative);
  DefineGlobal('arrived', ArrivedNative);
  DefineGlobal('bring', BringNative);
end;

{ an ASource starting with ! is a module that cannot be had, with the rest as its error; one starting with @ has its
  provider evaluate the module the rest names before it answers }
procedure TLaterWork.Define(const AKey, ASource: UnicodeString);
var
  ErrorText: UnicodeString;
begin
  Sources.Values[string(AKey)] := string(ASource);
  Check(Engine.DefineModuleProvider(AKey, Provide, ErrorText), ErrorText);
end;

procedure TLaterWork.Bring(const AKeys: array of string);
var
  I: Integer;
begin
  Arrivals.Clear;
  Asked.Clear;
  Asks := 0;
  Rounds := 0;
  FirstWave := '';
  for I := 0 to High(AKeys) do Arrivals.Add(AKeys[I]);
end;

function TLaterWork.Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Text: UnicodeString;
  Namespace: TValue;
begin
  Inc(Asks);
  if Asked.IndexOf(string(ASpecifier)) < 0 then Asked.Add(string(ASpecifier));
  if Arrived.IndexOf(string(ASpecifier)) < 0 then
  begin
    if Serves and (Arrivals.IndexOf(string(ASpecifier)) < 0) then Arrivals.Add(string(ASpecifier));
    AAnswer.Kind := mpaLater;
    Exit(True);
  end;
  Text := UnicodeString(Sources.Values[string(ASpecifier)]);
  if (Text <> '') and (Text[1] = '!') then Exit(ThrowTypeError(Copy(Text, 2, MaxInt)));
  if (Text <> '') and (Text[1] = '@') and not EvaluateModuleNamespace(Copy(Text, 2, MaxInt), Namespace) then Exit(False);
  if ASpecifier = PackedKey then
  begin
    AAnswer.Kind := mpaBytecode;
    AAnswer.Bytecode := PackedBytes;
    Exit(True);
  end;
  AAnswer.Kind := mpaSource;
  AAnswer.Source := Text;
  Result := True;
end;

function TLaterWork.Mark: QWord;
begin
  Result := 0;
end;

procedure TLaterWork.DiscardFrom(AMark: QWord);
begin
end;

function TLaterWork.HasPending: Boolean;
begin
  Result := Arrivals.Count > 0;
end;

function TLaterWork.Pump(ATimeoutMs: Cardinal): Boolean;
begin
  Result := True;
  if (ATimeoutMs = 0) or (Arrivals.Count = 0) then Exit;
  if FirstWave = '' then FirstWave := Asked.CommaText;
  repeat
    Arrived.Add(Arrivals[0]);
    Arrivals.Delete(0);
  until not Serves or (Arrivals.Count = 0);
  Inc(Rounds);
  if Collects then
  begin
    CollectMinor;
    CollectMajor;
  end;
  Check(Engine.ImportsWaiting, 'no import waits for ' + UnicodeString(Arrived[Arrived.Count - 1]));
  Engine.ResumeImports;
  if LingersMs > 0 then Sleep(LingersMs);
end;

procedure TLaterWork.Discard;
begin
  Arrivals.Clear;
end;

{ an import() waits for the modules of its graph a provider answers "later" for: every module that can be named is asked
  for before any arrives, each evaluates once and in the usual order, and what cannot wait fails instead }
procedure CheckLater;
var
  Engine: TGocciaEngine;
  Work: TLaterWork;
  R: TGocciaRunResult;
  I: Integer;
  Started: QWord;
  PackedModule: TBytes;
begin
  // (a thread runs one engine at a time)
  PackedModule := CompileModule('host:packed', 'import { b } from "host:b"; export const packed = b + 1;', False);
  Engine := TGocciaEngine.Create;
  Work := TLaterWork.Create(Engine);
  try
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskModule;
    Engine.SetHostWork(Work);
    Work.DefineNatives;
    Work.Collects := True;

    // a graph with a shared module and a cycle, one module at a time
    Work.Define('host:root', 'import { a } from "host:a"; import { b } from "host:b"; log("root"); export const answer = a + b;');
    Work.Define('host:a', 'import { shared } from "host:shared"; log("a"); export const a = shared;');
    Work.Define('host:b', 'import { shared } from "host:shared"; import "host:root"; log("b"); export const b = shared + 2;');
    Work.Define('host:shared', 'log("shared"); await null; export const shared = 20;');
    Work.Bring(['host:root', 'host:b', 'host:a', 'host:shared']);
    R := Engine.Run('/graph.mjs', 'globalThis.order = []; globalThis.log = (name) => { order.push(name); }; ' +
      'const both = await Promise.all([import("host:root"), import("host:root"), import("host:b")]); ' +
      'both[0].answer + ":" + (both[0] === both[1]) + ":" + both[2].b + ":" + order;');
    Check(R.Ok and (R.ResultText = '42:true:22:shared,a,b,root'),
      'a graph whose modules came later did not load: ' + R.ResultText + R.ErrorMessage);
    Check(not Engine.ImportsWaiting, 'an import still waits after its modules arrived');
    Check(Work.FirstWave = 'host:root,host:b', 'the first modules asked for were ' + UnicodeString(Work.FirstWave));

    // the modules one module names are all asked for before the first arrives
    Work.Define('host:wide', 'import "host:w1"; import "host:w2"; export { w3 } from "host:w3";');
    for I := 1 to 3 do
      Work.Define('host:w' + IntToStr(I), 'export const w' + IntToStr(I) + ' = ' + IntToStr(I) + ';');
    Work.Arrived.Add('host:wide');
    Work.Bring(['host:w3', 'host:w1', 'host:w2']);
    R := Engine.Run('/wide.mjs', '(await import("host:wide")).w3;');
    Check(R.Ok and (R.ResultText = '3'), 'a module''s later requests did not load: ' + R.ResultText + R.ErrorMessage);
    Check(Work.FirstWave = 'host:wide,host:w1,host:w2,host:w3',
      'the requests of one module were not asked for together: ' + UnicodeString(Work.FirstWave));

    // a ladder of modules that each import the two below: each attempt walks a module once
    for I := 1 to 40 do
    begin
      Work.Define('host:left' + IntToStr(I), 'import "host:left' + IntToStr(I - 1) + '"; import "host:right' +
        IntToStr(I - 1) + '"; export const top = ' + IntToStr(I) + ';');
      Work.Define('host:right' + IntToStr(I), 'import "host:left' + IntToStr(I - 1) + '"; import "host:right' +
        IntToStr(I - 1) + '";');
      Work.Arrived.Add('host:left' + IntToStr(I));
      Work.Arrived.Add('host:right' + IntToStr(I));
    end;
    Work.Define('host:left0', '');
    Work.Define('host:right0', '');
    Work.Bring(['host:left0', 'host:right0']);
    Started := GetTickCount64;
    R := Engine.Run('/ladder.mjs', '(await import("host:left40")).top;');
    Check(R.Ok and (R.ResultText = '40'), 'the ladder did not load: ' + R.ResultText + R.ErrorMessage);
    Check(Work.Asks < 200, Format('the ladder''s 82 modules were asked for %d times', [Work.Asks]));
    Check(GetTickCount64 - Started < 5000, 'the ladder took too long');

    // a graph takes as many round trips as it is deep, however many modules it has
    for I := 1 to 3 do
    begin
      Work.Define('host:branch' + IntToStr(I), 'import "host:leaf' + IntToStr(I) + '"; import "host:leaf' +
        IntToStr(I + 1) + '";');
      Work.Define('host:leaf' + IntToStr(I), '');
    end;
    Work.Define('host:leaf4', '');
    Work.Define('host:tree', 'import "host:branch1"; import "host:branch2"; import "host:branch3"; export const t = 8;');
    Work.Bring([]);
    Work.Serves := True;
    R := Engine.Run('/tree.mjs', '(await import("host:tree")).t;');
    Work.Serves := False;
    Check(R.Ok and (R.ResultText = '8'), 'the tree did not load: ' + R.ResultText + R.ErrorMessage);
    Check(Work.Rounds = 3, Format('a graph three modules deep took %d round trips', [Work.Rounds]));

    // a module that cannot be had fails the import at once, while another is still on its way; once that one is there
    // too, an import of a part that does not need the missing module loads
    Work.Define('host:partial', 'import "host:gone"; import { late } from "host:late"; export const p = late;');
    Work.Define('host:gone', '!the server has no such module');
    Work.Define('host:late', 'export const late = "late";');
    Work.Arrived.Add('host:partial');
    Work.Bring(['host:gone', 'host:late']);
    R := Engine.Run('/partial.mjs', 'const first = await import("host:partial").catch((e) => e.message + ":" + ' +
      'arrived("host:late")); const second = await import("host:late"); first + ":" + second.late;');
    Check(R.Ok and (R.ResultText = 'the server has no such module:false:late'),
      'a module that cannot be had did not fail its import: ' + R.ResultText + R.ErrorMessage);

    // the same when the module that waits is asked for first
    Work.Define('host:partial-too', 'import "host:later-still"; import "host:gone";');
    Work.Define('host:later-still', '');
    Work.Arrived.Add('host:partial-too');
    Work.Bring([]);
    R := Engine.Run('/partial-too.mjs', 'await import("host:partial-too").catch((e) => e.message + ":" + ' +
      'arrived("host:later-still"));');
    Check(R.Ok and (R.ResultText = 'the server has no such module:false'),
      'a wait before an error hid it: ' + R.ResultText + R.ErrorMessage);

    // a bytecode answer that came later
    Work.PackedKey := 'host:packed';
    Work.PackedBytes := PackedModule;
    Work.Define('host:packed', '');
    Work.Bring(['host:packed']);
    R := Engine.Run('/packed.mjs', '(await import("host:packed")).packed;');
    Check(R.Ok and (R.ResultText = '23') and (Work.Rounds = 1),
      'a bytecode module that came later: ' + R.ResultText + R.ErrorMessage);

    // import.defer() and an export * of a later module
    Work.Define('host:star', 'export * from "host:starred"; export const own = 1;');
    Work.Define('host:starred', 'log("starred"); export const other = 2;');
    Work.Bring(['host:star', 'host:starred']);
    R := Engine.Run('/defer.mjs', 'order.length = 0; const ns = await import.defer("host:star"); ' +
      'const before = order.length; before + ":" + (ns.own + ns.other) + ":" + order;');
    Check(R.Ok and (R.ResultText = '0:3:starred'), 'import.defer() did not wait: ' + R.ResultText + R.ErrorMessage);

    // PreloadModule fetches a graph and runs none of it, a module with a top-level await included; an import() runs it
    Work.Define('host:entry', 'import "host:awaits"; log("entry"); export const e = 1;');
    Work.Define('host:awaits', 'log("awaits"); await null;');
    Work.Bring(['host:entry', 'host:awaits']);
    R := Engine.Run('/preload.mjs', 'order.length = 0; const nothing = await preload("host:entry"); ' +
      'const before = order.length; await import("host:entry"); ' +
      'const failed = await preload("host:gone").catch((e) => e.message); ' +
      'nothing + ":" + before + ":" + order + ":" + failed;');
    Check(R.Ok and (R.ResultText = 'undefined:0:awaits,entry:the server has no such module'),
      'a preloaded graph ran early or not at all: ' + R.ResultText + R.ErrorMessage);
    Check(Work.Asked.CommaText = 'host:entry,host:awaits,host:gone', 'an import asked again for what was preloaded: ' +
      UnicodeString(Work.Asked.CommaText));

    // a module of a cycle whose other member waits is not preloaded before that member's modules are there
    Work.Define('host:p', 'import "host:r"; import "host:q"; log("p");');
    Work.Define('host:r', 'import "host:p"; log("r");');
    Work.Define('host:q', 'log("q");');
    Work.Arrived.Add('host:p');
    Work.Arrived.Add('host:r');
    Work.Bring(['host:q']);
    R := Engine.Run('/preload-cycle.mjs', 'order.length = 0; await Promise.all([import("host:p"), ' +
      'preload("host:r").then(() => { log("preloaded"); })]); String(order);');
    Check(R.Ok and (R.ResultText = 'r,q,p,preloaded'),
      'a cycle was preloaded without all of its modules: ' + R.ResultText + R.ErrorMessage);

    // a module that came later runs in the async context its import() was called in
    Work.Define('host:context', 'export const seen = store.getStore();');
    Work.Bring(['host:context']);
    R := Engine.Run('/context.mjs', 'import { AsyncLocalStorage } from "node:async_hooks"; ' +
      'globalThis.store = new AsyncLocalStorage(); (await store.run("mine", () => import("host:context"))).seen;');
    Check(R.Ok and (R.ResultText = 'mine'), 'a later module''s async context: ' + R.ResultText + R.ErrorMessage);

    // nothing brings the module an entry imports: the run fails with an error that names it (late-modules-test has the
    // rest)
    Work.Define('host:never-there', 'export const n = 1;');
    Work.Bring([]);
    R := Engine.Run('/static.mjs', 'import { n } from "host:never-there"; n;');
    Check(not R.Ok and
      (Pos('The module ''host:never-there'' never came, and nothing is left that could supply it', R.ErrorText) > 0),
      'a static import of a later module: ' + R.ErrorName + ': ' + R.ErrorText);
    Check(R.ErrorName = 'RuntimeError', 'a static import of a later module is a ' + R.ErrorName);

    // nor can a load that starts inside a host callback, even while an import() is under way
    Work.Define('host:nests', '@host:never-there');
    Work.Arrived.Add('host:nests');
    R := Engine.Run('/nests.mjs', 'await import("host:nests").catch((e) => e.name + ": " + e.message);');
    Check(R.Ok and (R.ResultText = 'TypeError: The module ''host:never-there'' comes later, and nothing ' +
      'can wait for it here') and not Engine.ImportsWaiting,
      'a load inside a provider: ' + R.ResultText + R.ErrorMessage);

    // nobody brings the module: the run ends as one that waits for nothing, and its import is dropped
    R := Engine.Run('/unanswered.mjs', 'await import("host:never-there");');
    Check(not R.Ok and (R.Aborted = gaNone) and (Pos('did not settle', R.ErrorText) > 0),
      'an import nothing resumes: ' + R.ErrorName + ': ' + R.ErrorText);
    Check(not Engine.ImportsWaiting, 'a failed run left its waiting import');
    Work.Arrived.Add('host:never-there');
    R := Engine.Run('/answered.mjs', '(await import("host:never-there")).n;');
    Check(R.Ok and (R.ResultText = '1'), 'a module that came after its run did not load: ' + R.ResultText + R.ErrorMessage);

    // an import nothing awaited outlives a run that succeeded: resumed between runs, it goes on in the next, as a part
    // of that run
    Work.Define('host:between', 'globalThis.between = "ran";');
    Work.Define('host:between-too', '!it never came');
    R := Engine.Run('/leaves.mjs', 'import("host:between"); import("host:between-too").catch((e) => { ' +
      'globalThis.failed = e.message; }); 1;');
    Check(R.Ok and Engine.ImportsWaiting, 'a run that succeeded dropped its waiting imports: ' + R.ErrorMessage);
    Work.Arrived.Add('host:between');
    Work.Arrived.Add('host:between-too');
    Engine.ResumeImports;
    R := Engine.Run('/goes-on.mjs', 'const first = typeof between; await import("host:between"); first + ":" + between + ' +
      '":" + failed;');
    Check(R.Ok and (R.ResultText = 'undefined:ran:it never came') and not Engine.ImportsWaiting,
      'imports resumed between runs: ' + R.ResultText + R.ErrorMessage);
    Work.Define('host:rejects', '!it never came either');
    Work.Bring([]);
    R := Engine.Run('/leaves-too.mjs', 'import("host:rejects"); 1;');
    Check(R.Ok and Engine.ImportsWaiting, 'the import does not wait: ' + R.ErrorMessage);
    Work.Arrived.Add('host:rejects');
    Engine.ResumeImports;
    Engine.FailOnUnhandledRejection := True;
    R := Engine.Run('/is-blamed.mjs', '1;');
    Engine.FailOnUnhandledRejection := False;
    Check(not R.Ok and (Pos('it never came either', R.ErrorText) > 0),
      'a resumed import''s rejection is not the run''s it goes on in: ' + R.ResultText + R.ErrorMessage);

    // a collection at every allocation, from the first attempt on
    for I := 1 to 3 do
      Work.Define('host:stress' + IntToStr(I), 'import "host:stress' + IntToStr(I mod 3 + 1) + '"; export const at = ' +
        IntToStr(I) + ';');
    Work.Bring(['host:stress2', 'host:stress1', 'host:stress3']);
    GCStress := True;
    try
      R := Engine.Run('/stress.mjs', 'const done = await preload("host:stress1"); (await import("host:stress1")).at;');
    finally
      GCStress := False;
    end;
    Check(R.Ok and (R.ResultText = '1') and (Work.Rounds = 3), 'under garbage collection stress: ' + R.ResultText +
      R.ErrorMessage);
  finally
    Engine.SetHostWork(nil);
    Engine.Free;
    Work.Free;
  end;
end;

{ while a test file's suites are collected, a queued callback that throws drops the imports that wait, as it drops the
  jobs behind it; a test its own deadline ended drops the ones it left }
procedure CheckTestFiles;
var
  Engine: TGocciaEngine;
  Work: TLaterWork;
  R: TGocciaRunResult;
  ErrorText, Report: UnicodeString;
  Aborted: TGocciaAbort;
begin
  Engine := TGocciaEngine.Create;
  Work := TLaterWork.Create(Engine);
  try
    Engine.SourceKind := gskModule;
    Engine.TestMode := True;
    TestTimeoutMs := 100;
    Work.Define('host:slow', '');
    Work.Define('host:slower', '');
    Check(Engine.PrepareHost(ErrorText), ErrorText);
    Check(InstallTestingAPI(ErrorText), ErrorText);
    Work.DefineNatives;
    R := Engine.Run('/waits.test.mjs', 'import("host:slow"); test("a", () => {});');
    Check(R.Ok and Engine.ImportsWaiting, 'a test file''s import does not wait: ' + R.ErrorMessage);
    R := Engine.Run('/throws.test.mjs', 'import("host:slow"); queueMicrotask(() => { throw new Error("thrown"); });');
    Check(R.Ok and not Engine.ImportsWaiting, 'a throwing test file left its waiting imports: ' + R.ErrorMessage);
    // (the import made before the tests still waits after it)
    R := Engine.Run('/times-out.test.mjs', 'const some = async () => { for (const _ of Array(20).keys()) await null; }; ' +
      'const endless = { [Symbol.iterator]: () => ({ next: () => ({ done: false }) }) }; ' +
      'globalThis.waiting = import("host:slow").then(() => { globalThis.came = true; }); ' +
      'test("ends", async () => { import("host:slower").then(() => { globalThis.wrong = true; }); await some(); ' +
      'for (const _ of endless); }); ' +
      'test("goes on", async () => { bring("host:slow"); bring("host:slower"); await waiting; await some(); ' +
      'expect(came).toBe(true); expect(globalThis.wrong).toBe(undefined); });');
    Check(R.Ok, 'the test file: ' + R.ErrorMessage);
    Check(Engine.RunTests(Report, ErrorText, Aborted), 'the tests: ' + ErrorText);
    Check((Pos('TIMEOUT after 100ms', Report) > 0) and (Pos('"passed":2', Report) > 0) and (Pos('"failed":1', Report) > 0),
      'a timed-out test''s import: ' + Report);
  finally
    TestTimeoutMs := 0;
    Engine.Free;
    Work.Free;
  end;
end;

{ a module that comes in the very wait in which a test's time passes: the imports made before the test get it in the next
  one, and the test's own do not }
procedure CheckModuleAtTheTimeout;
var
  Engine: TGocciaEngine;
  Work: TLaterWork;
  R: TGocciaRunResult;
  ErrorText, Report: UnicodeString;
  Aborted: TGocciaAbort;
begin
  Engine := TGocciaEngine.Create;
  Work := TLaterWork.Create(Engine);
  try
    Engine.SourceKind := gskModule;
    Engine.TestMode := True;
    Engine.SetHostWork(Work);
    TestTimeoutMs := 100;
    Work.LingersMs := 150;
    Work.Define('host:slow', '');
    Check(Engine.PrepareHost(ErrorText), ErrorText);
    Check(InstallTestingAPI(ErrorText), ErrorText);
    R := Engine.Run('/late.test.mjs', 'globalThis.waiting = import("host:slow").then(() => { globalThis.came = true; }); ' +
      'test("ends", async () => { import("host:slow").then(() => { globalThis.wrong = true; }); await new Promise(() => {}); }); ' +
      'test("goes on", async () => { await waiting; for (const _ of Array(20).keys()) await null; ' +
      'expect(came).toBe(true); expect(globalThis.wrong).toBe(undefined); });');
    Check(R.Ok and Engine.ImportsWaiting, 'the test file: ' + R.ErrorMessage);
    Work.Bring(['host:slow']);
    Check(Engine.RunTests(Report, ErrorText, Aborted), 'the tests: ' + ErrorText);
    Check((Work.Rounds = 1) and (Pos('TIMEOUT after 100ms', Report) > 0) and (Pos('"passed":1', Report) > 0) and
      (Pos('"failed":1', Report) > 0), 'a module that came as a test timed out: ' + Report);
  finally
    TestTimeoutMs := 0;
    Engine.Free;
    Work.Free;
  end;
end;

{ a cycle whose one member failed to load: an import of the other fails with the same cause, not with a claim that the
  first is still loading }
procedure CheckFailedCycle;
var
  Engine: TGocciaEngine;
  Work: TLaterWork;
  R: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  Work := TLaterWork.Create(Engine);
  try
    Engine.ResultForm := grfString;
    Engine.SourceKind := gskModule;
    Work.Define('host:a', 'import "host:b"; import "host:gone"; export const a = 1;');
    Work.Define('host:b', 'import "host:a"; export const b = 2;');
    Work.Define('host:gone', '!no such module');
    Work.Arrived.CommaText := 'host:a,host:b,host:gone';
    Work.DefineNatives;
    R := Engine.Run('/cycle.mjs', 'const first = await import("host:a").catch((e) => e.message); ' +
      'const loaded = await preload("host:b").catch((e) => e.message); ' +
      'const second = await import("host:b").catch((e) => e.message); first + ":" + loaded + ":" + second;');
    Check(R.Ok and (R.ResultText = 'no such module:no such module:no such module'),
      'the second member of a failed cycle: ' + R.ResultText + R.ErrorMessage);
    Work.Sources.Values['host:gone'] := 'export const back = true;';
    R := Engine.Run('/cycle-again.mjs', '(await import("host:b")).b;');
    Check(R.Ok and (R.ResultText = '2'), 'the cycle did not load once its missing module was there: ' + R.ResultText +
      R.ErrorMessage);

    // a member that is loaded already leads to the one whose module cannot be had: the import fails for it, though
    // another module of its graph never comes
    Work.Define('host:top', 'import "host:never"; import "host:c";');
    Work.Define('host:c', 'import "host:d";');
    Work.Define('host:d', 'import "host:e";');
    Work.Define('host:e', 'import "host:c"; import "host:missing";');
    Work.Define('host:missing', '!nor this one');
    Work.Define('host:never', '');
    Work.Arrived.CommaText := 'host:top,host:c,host:d,host:e,host:missing';
    Work.Bring([]);
    R := Engine.Run('/behind.mjs', 'const first = await import("host:e").catch((e) => e.message); ' +
      'const second = await import("host:top").catch((e) => e.message); first + ":" + second;');
    Check(R.Ok and (R.ResultText = 'nor this one:nor this one') and not Engine.ImportsWaiting,
      'an error behind a loaded module of a cycle: ' + R.ResultText + R.ErrorMessage);
  finally
    Engine.Free;
    Work.Free;
  end;
end;

begin
  CheckHeapCost;
  CheckBare;
  CheckSetupImport;
  CheckConfigSetupImport;
  CheckNestedSetup;
  CheckSetUpStepInStep;
  CheckRefusedValueInRun;
  CheckStepBeforeSuites;
  CheckRecordHash;
  CheckTransitiveLoad;
  CheckGlobalsInsideRun;
  CheckSetupModuleSources;
  CheckProviders;
  CheckFailedCycle;
  CheckLater;
  CheckTestFiles;
  CheckModuleAtTheTimeout;
  WriteLn('Module providers: passed');
end.
