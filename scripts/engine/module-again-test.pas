program ModuleAgainTest;

{ A host that runs a Module a second time under the same file name on one engine (docs/embedding.md, Long-Lived Engine):
  each run compiles and evaluates the code it is given, as source and as bytecode, in one call and in steps, and
  reports that code's output, result and errors, whatever the file name's extension is. The modules it imports stay
  loaded, an import of the entry's own address gets the latest run's module, what an earlier run left goes on with that
  run's module, and what an earlier run held is freed.
  Prints "Module again: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Capabilities, Goccia.Core, Goccia.Embed, Goccia.HostAPI,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

type
  THost = class
    { what the runs printed, each line followed by a space }
    Printed: UnicodeString;
    procedure Console(const AMethod, ALine: UnicodeString);
    { host:late is there once the host supplies it }
    function Later(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
  end;

var
  Dir: string;
  Host: THost;
  Engine: TGocciaEngine;
  R: TGocciaRunResult;

procedure THost.Console(const AMethod, ALine: UnicodeString);
begin
  Printed := Printed + ALine + ' ';
end;

function THost.Later(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  Result := ASpecifier = 'host:late';
  if Result then AAnswer.Kind := mpaLater;
end;

procedure WriteFile(const Name, Text: string);
var F: TStringList;
begin
  F := TStringList.Create;
  try
    F.Text := Text;
    F.SaveToFile(Dir + Name);
  finally
    F.Free;
  end;
end;

procedure Check(ACondition: Boolean; const What: UnicodeString);
begin
  if ACondition then Exit;
  WriteLn(ErrOutput, 'Module again: ', What);
  ExitCode := 1;
end;

{ R is a run that ended well with Want as its value }
procedure Gives(const Want, What: UnicodeString);
begin
  Check(R.Ok, What + ': ' + R.ErrorMessage);
  Check(R.ResultText = Want, What + ': ' + R.ResultText + ', not ' + Want);
end;

procedure Fails(const Want, What: UnicodeString);
begin
  Check(not R.Ok, What + ' ended well');
  Check(Pos(Want, R.ErrorMessage) > 0, What + ': ' + R.ErrorMessage);
end;

procedure RunMain(const Source: UnicodeString);
begin
  R := Engine.Run(Dir + 'main.mjs', Source);
end;

procedure StartMain(const Source: UnicodeString);
begin
  R := Engine.Start(Dir + 'main.mjs', Source);
end;

{ the work that is left runs to its end }
procedure Finish(const What: UnicodeString);
var
  Turns: Integer;
begin
  Turns := 0;
  repeat
    R := Engine.RunPending(50);
    Check(R.ErrorMessage = '', What + ': ' + R.ErrorMessage);
    Inc(Turns);
  until not R.HasPending or (Turns = 1000);
  Check(not R.HasPending, What + ' is still left');
end;

{ Source as other.mjs, which no other run is }
procedure Asks(const Source, Want, What: UnicodeString);
begin
  R := Engine.Run(Dir + 'other.mjs', Source);
  Gives(Want, What);
end;

procedure CheckOutput;
begin
  Engine.ResultForm := grfNone;
  RunMain('console.log("one");');
  Check(R.Ok, 'a run that prints: ' + R.ErrorMessage);
  RunMain('console.log("two");');
  RunMain('console.log("two");');
  RunMain('console.log("three");');
  Check(R.Ok, 'the last run that prints: ' + R.ErrorMessage);
  Check(Host.Printed = 'one two two three ', 'four runs printed ' + Host.Printed);
  Engine.ResultForm := grfString;
end;

{ the source given is the code, whatever a file of that name would be }
procedure CheckNames;
begin
  R := Engine.Run(Dir + 'missing.gbc', '"source";');
  Gives('source', 'a source under the name of a bytecode file');
  R := Engine.Run(Dir + 'data.json', '"code";');
  Gives('code', 'a source under the name of a data file');
  R := Engine.Run(Dir + 'data.json', '"other code";');
  Gives('other code', 'another source under the name of a data file');
end;

procedure CheckSources;
begin
  RunMain('"first";');
  Gives('first', 'the first run');
  RunMain('"second";');
  Gives('second', 'another source');
  RunMain('"second";');
  Gives('second', 'the same source again');
  RunMain('throw new Error("third");');
  Fails('third', 'a source that throws');
  RunMain('"after an error";');
  Gives('after an error', 'a run after one that threw');
  RunMain('const = 1;');
  Fails('Expected variable name', 'a source that does not parse');
  RunMain('import { nothing } from "./counts.mjs"; nothing;');
  Fails('nothing', 'a source that does not link');
  RunMain('const a = await Promise.resolve("awaited"); a;');
  Gives('awaited', 'a source with a top-level await');
  Engine.SourceKind := gskScript;
  RunMain('"a Script";');
  Gives('a Script', 'a Script under the same name');
  Engine.SourceKind := gskModule;
  RunMain('"a Module";');
  Gives('a Module', 'a Module after the Script');
end;

procedure CheckImports;
begin
  { counts.mjs says how often it was evaluated }
  RunMain('import { times } from "./counts.mjs"; times;');
  Gives('1', 'an imported module');
  RunMain('import { times } from "./counts.mjs"; "again " + times;');
  Gives('again 1', 'the imported module in the next run');
  { the entry's own address, by the entry and by another module }
  RunMain('import * as self from "./main.mjs"; export const v = "own"; self.v;');
  Gives('own', 'an entry that imports itself');
  RunMain('export const v = "newer"; globalThis.later = import("./main.mjs"); v;');
  Gives('newer', 'an entry that imports itself later');
  Asks('(await later).v;', 'newer', 'what the entry imported of itself');
  Asks('import { v } from "./main.mjs"; v;', 'newer', 'the entry imported by another one');
  RunMain('export const v = "newest"; v;');
  Asks('import { v } from "./main.mjs"; v;', 'newest', 'the latest entry imported by another one');
  { a module that imported the entry keeps the one it was linked with }
  RunMain('import { seen } from "./back.mjs"; export const v = "one"; seen();');
  Gives('one', 'a cycle through the entry');
  RunMain('import { seen } from "./back.mjs"; export const v = "two"; v + " " + seen();');
  Gives('two one', 'the cycle in the next run');
end;

{ which module a later import finds after a run that failed }
procedure CheckFailures;
begin
  RunMain('export const v = "before"; v;');
  Gives('before', 'the run before the failures');
  RunMain('const = 1;');
  Asks('(await import("./main.mjs")).v;', 'before', 'an import after a source that does not parse');
  RunMain('import { nothing } from "./counts.mjs"; export const v = "unlinked";');
  Asks('await import("./main.mjs").catch((e) => e.name);', 'SyntaxError',
    'an import after a source that does not link');
  RunMain('export const v = "thrown"; throw new Error("gone");');
  Asks('await import("./main.mjs").catch((e) => e.message);', 'gone', 'an import after a source that throws');
  RunMain('export const v = "after"; v;');
  Asks('(await import("./main.mjs")).v;', 'after', 'an import after the next run');
end;

const
  { a megabyte that the module exports }
  HOLDS = 'export const kept = new Uint8Array(1024 * 1024).fill(1); ';

procedure CheckWhatStays;
var
  I: Integer;
begin
  { functions of an earlier run }
  RunMain('let n = 5; globalThis.next = () => n++; globalThis.where = () => import.meta.url;');
  RunMain('"between";');
  RunMain('[next(), next(), where().endsWith("/main.mjs")].join();');
  Gives('5,6,true', 'the functions of an earlier run');
  { 1 MB for each run, and room for a few }
  Engine.MaxMemory := 48 * 1024 * 1024;
  for I := 1 to 200 do
  begin
    RunMain(HOLDS + 'kept.length;');
    Gives('1048576', 'run ' + UnicodeString(IntToStr(I)) + ' with 1 MB');
  end;
  { each imported by an entry that is itself replaced }
  for I := 1 to 100 do
  begin
    R := Engine.Run(Dir + 'held.mjs', HOLDS);
    Check(R.Ok, 'the imported entry: ' + R.ErrorMessage);
    RunMain('import { kept } from "./held.mjs"; kept.length;');
    Gives('1048576', 'run ' + UnicodeString(IntToStr(I)) + ' with an imported 1 MB');
  end;
  { and by one that does not link }
  for I := 1 to 100 do
  begin
    R := Engine.Run(Dir + 'held.mjs', HOLDS);
    Check(R.Ok, 'the entry whose importer does not link: ' + R.ErrorMessage);
    RunMain('import { nothing } from "./held.mjs"; nothing;');
    Fails('nothing', 'run ' + UnicodeString(IntToStr(I)) + ' that does not link');
  end;
  { each still waits when the next one takes its place, and ends then }
  for I := 1 to 100 do
  begin
    StartMain('globalThis.wake?.(); ' + HOLDS + 'await new Promise((done) => { globalThis.wake = done; });');
    Check(R.Waiting, 'run ' + UnicodeString(IntToStr(I)) + ' that waits with 1 MB: ' + R.ErrorMessage);
  end;
  RunMain('wake(); "done";');
  Gives('done', 'the run after those that waited');
  Engine.MaxMemory := 0;
end;

procedure CheckSteps;
begin
  StartMain('globalThis.log = []; await new Promise((done) => setTimeout(done, 5)); log.push("first");');
  Check(R.Waiting, 'an entry that waits: ' + R.ErrorMessage);
  StartMain('log.push("second");');
  Check(R.ErrorMessage = '', 'an entry beside it: ' + R.ErrorMessage);
  Finish('the two entries');
  RunMain('log.join();');
  Gives('second,first', 'two entries under one name');
  { the earlier one ends during the later one's call: the result is the later one's }
  StartMain('await new Promise((done) => { globalThis.wake = done; }); "old";');
  Check(R.Waiting, 'an entry with a result that waits: ' + R.ErrorMessage);
  StartMain('wake(); "new";');
  Gives('new', 'the entry that ends the earlier one');
  Finish('the entry that was ended');
  { an import() that chose the earlier module and has not settled when the later one runs }
  StartMain('export const v = "one"; setTimeout(() => { globalThis.chosen = import("./main.mjs"); ' +
    'queueMicrotask(() => { throw new Error("pause"); }); }, 0);');
  Check(R.Ok, 'an entry that imports itself in a timer: ' + R.ErrorMessage);
  R := Engine.RunPending(-1);
  Fails('pause', 'the timer');
  StartMain('export const v = "two";');
  Check(R.ErrorMessage = '', 'an entry beside an import: ' + R.ErrorMessage);
  Finish('the import that was left');
  Asks('(await chosen).v;', 'one', 'the module that an import had chosen');
end;

{ an entry that waits for a module goes on as it was, its import of itself included }
procedure CheckLateModules;
var
  Answer: TGocciaModuleProviderAnswer;
begin
  Engine.ModuleFallback := Host.Later;
  StartMain('import * as self from "./main.mjs"; import "host:late"; export const v = "waited"; ' +
    'globalThis.seen = self.v;');
  Check(R.Waiting, 'an entry that waits for a module: ' + R.ErrorMessage);
  StartMain('export const v = "meanwhile";');
  Check(R.ErrorMessage = '', 'an entry beside one that waits: ' + R.ErrorMessage);
  Answer := Default(TGocciaModuleProviderAnswer);
  Answer.Kind := mpaSource;
  Answer.Source := 'export {};';
  Check(Engine.SupplyModule('host:late', Answer), 'host:late is waited for');
  Finish('the entry that waited');
  Asks('seen;', 'waited', 'the import of itself of the entry that waited');
  Asks('(await import("./main.mjs")).v;', 'meanwhile', 'the latest entry after one that waited');
  Engine.ModuleFallback := nil;
end;

{ a ShadowRealm runs the entry's code as a module of its own: its result is not the run's }
procedure CheckOtherRealm;
begin
  { importValue() needs a read grant for a file of the project too }
  Engine.Capabilities := TGocciaCapabilities.None.Allow(gcRead, Dir);
  RunMain('if (globalThis.inner === undefined) { ' +
    'const realm = new ShadowRealm(); realm.evaluate("globalThis.inner = 1"); ' +
    'globalThis.fromRealm = realm.importValue("./main.mjs", "v"); } ' +
    'export const v = "a value"; globalThis.inner === undefined ? "own" : "of the other realm";');
  Gives('own', 'an entry that another realm imports');
  Asks('await fromRealm;', 'a value', 'what the other realm imported');
end;

function Compiled(const Source: UnicodeString): RawByteString;
var
  Bytes: TBytes;
begin
  Check(Engine.CompileArtifact(Dir + 'main.mjs', Source, Bytes, R), 'compiling: ' + R.ErrorMessage);
  SetString(Result, PAnsiChar(Bytes), Length(Bytes));
end;

procedure CheckArtifacts;
var
  First, Second: RawByteString;
begin
  First := Compiled('"bytes one";');
  Second := Compiled('"bytes two";');
  R := Engine.RunArtifact(Dir + 'main.gbc', First);
  Gives('bytes one', 'a bytecode file');
  R := Engine.RunArtifact(Dir + 'main.gbc', Second);
  Gives('bytes two', 'another bytecode file');
  RunMain('"source";');
  Gives('source', 'the source after bytecode');
  R := Engine.RunArtifact(Dir + 'main.gbc', First);
  Gives('bytes one', 'the bytecode after source');
end;

var
  Profile: TLangProfile;

begin
  Dir := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-module-again-'));
  try
    WriteFile('counts.mjs', 'globalThis.evaluated = (globalThis.evaluated ?? 0) + 1; export const times = evaluated;');
    { for the resolver, which looks for the file: what the runs are given is not in it }
    WriteFile('main.mjs', 'export const v = "disk";');
    WriteFile('other.mjs', '');
    WriteFile('held.mjs', '');
    WriteFile('data.json', '{ "from": "the file" }');
    WriteFile('back.mjs', 'import { v } from "./main.mjs"; export const seen = () => v;');
    Host := THost.Create;
    Engine := TGocciaEngine.Create;
    try
      Engine.OnConsole := Host.Console;
      Profile := Engine.Profile;
      Profile.ShadowRealm := True;
      Engine.Profile := Profile;
      Engine.ProjectRoot := Dir;
      Engine.SourceKind := gskModule;
      Engine.ResultForm := grfString;
      CheckOutput;
      CheckNames;
      CheckSources;
      CheckImports;
      CheckFailures;
      CheckWhatStays;
      CheckSteps;
      CheckLateModules;
      CheckOtherRealm;
      CheckArtifacts;
      if ExitCode = 0 then WriteLn('Module again: passed');
    finally
      Engine.Free;
      Host.Free;
    end;
  finally
    RemoveTempTree(Dir);
  end;
end.
