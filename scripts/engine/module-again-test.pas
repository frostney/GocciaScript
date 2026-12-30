program ModuleAgainTest;

{ A host that runs a Module a second time under the same file name on one engine (docs/embedding.md, Running a Module
  Again): each run compiles and evaluates the code it is given, as source and as bytecode, in one call and in steps, and
  reports that code's output, result and errors, whatever the file name's extension is. The modules it imports stay
  loaded, an import of the entry's own address gets the latest run's module, what an earlier run left goes on with that
  run's module, and what an earlier run held is freed when nothing imported its module.
  Prints "Module again: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Capabilities, Goccia.Core, Goccia.Embed, Goccia.FileExtensions, Goccia.HostAPI, Goccia.ModuleResolver, Goccia.VM,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

type
  THost = class
    { what the runs printed, each line followed by a space }
    Printed: UnicodeString;
    procedure Console(const AMethod, ALine: UnicodeString);
    { host:late and what else begins so is there once the host supplies it }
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
  Result := Copy(ASpecifier, 1, 9) = 'host:late';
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
  { a bytecode file that is none, which an import would refuse }
  R := Engine.Run(Dir + 'text.gbc', 'export const v = "given"; v;');
  Gives('given', 'a source under the name of a file that is no bytecode');
  Asks('import { v } from "./text.gbc"; v;', 'given', 'an import of that name');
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
  RunMain('export const v = "no text"; ({ toString() { throw new Error("no text for it"); } });');
  Fails('no text for it', 'a result without a text');
  Asks('(await import("./main.mjs")).v;', 'no text', 'an import after a result without a text');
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
  { 1 MB for each run that nothing imports, and room for a few }
  Engine.MaxMemory := 48 * 1024 * 1024;
  for I := 1 to 200 do
  begin
    RunMain(HOLDS + 'kept.length;');
    Gives('1048576', 'run ' + UnicodeString(IntToStr(I)) + ' with 1 MB');
  end;
  { each still waits when the next one takes its place, and ends then }
  for I := 1 to 100 do
  begin
    StartMain('globalThis.wake?.(); ' + HOLDS + 'await new Promise((done) => { globalThis.wake = done; });');
    Check(R.Waiting, 'run ' + UnicodeString(IntToStr(I)) + ' that waits with 1 MB: ' + R.ErrorMessage);
  end;
  RunMain('wake(); "done";');
  Gives('done', 'the run after those that waited');
  { 1 MB for each version of a file that the runs import }
  for I := 1 to 100 do
  begin
    WriteFile('edited-import.mjs', string(HOLDS));
    FileSetDate(Dir + 'edited-import.mjs', DateTimeToFileDate(EncodeDate(2030, 1, 1) + I / 24));
    RunMain('import { kept } from "./edited-import.mjs"; kept.length;');
    Gives('1048576', 'run ' + UnicodeString(IntToStr(I)) + ' with an import of 1 MB');
    { a Script that imports it, and an entry that does not link with it }
    Engine.SourceKind := gskScript;
    R := Engine.Run(Dir + 'script.js', 'import { kept } from "./edited-import.mjs"; kept.length;');
    Gives('1048576', 'Script ' + UnicodeString(IntToStr(I)) + ' with an import of 1 MB');
    Engine.SourceKind := gskModule;
    RunMain('import { kept, missing } from "./edited-import.mjs"; kept.length;');
    Fails('missing', 'run ' + UnicodeString(IntToStr(I)) + ' with a missing import');
  end;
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
  { the same, when the earlier one ran before there was a file of that name }
  R := Engine.Start(Dir + 'born.mjs', 'await new Promise((done) => { globalThis.wake = done; }); "old";');
  Check(R.Waiting, 'an entry without a file that waits: ' + R.ErrorMessage);
  WriteFile('born.mjs', '');
  R := Engine.Start(Dir + 'born.mjs', 'wake(); "new";');
  Gives('new', 'the entry that has a file now');
  Finish('the entry that had none');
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

procedure Supply(const Name: UnicodeString);
var
  Answer: TGocciaModuleProviderAnswer;
begin
  Answer := Default(TGocciaModuleProviderAnswer);
  Answer.Kind := mpaSource;
  Answer.Source := 'export {};';
  Check(Engine.SupplyModule(Name, Answer), Name + ' is waited for');
end;

{ an entry of its own name that waits }
procedure StartWaiting(const Name, Source: UnicodeString);
begin
  R := Engine.Start(Dir + string(Name), Source);
  Check(R.Waiting, Name + ' that waits for a module: ' + R.ErrorMessage);
end;

procedure StartBeside(const Name, Source: UnicodeString);
begin
  R := Engine.Start(Dir + string(Name), Source);
  Check(R.ErrorMessage = '', Name + ' beside one that waits: ' + R.ErrorMessage);
end;

{ what waits for a module goes on with the modules that it had found, whatever runs meanwhile }
procedure CheckLateModules;
begin
  Engine.ModuleFallback := Host.Later;
  { an entry that imports itself }
  StartWaiting('main.mjs', 'import * as self from "./main.mjs"; import "host:late"; export const v = "waited"; ' +
    'globalThis.seen = self.v;');
  StartBeside('main.mjs', 'export const v = "meanwhile";');
  Supply('host:late');
  Finish('the entry that waited');
  Asks('seen;', 'waited', 'the import of itself of the entry that waited');
  Asks('(await import("./main.mjs")).v;', 'meanwhile', 'the latest entry after one that waited');
  { one that waits because of a module in a cycle with another entry, and had found what it imports itself }
  RunMain('export const v = "found";');
  StartWaiting('cycle.mjs', 'import "./through.mjs"; import "host:late-2";');
  StartWaiting('waits.mjs', 'import { v } from "./main.mjs"; import "./through.mjs"; globalThis.seen = v;');
  StartBeside('waits.mjs', '"meanwhile";');
  StartBeside('main.mjs', 'export const v = "newer";');
  StartBeside('main.mjs', 'export const v = "newest";');
  Supply('host:late-2');
  Finish('the entries of the cycle');
  Asks('seen;', 'found', 'the import of the entry that waited because of a cycle');
  { an entry that itself waited when it was found }
  StartWaiting('main.mjs', 'import "host:late-3"; export const v = "old";');
  StartWaiting('waits.mjs', 'import { v } from "./main.mjs"; globalThis.seen = v;');
  StartBeside('main.mjs', 'export const v = "new";');
  Engine.ResumeImports;
  R := Engine.RunPending(0);
  Check(R.ErrorMessage = '', 'imports that are asked for again: ' + R.ErrorMessage);
  Asks('seen;', 'found', 'the entry that waits for one that waits');
  Supply('host:late-3');
  Finish('the entry that waited for one that waited');
  Asks('seen;', 'old', 'the import of an entry that waited');
  { and one that had failed }
  StartMain('export const v = "failed"; throw new Error("the old error");');
  Fails('the old error', 'an entry that throws');
  StartWaiting('waits.mjs', 'import { v } from "./main.mjs"; import "host:late-4"; globalThis.seen = v;');
  StartBeside('main.mjs', 'export const v = "no error";');
  Supply('host:late-4');
  R := Engine.RunPending(-1);
  Fails('the old error', 'the import of an entry that had failed');
  Asks('seen;', 'old', 'the entry that imported one that had failed');
  { an import() that found an entry that waits }
  StartWaiting('main.mjs', 'import "host:late-5"; export const v = "found by import()";');
  StartBeside('waits.mjs', 'globalThis.chosen = import("./main.mjs");');
  StartBeside('main.mjs', 'export const v = "later";');
  Supply('host:late-5');
  Finish('the import() that waited for an entry');
  Asks('(await chosen).v;', 'found by import()', 'what an import() that waited had found');
  Engine.ModuleFallback := nil;
end;

{ a limit ends an earlier entry that waits: a module of a cycle with it loads again }
procedure CheckLimit;
begin
  StartMain('import "./member.mjs"; await new Promise(() => {});');
  Check(R.Waiting, 'an entry in a cycle that waits: ' + R.ErrorMessage);
  Asks('(globalThis.members ?? 0);', '1', 'the module of the cycle');
  RunMain('"meanwhile";');
  Gives('meanwhile', 'the entry after one in a cycle');
  Engine.MaxInstructions := 100000;
  R := Engine.Run(Dir + 'other.mjs', 'while (true) {}');
  Engine.MaxInstructions := 0;
  Check(R.Aborted = gaInstructionLimit, 'a run that a limit stops: ' + R.ErrorMessage);
  Asks('(await import("./member.mjs")).member;', '2', 'the module of the cycle after the limit');
end;

{ a virtual module at the address of the entry is another module }
procedure CheckVirtual;
var
  Err: UnicodeString;
  Bytes: TBytes;
  Code: RawByteString;
begin
  Check(Engine.DefineInlineVirtualModule('./covered.mjs=export const v = "covered";', UnicodeString(Dir), Err),
    'a virtual module at the path of bytecode: ' + Err);
  Check(Engine.CompileArtifact(Dir + 'covered.mjs', 'import { v } from "./covered.mjs"; v;', Bytes, R),
    'compiling: ' + R.ErrorMessage);
  SetString(Code, PAnsiChar(Bytes), Length(Bytes));
  R := Engine.RunArtifact(Dir + 'covered.gbc', Code);
  Gives('covered', 'bytecode that imports the virtual module of its name');
  Check(Engine.DefineInlineVirtualModule('./shadowed.mjs="virtual"; export const v = "virtual";', UnicodeString(Dir), Err),
    'a virtual module: ' + Err);
  R := Engine.Run(Dir + 'shadowed.mjs', 'globalThis.shadow = import("./shadowed.mjs"); "own";');
  Gives('own', 'an entry that imports the virtual module of its name');
  Asks('(await shadow).v;', 'virtual', 'the virtual module');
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

function Compiled(const Name: string; const Source: UnicodeString): RawByteString;
var
  Bytes: TBytes;
begin
  Check(Engine.CompileArtifact(Dir + Name, Source, Bytes, R), 'compiling: ' + R.ErrorMessage);
  SetString(Result, PAnsiChar(Bytes), Length(Bytes));
end;

procedure CheckArtifacts;
var
  First, Second: RawByteString;
begin
  First := Compiled('main.mjs', '"bytes one";');
  Second := Compiled('main.mjs', '"bytes two";');
  R := Engine.RunArtifact(Dir + 'main.gbc', First);
  Gives('bytes one', 'a bytecode file');
  R := Engine.RunArtifact(Dir + 'main.gbc', Second);
  Gives('bytes two', 'another bytecode file');
  RunMain('"source";');
  Gives('source', 'the source after bytecode');
  R := Engine.RunArtifact(Dir + 'main.gbc', First);
  Gives('bytes one', 'the bytecode after source');
end;

{ preload(): TGocciaEngine.PreloadModule for preloaded.mjs }
function PreloadNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
begin
  ARes := Engine.PreloadModule(UnicodeString(Dir + 'preloaded.mjs'));
  Result := True;
end;

{ an entry that was loaded before any run had it: it is the program already, and its first run is not a second one }
procedure CheckLoadedBefore;
const
  COUNTED = 'globalThis.runs = (globalThis.runs ?? 0) + 1; export const run = runs; run;';
var
  Err: UnicodeString;
  Bytes: RawByteString;

  { a globals module that imports the program of that name, which counts its runs }
  procedure SetUp(const Name, Source: string);
  begin
    WriteFile(Name + '.mjs', Source);
    WriteFile(Name + '-globals.mjs', 'import { run } from "./' + Name + '.mjs"; ' +
      'export const ' + Name + 'AtSetUp = () => run;');
    Check(Engine.InjectModuleGlobals(UnicodeString(Dir + Name + '-globals.mjs'), Err), 'the globals module: ' + Err);
  end;

begin
  { WriteFile ends the file with a line break; the text the host gives may end otherwise, as may its lines }
  SetUp('program', COUNTED);
  R := Engine.Run(Dir + 'program.mjs', COUNTED);
  Check(R.Ok, 'a program that the set-up imported: ' + R.ErrorMessage);
  Asks('programAtSetUp() + ":" + runs;', '1:1', 'its first run');
  R := Engine.Run(Dir + 'program.mjs', COUNTED + UnicodeString(LineEnding));
  Gives('2', 'its second run');
  R := Engine.Run(Dir + 'program.mjs', COUNTED);
  Gives('3', 'its third run');
  { the globals module keeps the one it imported }
  Asks('Goccia.gc(); programAtSetUp() + ":" + (await import("./program.mjs")).run;', '1:3',
    'the program of the set-up and the latest one');
  { edited since: the source given has not run }
  SetUp('edited', COUNTED);
  R := Engine.Run(Dir + 'edited.mjs', 'export const run = "edited"; run;');
  Gives('edited', 'an edited program that the set-up imported before');
  Asks('editedAtSetUp() + ":" + runs;', '4:4', 'the one that the set-up imported');
  { its bytecode }
  Bytes := Compiled('compiled.mjs', COUNTED);
  SetUp('compiled', COUNTED);
  R := Engine.RunArtifact(Dir + 'compiled.gbc', Bytes);
  Check(R.Ok, 'the bytecode of a program that the set-up imported: ' + R.ErrorMessage);
  Asks('compiledAtSetUp() + ":" + runs;', '5:5', 'its first run');
  R := Engine.RunArtifact(Dir + 'compiled.gbc', Bytes);
  Gives('6', 'the second run of the bytecode');
  { an entry of a cycle, preloaded: it has not run, and it and the module of the cycle are one program }
  WriteFile('preloaded.mjs', 'import "./partner.mjs";' + LineEnding + COUNTED);
  WriteFile('partner.mjs', 'import * as entry from "./preloaded.mjs"; globalThis.partner = () => entry.run;');
  PushRoot(NewNativeFunction(PreloadNative, 'preload', 0));
  Check(DefineOwn(GlobalObj, AtomOf('preload'), RootAt(TempTop - 1), pfDefault), 'the preload native');
  PopRoots(1);
  Asks('await preload(); runs;', '6', 'a preload');
  R := Engine.Run(Dir + 'preloaded.mjs', 'import "./partner.mjs";' + #13 + COUNTED + #13#10#13#10);
  Check(R.Ok, 'an entry that was preloaded: ' + R.ErrorMessage);
  Asks('partner() + ":" + runs;', '7:7', 'its run');
  { one that an earlier run imported is an earlier one }
  WriteFile('imported.mjs', COUNTED);
  Asks('import { run } from "./imported.mjs"; run;', '8', 'an import of a program');
  R := Engine.Run(Dir + 'imported.mjs', COUNTED + UnicodeString(LineEnding));
  Gives('9', 'a program that an earlier run imported');
end;

{ import.meta.resolve of a mapped bytecode file names the module that an import of it gets: the one compiled from its
  source, and once a run was given source under the file's name, that run's }
procedure CheckMappedBytecode;
const
  URLS = 'const { url } = await import("mapped"); (url === import.meta.resolve("mapped")) + ":" + url.split("/").pop();';
var
  Bytes: RawByteString;
  F: TFileStream;
  Name: string;
  Resolver: TModuleResolver;
begin
  Bytes := Compiled('packed.mjs', 'export const url = import.meta.url;');
  for Name in TStringArray.Create('mapped.gbc', 'given.gbc') do
  begin
    F := TFileStream.Create(Dir + Name, fmCreate);
    try
      F.WriteBuffer(Bytes[1], Length(Bytes));
    finally
      F.Free;
    end;
  end;
  R := Engine.Run(Dir + 'given.gbc', 'export const url = import.meta.url; "given";');
  Gives('given', 'a source under the name of a file that is bytecode');
  for Name in TStringArray.Create('mapped', 'given') do
  begin
    Resolver := TModuleResolver.Create(Dir);
    try
      Resolver.SetExtensions(ModuleImportExtensions);
      Resolver.AddAlias('mapped', './' + Name + '.gbc');
      Engine.Resolver := Resolver;
      if Name = 'mapped' then Asks(URLS, 'true:mapped.mjs', 'a mapped bytecode file')
      else Asks(URLS, 'true:given.gbc', 'a mapped bytecode file whose name a run was given source under');
      Engine.Resolver := nil;
    finally
      Resolver.Free;
    end;
  end;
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
    WriteFile('text.gbc', 'no bytecode');
    WriteFile('cycle.mjs', '');
    WriteFile('waits.mjs', '');
    WriteFile('shadowed.mjs', '');
    WriteFile('covered.mjs', '');
    WriteFile('member.mjs', 'import "./main.mjs"; globalThis.members = (globalThis.members ?? 0) + 1; ' +
      'export const member = members;');
    WriteFile('through.mjs', 'import "./cycle.mjs";');
    WriteFile('data.json', '{ "from": "the file" }');
    WriteFile('back.mjs', 'import { v } from "./main.mjs"; export const seen = () => v;');
    Host := THost.Create;
    Engine := TGocciaEngine.Create;
    try
      Engine.OnConsole := Host.Console;
      Profile := Engine.Profile;
      Profile.ShadowRealm := True;
      Profile.WhileLoop := True;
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
      CheckLimit;
      CheckVirtual;
      CheckOtherRealm;
      CheckArtifacts;
      CheckLoadedBefore;
      CheckMappedBytecode;
      if ExitCode = 0 then WriteLn('Module again: passed');
    finally
      Engine.Free;
      Host.Free;
    end;
  finally
    RemoveTempTree(Dir);
  end;
end.
