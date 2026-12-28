program ModuleAgainTest;

{ A host that runs a Module a second time under the same file name on one engine (docs/embedding.md, Long-Lived Engine):
  each run compiles and evaluates the code it is given, as source and as bytecode, in one call and in steps, and
  reports that code's result and errors. The modules it imports stay loaded, an import of the entry's own address gets
  the latest run's module, functions that an earlier run left go on, and what an earlier run held is freed.
  Prints "Module again: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Embed,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

var
  Dir: string;
  Engine: TGocciaEngine;
  R: TGocciaRunResult;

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
  R := Engine.Run(Dir + 'other.mjs', '(await later).v;');
  Gives('newer', 'what the entry imported of itself');
  R := Engine.Run(Dir + 'other.mjs', 'import { v } from "./main.mjs"; v;');
  Gives('newer', 'the entry imported by another one');
  RunMain('export const v = "newest"; v;');
  R := Engine.Run(Dir + 'other.mjs', 'import { v } from "./main.mjs"; v;');
  Gives('newest', 'the latest entry imported by another one');
  { a module that imported the entry keeps the one it was linked with }
  RunMain('import { seen } from "./back.mjs"; export const v = "one"; seen();');
  Gives('one', 'a cycle through the entry');
  RunMain('import { seen } from "./back.mjs"; export const v = "two"; v + " " + seen();');
  Gives('two one', 'the cycle in the next run');
end;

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
    RunMain('export const kept = new Uint8Array(1024 * 1024).fill(1); kept.length;');
    Gives('1048576', 'run ' + UnicodeString(IntToStr(I)) + ' with 1 MB');
  end;
  Engine.MaxMemory := 0;
end;

procedure CheckSteps;
var
  Turns: Integer;
begin
  R := Engine.Start(Dir + 'main.mjs', 'globalThis.log = []; await new Promise((done) => setTimeout(done, 5)); log.push("first");');
  Check(R.Waiting, 'an entry that waits: ' + R.ErrorMessage);
  R := Engine.Start(Dir + 'main.mjs', 'log.push("second");');
  Check(R.ErrorMessage = '', 'an entry beside it: ' + R.ErrorMessage);
  Turns := 0;
  while R.HasPending and (Turns < 1000) do
  begin
    R := Engine.RunPending(50);
    Check(R.ErrorMessage = '', 'the work that is left: ' + R.ErrorMessage);
    Inc(Turns);
  end;
  RunMain('log.join();');
  Gives('second,first', 'two entries under one name');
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

begin
  Dir := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-module-again-'));
  try
    WriteFile('counts.mjs', 'globalThis.evaluated = (globalThis.evaluated ?? 0) + 1; export const times = evaluated;');
    { for the resolver, which looks for the file: what the runs are given is not in it }
    WriteFile('main.mjs', 'export const v = "disk";');
    WriteFile('back.mjs', 'import { v } from "./main.mjs"; export const seen = () => v;');
    Engine := TGocciaEngine.Create;
    try
      Engine.ProjectRoot := Dir;
      Engine.SourceKind := gskModule;
      Engine.ResultForm := grfString;
      CheckSources;
      CheckImports;
      CheckWhatStays;
      CheckSteps;
      CheckArtifacts;
      if ExitCode = 0 then WriteLn('Module again: passed');
    finally
      Engine.Free;
    end;
  finally
    RemoveTempTree(Dir);
  end;
end.
