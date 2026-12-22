program ModuleCompileCacheTest;

{ An embedder's compiled module cache (TGocciaEngine.ModuleCacheLookup and ModuleCacheStore, docs/embedding.md):
  a run that fills it and a run that hits it print the same, report errors at the same place and keep a changed file
  reloading, keep the compiled liveness at suspensions and report warnings; an answer that does not fit (bytes this
  process did not store, another profile, another path) compiles from source instead, and a failed run leaves no hook
  behind. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  Generics.Collections,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.Profiler.Compile,
  TestingPascalLibrary;

type
  TTestCache = class
  public
    Entries: TDictionary<UnicodeString, RawByteString>;
    Lookups, Hits, Stores: Integer;
    { the lookups and content checks, in order, by file name }
    Log: TStringList;
    { the path each lookup was asked for, by file name }
    LookupPaths: TStringList;
    { what the next lookups answer instead of a stored entry, for the module whose path ends with OverridePath }
    OverridePath: UnicodeString;
    OverrideBytes: RawByteString;
    constructor Create;
    destructor Destroy; override;
    class function KeyOf(const Path, Source: UnicodeString; Completion: Boolean): UnicodeString; static;
    function Lookup(const Path, Source: UnicodeString; Completion: Boolean; out Bytes: RawByteString): Boolean;
    procedure Store(const Path, Source: UnicodeString; Completion: Boolean; const Bytes: RawByteString);
    procedure ContentCheck(const Path: UnicodeString; const B: RawByteString);
    procedure ResetCounts;
    function EntryFor(const PathEnd: UnicodeString): RawByteString;
  end;

  TOutput = class
  public
    Lines: TStringList;
    constructor Create;
    destructor Destroy; override;
    procedure Console(const Method, Line: UnicodeString);
  end;

var
  Dir: string;

type
  ECheckFailed = class(Exception);

{ a failed check raises, so the test's own cleanup runs before the program reports it }
procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise ECheckFailed.Create(string(AMessage));
end;

constructor TTestCache.Create;
begin
  inherited Create;
  Entries := TDictionary<UnicodeString, RawByteString>.Create;
  Log := TStringList.Create;
  LookupPaths := TStringList.Create;
end;

destructor TTestCache.Destroy;
begin
  Entries.Free;
  Log.Free;
  LookupPaths.Free;
  inherited;
end;

class function TTestCache.KeyOf(const Path, Source: UnicodeString; Completion: Boolean): UnicodeString;
begin
  Result := Path + #0 + Source + #0 + BoolToStr(Completion, True);
end;

function TTestCache.Lookup(const Path, Source: UnicodeString; Completion: Boolean; out Bytes: RawByteString): Boolean;
begin
  Inc(Lookups);
  Log.Add('lookup ' + ExtractFileName(Path));
  LookupPaths.Values[ExtractFileName(Path)] := Path;
  Bytes := '';
  if (OverridePath <> '') and (Copy(Path, Length(Path) - Length(OverridePath) + 1, MaxInt) = OverridePath) then
  begin
    Bytes := OverrideBytes;
    Exit(True);
  end;
  Result := Entries.TryGetValue(KeyOf(Path, Source, Completion), Bytes);
  if Result then Inc(Hits);
end;

procedure TTestCache.Store(const Path, Source: UnicodeString; Completion: Boolean; const Bytes: RawByteString);
begin
  Inc(Stores);
  Entries.AddOrSetValue(KeyOf(Path, Source, Completion), Bytes);
end;

procedure TTestCache.ContentCheck(const Path: UnicodeString; const B: RawByteString);
begin
  Log.Add('check ' + ExtractFileName(Path));
end;

procedure TTestCache.ResetCounts;
begin
  Lookups := 0;
  Hits := 0;
  Stores := 0;
  Log.Clear;
end;

function TTestCache.EntryFor(const PathEnd: UnicodeString): RawByteString;
var Pair: TPair<UnicodeString, RawByteString>; P: Integer;
begin
  Result := '';
  for Pair in Entries do
  begin
    P := Pos(#0, Pair.Key);
    if Copy(Pair.Key, P - Length(PathEnd), Length(PathEnd)) = PathEnd then Exit(Pair.Value);
  end;
end;

constructor TOutput.Create;
begin
  inherited Create;
  Lines := TStringList.Create;
end;

destructor TOutput.Destroy;
begin
  Lines.Free;
  inherited;
end;

procedure TOutput.Console(const Method, Line: UnicodeString);
begin
  Lines.Add(Line);
end;

procedure WriteFile(const Name, Text: string; AgeSeconds: Integer = 0);
var F: TStringList;
begin
  F := TStringList.Create;
  try
    F.Text := Text;
    F.SaveToFile(Dir + Name);
  finally
    F.Free;
  end;
  { a later file time than any earlier write in the test, which a one-second clock could not tell apart }
  if AgeSeconds <> 0 then
    FileSetDate(Dir + Name, DateTimeToFileDate(Now + AgeSeconds / 86400));
end;

function ReadFile(const Name: string): UnicodeString;
var F: TStringList;
begin
  F := TStringList.Create;
  try
    F.LoadFromFile(Dir + Name);
    Result := UnicodeString(F.Text);
  finally
    F.Free;
  end;
end;

{ runs main.mjs on Engine (a fresh one when nil) with Cache: the console lines joined by '|', or the error }
function RunMain(Cache: TTestCache; out R: TGocciaRunResult; Engine: TGocciaEngine = nil;
  WhileLoops: Boolean = False; Completion: Boolean = False; const Entry: string = 'main.mjs'): UnicodeString;
var Output: TOutput; Own: Boolean; Profile: TLangProfile;
begin
  Own := Engine = nil;
  if Own then
  begin
    Engine := TGocciaEngine.Create;
    if WhileLoops then
    begin
      Profile := Engine.Profile;
      Profile.WhileLoop := True;
      Engine.Profile := Profile;
    end;
  end;
  Output := TOutput.Create;
  try
    Engine.SourceKind := gskModule;
    if Completion then Engine.ResultForm := grfString else Engine.ResultForm := grfNone;
    Engine.OnConsole := Output.Console;
    if Assigned(Cache) then
    begin
      Engine.ModuleCacheLookup := Cache.Lookup;
      Engine.ModuleCacheStore := Cache.Store;
      Engine.ModuleContentCheck := Cache.ContentCheck;
    end
    else
    begin
      Engine.ModuleCacheLookup := nil;
      Engine.ModuleCacheStore := nil;
      Engine.ModuleContentCheck := nil;
    end;
    R := Engine.Run(Dir + Entry, ReadFile(Entry));
    Output.Lines.Delimiter := '|';
    Output.Lines.StrictDelimiter := True;
    Result := UnicodeString(Output.Lines.DelimitedText);
    if not R.Ok then Result := Result + '!' + R.ErrorName + ': ' + R.ErrorText;
    Engine.OnConsole := nil;
  finally
    Output.Free;
    if Own then Engine.Free;
  end;
end;

procedure WriteProgram(const LibBody: string);
begin
  WriteFile('main.mjs',
    'import { greet, add } from "./lib.mjs";' + LineEnding +
    'console.log(greet("cache"));' + LineEnding +
    'console.log(add.toString());' + LineEnding +
    'try { add(1, "x"); } catch (e) { console.log(e.stack.split("\n").slice(0, 2).join(" / ")); }' + LineEnding +
    'add(2, 3);');
  WriteFile('lib.mjs', LibBody);
end;

const
  LIB_V1 =
    'export const greet = (name) => `hello ${name}`;' + LineEnding +
    'export const add = (a, b) => {' + LineEnding +
    '  if (typeof b !== "number") throw new TypeError("b is not a number");' + LineEnding +
    '  return a + b;' + LineEnding +
    '};';
  LIB_V2 =
    'export const greet = (name) => `goodbye ${name}`;' + LineEnding +
    'export const add = (a, b) => {' + LineEnding +
    '  if (typeof b !== "number") throw new TypeError("b is not a number");' + LineEnding +
    '  return a + b;' + LineEnding +
    '};';

procedure TestFillThenHit;
var Cache: TTestCache; R: TGocciaRunResult; Plain, Filled, Hit: UnicodeString;
begin
  WriteProgram(LIB_V1);
  Plain := RunMain(nil, R);
  Check(R.Ok, 'uncached run failed: ' + Plain);
  Cache := TTestCache.Create;
  try
    Filled := RunMain(Cache, R);
    Check(Filled = Plain, 'filling run printed ' + Filled + ', uncached ' + Plain);
    Check((Cache.Lookups = 2) and (Cache.Hits = 0) and (Cache.Stores = 2),
      Format('filling run: %d lookups, %d hits, %d stores', [Cache.Lookups, Cache.Hits, Cache.Stores]));
    Cache.ResetCounts;
    Hit := RunMain(Cache, R);
    Check(Hit = Plain, 'cached run printed ' + Hit + ', uncached ' + Plain);
    Check((Cache.Lookups = 2) and (Cache.Hits = 2) and (Cache.Stores = 0),
      Format('cached run: %d lookups, %d hits, %d stores', [Cache.Lookups, Cache.Hits, Cache.Stores]));
    { the module file is read and checked before the cache is asked; the entry's text comes from Run }
    Check((Cache.Log.IndexOf('check lib.mjs') >= 0) and
      (Cache.Log.IndexOf('check lib.mjs') < Cache.Log.IndexOf('lookup lib.mjs')),
      'cached run: lib.mjs looked up before its content check: ' + Cache.Log.CommaText);

    { a changed file is another key: looked up, missed, compiled and stored; the entry still hits }
    WriteProgram(LIB_V2);
    Cache.ResetCounts;
    Hit := RunMain(Cache, R);
    Check(Pos('goodbye cache', Hit) = 1, 'changed module ran ' + Hit);
    Check((Cache.Hits = 1) and (Cache.Stores = 1),
      Format('changed module: %d hits, %d stores', [Cache.Hits, Cache.Stores]));
  finally
    Cache.Free;
  end;
  WriteLn('ok   a filling run and a cached run print what an uncached run prints');
end;

{ the bytes CompileArtifact writes for Source at Path, on an engine of its own }
function CompiledElsewhere(const Path, Source: UnicodeString): RawByteString;
var Engine: TGocciaEngine; R: TGocciaRunResult; Bytes: TBytes;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    Check(Engine.CompileArtifact(string(Path), Source, Bytes, R), 'CompileArtifact: ' + R.ErrorMessage);
  finally
    Engine.Free;
  end;
  SetString(Result, PAnsiChar(@Bytes[0]), Length(Bytes));
end;

procedure TestRefusedEntries;
var Cache: TTestCache; R: TGocciaRunResult; Plain, Got: UnicodeString; Damaged: RawByteString;
begin
  WriteProgram(LIB_V1);
  Plain := RunMain(nil, R);
  Cache := TTestCache.Create;
  try
    RunMain(Cache, R);

    { bytes that fail the bytecode file checks (cut short, or another magic): compiled from source and stored again.
      The checks are the ones an imported .gbc file gets, which keep a run memory-safe; they are no checksum, so
      the embedder keeps its entries intact }
    Damaged := Cache.EntryFor('lib.mjs');
    Check(Damaged <> '', 'no stored entry for lib.mjs');
    Cache.OverridePath := 'lib.mjs';
    Cache.OverrideBytes := Copy(Damaged, 1, Length(Damaged) - 7);
    Cache.ResetCounts;
    Got := RunMain(Cache, R);
    Check(Got = Plain, 'truncated entry ran ' + Got);
    Check(Cache.Stores = 1, Format('truncated entry: %d stores', [Cache.Stores]));
    Damaged[1] := 'X';
    Cache.OverrideBytes := Damaged;
    Cache.ResetCounts;
    Got := RunMain(Cache, R);
    Check(Got = Plain, 'entry with another magic ran ' + Got);
    Check(Cache.Stores = 1, Format('entry with another magic: %d stores', [Cache.Stores]));

    { another module's bytes: its recorded path is not this module's }
    Cache.OverrideBytes := Cache.EntryFor('main.mjs');
    Cache.ResetCounts;
    Got := RunMain(Cache, R);
    Check(Got = Plain, 'another path''s entry ran ' + Got);
    Check(Cache.Stores = 1, Format('another path''s entry: %d stores', [Cache.Stores]));

    { a valid bytecode file of this module, for its path and profile, that never reached a store: only bytes the
      engine stored are trusted, so it compiles from source and is stored }
    Cache.OverrideBytes := CompiledElsewhere(Cache.LookupPaths.Values['lib.mjs'], ReadFile('lib.mjs'));
    Cache.ResetCounts;
    Got := RunMain(Cache, R);
    Check(Got = Plain, 'unstored entry ran ' + Got);
    Check(Cache.Stores = 1, Format('an entry no store was given: %d stores', [Cache.Stores]));
    Cache.OverridePath := '';

    { another profile: the entries the default profile stored do not fit an engine with while loops }
    Cache.ResetCounts;
    Got := RunMain(Cache, R, nil, True);
    Check(Got = Plain, 'other profile ran ' + Got);
    Check((Cache.Lookups = 2) and (Cache.Hits = 2) and (Cache.Stores = 2),
      Format('other profile: %d lookups, %d hits answered, %d stores', [Cache.Lookups, Cache.Hits, Cache.Stores]));
  finally
    Cache.Free;
  end;
  WriteLn('ok   bytes no store was given, another path''s and another profile''s compile from source');
end;

procedure TestCompletionIsPartOfTheKey;
var Cache: TTestCache; R: TGocciaRunResult; Plain: TGocciaRunResult;
begin
  WriteProgram(LIB_V1);
  WriteFile('main.mjs', 'import { add } from "./lib.mjs";' + LineEnding + 'add(40, 2);');
  RunMain(nil, Plain, nil, False, True);
  Check(Plain.Ok and (Plain.ResultText = '42'), 'uncached completion: ' + Plain.ResultText);
  Cache := TTestCache.Create;
  try
    RunMain(Cache, R, nil, False, False);
    Cache.ResetCounts;
    RunMain(Cache, R, nil, False, True);
    Check(R.Ok and (R.ResultText = Plain.ResultText), 'completion after a run without it: ' + R.ResultText);
    Check((Cache.Hits = 1) and (Cache.Stores = 1),
      Format('completion entry: %d hits, %d stores', [Cache.Hits, Cache.Stores]));
    Cache.ResetCounts;
    RunMain(Cache, R, nil, False, True);
    Check(R.Ok and (R.ResultText = Plain.ResultText), 'cached completion: ' + R.ResultText);
    Check((Cache.Hits = 2) and (Cache.Stores = 0),
      Format('cached completion: %d hits, %d stores', [Cache.Hits, Cache.Stores]));
  finally
    Cache.Free;
  end;
  WriteLn('ok   the entry''s completion setting is part of its key');
end;

procedure TestLinkErrorLocations;
var Cache: TTestCache; R, Plain: TGocciaRunResult;
begin
  { a shared module request: the second declaration names the missing export, so the error is at 2:1 }
  WriteFile('lib.mjs', 'export const present = 1;');
  WriteFile('main.mjs', 'import { present } from "./lib.mjs";' + LineEnding +
    'import { missing } from "./lib.mjs";' + LineEnding + 'console.log(present, missing);');
  RunMain(nil, Plain);
  Check(not Plain.Ok and (Plain.ErrorLine = 2) and (Plain.ErrorColumn = 1),
    Format('uncached link error at %d:%d: %s', [Plain.ErrorLine, Plain.ErrorColumn, Plain.ErrorText]));
  Cache := TTestCache.Create;
  try
    RunMain(Cache, R);
    Cache.ResetCounts;
    RunMain(Cache, R);
    Check((Cache.Hits = 2) and (Cache.Stores = 0),
      Format('link error run: %d hits, %d stores', [Cache.Hits, Cache.Stores]));
    Check(not R.Ok and (R.ErrorFile = Plain.ErrorFile) and (R.ErrorLine = Plain.ErrorLine) and
      (R.ErrorColumn = Plain.ErrorColumn) and (R.ErrorText = Plain.ErrorText),
      Format('cached link error %s:%d:%d %s, uncached %s:%d:%d %s', [R.ErrorFile, R.ErrorLine, R.ErrorColumn,
        R.ErrorText, Plain.ErrorFile, Plain.ErrorLine, Plain.ErrorColumn, Plain.ErrorText]));
  finally
    Cache.Free;
  end;
  WriteLn('ok   a cached module reports a link error where an uncached one does');
end;

procedure TestReloadOnReusedEngine;
{ a reused engine evaluates an entry module once, so each run here has an entry file of its own }
  function Sequence(Cache: TTestCache): UnicodeString;
  var Engine: TGocciaEngine; R: TGocciaRunResult; I: Integer; Entry: string;
  begin
    Result := '';
    WriteProgram(LIB_V1);
    Engine := TGocciaEngine.Create;
    try
      for I := 1 to 6 do
      begin
        Entry := 'main' + IntToStr(I) + '.mjs';
        if I = 6 then
          { the record a hit made kept its file time, so the changed file loads again in the same engine }
          WriteFile('lib.mjs', LIB_V2, 10);
        WriteFile(Entry, ReadFile('main.mjs'));
        Result := Result + RunMain(Cache, R, Engine, False, False, Entry) + LineEnding;
        DeleteFile(Dir + Entry);
      end;
    finally
      Engine.Free;
    end;
  end;
var Cache: TTestCache; Plain, Cached: UnicodeString;
begin
  { collections all through, each engine's set-up and end included (#2549) }
  GCStress := True;
  try
    Plain := Sequence(nil);
    Check(Pos('goodbye cache', Plain) > 0, 'uncached reused engine did not reload the changed file: ' + Plain);
    Cache := TTestCache.Create;
    try
      Cached := Sequence(Cache);
      Cache.ResetCounts;
      Cached := Sequence(Cache);
      { six entries and both versions of the library, every one an accepted hit }
      Check((Cache.Hits = 8) and (Cache.Stores = 0),
        Format('reused engine: %d hits, %d stores', [Cache.Hits, Cache.Stores]));
      Check(Cached = Plain, 'reused engine, cached: ' + Cached + LineEnding + 'uncached: ' + Plain);
    finally
      Cache.Free;
    end;
  finally
    GCStress := False;
  end;
  WriteLn('ok   a reused engine with collections keeps reloading a changed module file');
end;

procedure TestSuspensionKeepsCompiledLiveness;
{ a generator suspended at a yield keeps no reference to the value it yielded (tests/language/generators/
  yielded-value-released.js): cached code must drop it as a compile from source does, where a bytecode file's
  verifier would keep every register of the suspended frame }
var Cache: TTestCache; R: TGocciaRunResult; Plain, Filled, Hit: UnicodeString;
begin
  WriteFile('lib.mjs',
    'const SIZE = 32 * 1024 * 1024;' + LineEnding +
    'const collect = () => { Goccia.gc(); return Goccia.gc.bytesAllocated; };' + LineEnding +
    'const source = { *produce() { yield new ArrayBuffer(SIZE); yield 2; } };' + LineEnding +
    'export const run = () => {' + LineEnding +
    '  const iterator = source.produce();' + LineEnding +
    '  const baseline = collect();' + LineEnding +
    '  let result = iterator.next();' + LineEnding +
    '  const length = result.value.byteLength;' + LineEnding +
    '  result = null;' + LineEnding +
    '  Goccia.gc();' + LineEnding +
    '  const kept = Goccia.gc.bytesAllocated - baseline >= SIZE / 2;' + LineEnding +
    '  return `${kept ? "kept" : "released"} ${length} ${iterator.next().value}`;' + LineEnding +
    '};');
  WriteFile('main.mjs', 'import { run } from "./lib.mjs";' + LineEnding + 'console.log(run());');
  Plain := RunMain(nil, R);
  Check(Plain = 'released 33554432 2', 'uncached: ' + Plain);
  Cache := TTestCache.Create;
  try
    Filled := RunMain(Cache, R);
    Check(Filled = Plain, 'filling run: ' + Filled);
    Cache.ResetCounts;
    Hit := RunMain(Cache, R);
    Check((Cache.Hits = 2) and (Cache.Stores = 0), Format('liveness: %d hits, %d stores', [Cache.Hits, Cache.Stores]));
    Check(Hit = Plain, 'cached run: ' + Hit);
  finally
    Cache.Free;
  end;
  WriteLn('ok   cached code does not keep what a suspended generator yielded, as a compile from source does not');
end;

procedure TestClassErrorsMatch;
{ a computed class member named prototype is the instruction's own TypeError in cached code too, not a bytecode
  refusal }
var Cache: TTestCache; R: TGocciaRunResult; Plain, Filled, Hit: UnicodeString;
begin
  WriteFile('lib.mjs',
    'const key = "prototype";' + LineEnding +
    'const tryIt = (make) => { try { make(); return "none"; } catch (e) { return `${e.name}: ${e.message}`; } };' +
    LineEnding +
    'export const messages = [' + LineEnding +
    '  tryIt(() => class { static [key]() {} }),' + LineEnding +
    '  tryIt(() => class { static get [key]() { return 1; } }),' + LineEnding +
    '];');
  WriteFile('main.mjs', 'import { messages } from "./lib.mjs";' + LineEnding + 'console.log(messages.join(" / "));');
  Plain := RunMain(nil, R);
  Check((Pos('TypeError', Plain) = 1) and (Pos('computed method name', Plain) > 0) and
    (Pos('computed accessor name', Plain) > 0), 'uncached: ' + Plain);
  Cache := TTestCache.Create;
  try
    Filled := RunMain(Cache, R);
    Check(Filled = Plain, 'filling run: ' + Filled);
    Cache.ResetCounts;
    Hit := RunMain(Cache, R);
    Check((Cache.Hits = 2) and (Cache.Stores = 0), Format('class errors: %d hits, %d stores', [Cache.Hits,
      Cache.Stores]));
    Check(Hit = Plain, 'cached run: ' + Hit + LineEnding + 'uncached: ' + Plain);
  finally
    Cache.Free;
  end;
  WriteLn('ok   a computed class member named prototype throws the same TypeError from cached code');
end;

type
  TWarnings = class
  public
    Count: Integer;
    procedure Warning(const FileName, Message, Suggestion: UnicodeString; Line, Column: Integer);
  end;

procedure TWarnings.Warning(const FileName, Message, Suggestion: UnicodeString; Line, Column: Integer);
begin
  Inc(Count);
end;

procedure TestWarningsAreNotCached;
{ a module whose compile warns is never stored, so every run reports its warnings }
var Cache: TTestCache; Engine: TGocciaEngine; Warnings: TWarnings; Profile: TLangProfile; R: TGocciaRunResult;
  Got: UnicodeString; I: Integer;
begin
  WriteFile('lib.mjs', 'var legacy = 1;' + LineEnding + 'export const value = legacy + 1;');
  WriteFile('main.mjs', 'import { value } from "./lib.mjs";' + LineEnding + 'console.log(value);');
  Cache := TTestCache.Create;
  Warnings := TWarnings.Create;
  try
    for I := 1 to 2 do
    begin
      Engine := TGocciaEngine.Create;
      try
        Profile := Engine.Profile;
        Profile.WarningUnsupported := True;
        Engine.Profile := Profile;
        Engine.OnModuleWarning := Warnings.Warning;
        Warnings.Count := 0;
        Cache.ResetCounts;
        Got := RunMain(Cache, R, Engine);
        Check(Warnings.Count > 0, Format('run %d: no module warning (%s)', [I, Got]));
        if I = 2 then
          Check((Cache.Hits = 1) and (Cache.Stores = 0),
            Format('second run: %d hits, %d stores (the entry hits, the warning module compiles)', [Cache.Hits,
              Cache.Stores]));
      finally
        Engine.Free;
      end;
    end;
  finally
    Warnings.Free;
    Cache.Free;
  end;
  WriteLn('ok   a module whose compile warns is not stored, so its warnings are reported every run');
end;

procedure TestFailedRunLeavesNoHook;
{ an entry that does not compile ends its run's hooks: a later setup load does not reach the callbacks }
var Cache: TTestCache; Engine: TGocciaEngine; R: TGocciaRunResult; Err: UnicodeString;
begin
  WriteFile('main.mjs', 'export const = ;');
  WriteFile('globals.mjs', 'export const fromGlobals = 1;');
  Cache := TTestCache.Create;
  try
    Engine := TGocciaEngine.Create;
    try
      RunMain(Cache, R, Engine);
      Check(not R.Ok and not R.Compiled, 'the entry compiled: ' + R.ErrorText);
      Engine.ModuleCacheLookup := nil;
      Engine.ModuleCacheStore := nil;
      Engine.ModuleContentCheck := nil;
      Cache.ResetCounts;
      Err := '';
      Check(Engine.InjectModuleGlobals(Dir + 'globals.mjs', Err), 'globals module: ' + Err);
      Check((Cache.Lookups = 0) and (Cache.Log.Count = 0), 'a setup load after the failed run reached the callbacks: ' +
        Cache.Log.CommaText);
    finally
      Engine.Free;
    end;
  finally
    Cache.Free;
    DeleteFile(Dir + 'globals.mjs');
  end;
  WriteLn('ok   a run whose entry does not compile leaves no hook behind');
end;

type
  TThrowingWarnings = class
  public
    procedure Warning(const Message, Suggestion: UnicodeString; Line, Column: Integer);
  end;

procedure TThrowingWarnings.Warning(const Message, Suggestion: UnicodeString; Line, Column: Integer);
begin
  raise Exception.Create('warning handler refused');
end;

procedure TestThrowingWarningHandlerLeavesNoHook;
{ an entry warning whose handler raises ends the run there: its hooks end with it }
var Cache: TTestCache; Engine: TGocciaEngine; Thrower: TThrowingWarnings; Profile: TLangProfile; R: TGocciaRunResult;
  Err: UnicodeString; Raised: Boolean;
begin
  WriteFile('main.mjs', 'var legacy = 1;' + LineEnding + 'console.log(legacy);');
  WriteFile('globals.mjs', 'export const fromGlobals = 1;');
  Cache := TTestCache.Create;
  Thrower := TThrowingWarnings.Create;
  try
    Engine := TGocciaEngine.Create;
    try
      Profile := Engine.Profile;
      Profile.WarningUnsupported := True;
      Engine.Profile := Profile;
      Engine.OnWarning := Thrower.Warning;
      Raised := False;
      try
        RunMain(Cache, R, Engine);
      except
        on E: Exception do Raised := E.Message = 'warning handler refused';
      end;
      Check(Raised, 'the warning handler did not run');
      Engine.OnWarning := nil;
      Engine.ModuleCacheLookup := nil;
      Engine.ModuleCacheStore := nil;
      Engine.ModuleContentCheck := nil;
      Cache.ResetCounts;
      Err := '';
      Check(Engine.InjectModuleGlobals(Dir + 'globals.mjs', Err), 'globals module: ' + Err);
      Check((Cache.Lookups = 0) and (Cache.Stores = 0) and (Cache.Log.Count = 0),
        'a setup load after the refused warning reached the callbacks: ' + Cache.Log.CommaText);
    finally
      Engine.Free;
    end;
  finally
    Thrower.Free;
    Cache.Free;
    DeleteFile(Dir + 'globals.mjs');
  end;
  WriteLn('ok   a warning handler that raises leaves no hook behind');
end;

{ a module whose bytecode file would pass the 64 MiB limit every reader has (#3002): CompileArtifact refuses it with
  its size and the limit, and a run compiles and runs it but hands the store nothing for it, since no lookup's
  answer of that size is taken. An array literal takes two instructions an element, and a file 16 bytes an
  instruction. }
procedure TestOversizedModuleIsNotStored;
const
  ELEMENTS = 2200001;
var
  Cache: TTestCache; R: TGocciaRunResult; Engine: TGocciaEngine; Bytes: TBytes; Items, Source, Printed: UnicodeString;
  I: Integer; Compiled: Boolean;
begin
  SetLength(Items, (ELEMENTS - 1) * 2);
  for I := 0 to ELEMENTS - 2 do
  begin
    Items[I * 2 + 1] := '1';
    Items[I * 2 + 2] := ',';
  end;
  Source := 'export const big = [' + Items + '1];';
  WriteFile('big.mjs', string(Source));
  WriteFile('main.mjs', 'import { big } from "./big.mjs";' + LineEnding + 'console.log(big.length);');
  Cache := TTestCache.Create;
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.SourceKind := gskModule;
      { its own statement: the message below reads Bytes, and the compiler may evaluate a call's arguments in any
        order }
      Compiled := Engine.CompileArtifact(Dir + 'big.mjs', Source, Bytes, R);
      Check(not Compiled, Format('CompileArtifact returned a bytecode file of %d bytes, over the limit', [Length(Bytes)]));
      Check((Pos('exceeds the 67108864 byte limit', R.ErrorMessage) > 0) and (Pos('the bytecode file would be ', R.ErrorMessage) = 1),
        'CompileArtifact refused with: ' + R.ErrorMessage);
      Check(Length(Bytes) = 0, 'a refused CompileArtifact left bytes behind');
    finally
      Engine.Free;
    end;

    Printed := RunMain(Cache, R);
    Check(R.Ok and (Printed = '2200001'), 'filling run printed ' + Printed);
    Check((Cache.Lookups = 2) and (Cache.Hits = 0) and (Cache.Stores = 1) and (Cache.EntryFor('big.mjs') = ''),
      Format('filling run: %d lookups, %d hits, %d stores (only main.mjs fits a bytecode file)',
        [Cache.Lookups, Cache.Hits, Cache.Stores]));
    Cache.ResetCounts;
    Printed := RunMain(Cache, R);
    Check(R.Ok and (Printed = '2200001'), 'second run printed ' + Printed);
    Check((Cache.Lookups = 2) and (Cache.Hits = 1) and (Cache.Stores = 0),
      Format('second run: %d lookups, %d hits, %d stores (big.mjs compiles from source again)',
        [Cache.Lookups, Cache.Hits, Cache.Stores]));
  finally
    Cache.Free;
    DeleteFile(Dir + 'big.mjs');
  end;
  WriteLn('ok   a module whose bytecode file would pass the 64 MiB limit is refused by CompileArtifact and never stored');
end;

type
  TEntryWarnings = class
  public
    Count: Integer;
    procedure Warning(const Message, Suggestion: UnicodeString; Line, Column: Integer);
  end;

procedure TEntryWarnings.Warning(const Message, Suggestion: UnicodeString; Line, Column: Integer);
begin
  Inc(Count);
end;

procedure TestEntryModuleWarningsAreNotCached;
{ an entry module whose compile warns reports through OnWarning, not OnModuleWarning, and is not stored in the
  compiled module cache, so every run still reports its warnings }
var Cache: TTestCache; Engine: TGocciaEngine; EntryWarnings: TEntryWarnings; ModuleWarnings: TWarnings;
  Profile: TLangProfile; R: TGocciaRunResult; Got: UnicodeString; I: Integer;
begin
  WriteFile('main.mjs', 'var legacy = 1;' + LineEnding + 'export const value = 2;' + LineEnding +
    'console.log(value);');
  Cache := TTestCache.Create;
  EntryWarnings := TEntryWarnings.Create;
  ModuleWarnings := TWarnings.Create;
  try
    for I := 1 to 2 do
    begin
      Engine := TGocciaEngine.Create;
      try
        Profile := Engine.Profile;
        Profile.WarningUnsupported := True;
        Engine.Profile := Profile;
        Engine.OnWarning := EntryWarnings.Warning;
        Engine.OnModuleWarning := ModuleWarnings.Warning;
        EntryWarnings.Count := 0;
        ModuleWarnings.Count := 0;
        Cache.ResetCounts;
        Got := RunMain(Cache, R, Engine);
        Check(R.Ok and (Got = '2'), Format('entry warning run %d: %s', [I, Got]));
        Check(EntryWarnings.Count > 0, Format('entry warning run %d fired OnWarning 0 times', [I]));
        Check(ModuleWarnings.Count = 0, Format('entry warning run %d fired OnModuleWarning %d times',
          [I, ModuleWarnings.Count]));
        Check((Cache.Lookups = 1) and (Cache.Hits = 0) and (Cache.Stores = 0),
          Format('entry warning run %d: %d lookups, %d hits, %d stores (must not store)',
            [I, Cache.Lookups, Cache.Hits, Cache.Stores]));
      finally
        Engine.Free;
      end;
    end;
  finally
    ModuleWarnings.Free;
    EntryWarnings.Free;
    Cache.Free;
  end;
  WriteLn('ok   an entry module whose compile warns is not stored in the module compile cache');
end;

function TotalProfiledTokens: Int64;
var I: Integer; Prof: TGocciaCompileProfiler; Fn: TGocciaCompileFunctionProfile;
begin
  Result := 0;
  Prof := TGocciaCompileProfiler.Instance;
  if Prof = nil then Exit;
  for I := 0 to Prof.FunctionCount - 1 do
  begin
    Fn := Prof.GetFunction(I);
    if not Prof.IsExcluded(Fn.SourceFile) then
      Inc(Result, Fn.Tokens);
  end;
end;

procedure TestEntryModuleParsedOnce;
{ CompileArtifact and Run parse restricted module entries once (not twice), explicit BOM modules strip the BOM
  matching imported modules (1:1 link errors, hashbang after BOM accepted) while Script entries keep their BOM,
  unrestricted embedders keep the raw module parser, and cache fills/hits/reused engines leave no stale state (#3010) }
const
  SCRIPT_SRC = 'const a = 1;' + LineEnding + 'const b = a + 2;' + LineEnding + 'b;';
  MODULE_SRC = 'export const a = 1;' + LineEnding + 'const b = a + 2;' + LineEnding + 'b;';
var
  Engine: TGocciaEngine; Profile: TLangProfile; R: TGocciaRunResult; Bytes: TBytes; Cache: TTestCache;
  ModuleWarnings: TWarnings;
  ScriptTokens, ModuleFlagTokens, MjsTokens, DetectTokens, BomTokens, CacheFillTokens, ReusedTokens: Int64;
begin
  { CompileArtifact: script, --source-type=module, .mjs, detected .js, and BOM .mjs each scan once }
  TGocciaCompileProfiler.Initialize;
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.SourceKind := gskScript;
      Check(Engine.CompileArtifact(Dir + 'once.js', SCRIPT_SRC, Bytes, R) and not R.IsModule,
        'CompileArtifact script: ' + R.ErrorMessage);
      ScriptTokens := TotalProfiledTokens;
    finally
      Engine.Free;
    end;
  finally
    TGocciaCompileProfiler.Shutdown;
  end;

  TGocciaCompileProfiler.Initialize;
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.SourceKind := gskModule;
      Check(Engine.CompileArtifact(Dir + 'once.js', SCRIPT_SRC, Bytes, R) and R.IsModule,
        'CompileArtifact --source-type=module: ' + R.ErrorMessage);
      ModuleFlagTokens := TotalProfiledTokens;
    finally
      Engine.Free;
    end;
  finally
    TGocciaCompileProfiler.Shutdown;
  end;
  Check(ModuleFlagTokens = ScriptTokens,
    Format('CompileArtifact module scanned %d tokens, script scanned %d', [ModuleFlagTokens, ScriptTokens]));

  TGocciaCompileProfiler.Initialize;
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.SourceKind := gskDetect;
      Check(Engine.CompileArtifact(Dir + 'once.mjs', MODULE_SRC, Bytes, R) and R.IsModule,
        'CompileArtifact .mjs: ' + R.ErrorMessage);
      MjsTokens := TotalProfiledTokens;
    finally
      Engine.Free;
    end;
  finally
    TGocciaCompileProfiler.Shutdown;
  end;

  TGocciaCompileProfiler.Initialize;
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.SourceKind := gskDetect;
      Check(Engine.CompileArtifact(Dir + 'once-detect.js', MODULE_SRC, Bytes, R) and R.IsModule,
        'CompileArtifact detect .js: ' + R.ErrorMessage);
      DetectTokens := TotalProfiledTokens;
    finally
      Engine.Free;
    end;
  finally
    TGocciaCompileProfiler.Shutdown;
  end;
  Check((MjsTokens = ScriptTokens + 1) and (DetectTokens = MjsTokens),
    Format('CompileArtifact .mjs=%d, detect=%d, expected %d', [MjsTokens, DetectTokens, ScriptTokens + 1]));

  { Run with a leading BOM still parses once }
  TGocciaCompileProfiler.Initialize;
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.SourceKind := gskModule;
      Engine.ResultForm := grfString;
      R := Engine.Run(Dir + 'bom.mjs', #$FEFF + MODULE_SRC);
      Check(R.Ok and (R.ResultText = '3'), 'BOM Run: ' + R.ErrorMessage + ' / ' + R.ResultText);
      BomTokens := TotalProfiledTokens;
    finally
      Engine.Free;
    end;
  finally
    TGocciaCompileProfiler.Shutdown;
  end;
  Check(BomTokens = MjsTokens,
    Format('BOM module Run scanned %d tokens, expected %d', [BomTokens, MjsTokens]));

  { Explicit BOM module entries match imported modules (leading BOM stripped: 1:1 link errors, 1:14 syntax error,
    hashbang after BOM accepted); Script entries keep their leading BOM; BOM-detected .js modules still run and
    compile cleanly via the fallback path }
  WriteFile('bom-dep.mjs', 'export const present = 1;');
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    Engine.ResultForm := grfString;
    R := Engine.Run(Dir + 'bom-link.mjs', #$FEFF + 'import { missing } from "./bom-dep.mjs";');
    Check(not R.Ok and (R.ErrorName = 'SyntaxError') and (R.ErrorLine = 1) and (R.ErrorColumn = 1),
      Format('BOM module link error: ok=%s %s at %d:%d', [BoolToStr(R.Ok, True), R.ErrorName, R.ErrorLine, R.ErrorColumn]));
    R := Engine.Run(Dir + 'bom-err.mjs', #$FEFF + 'export const = 1;');
    Check(not R.Ok and (R.ErrorName = 'SyntaxError') and (R.ErrorLine = 1) and (R.ErrorColumn = 14),
      Format('BOM module syntax error: ok=%s %s at %d:%d', [BoolToStr(R.Ok, True), R.ErrorName, R.ErrorLine, R.ErrorColumn]));
    R := Engine.Run(Dir + 'bom-hashbang.mjs', #$FEFF + '#!/usr/bin/env goccia' + LineEnding + MODULE_SRC);
    Check(R.Ok and (R.ResultText = '3'), 'BOM module hashbang: ' + R.ErrorMessage + ' / ' + R.ResultText);

    Engine.SourceKind := gskDetect;
    R := Engine.Run(Dir + 'bom-hashbang.js', #$FEFF + '#!/usr/bin/env node' + LineEnding + 'const x = 1;');
    Check(not R.Ok and (R.ErrorName = 'SyntaxError') and (R.ErrorLine = 1) and (R.ErrorColumn = 2),
      Format('BOM script hashbang: ok=%s %s at %d:%d', [BoolToStr(R.Ok, True), R.ErrorName, R.ErrorLine, R.ErrorColumn]));
    R := Engine.Run(Dir + 'bom-err.js', #$FEFF + 'const = 1;');
    Check(not R.Ok and (R.ErrorName = 'SyntaxError') and (R.ErrorLine = 1) and (R.ErrorColumn = 8),
      Format('BOM script syntax error: ok=%s %s at %d:%d', [BoolToStr(R.Ok, True), R.ErrorName, R.ErrorLine, R.ErrorColumn]));
    R := Engine.Run(Dir + 'bom-detect.js', #$FEFF + MODULE_SRC);
    Check(R.Ok and R.IsModule and (R.ResultText = '3'), 'BOM detect module Run: ' + R.ErrorMessage + ' / ' + R.ResultText);
    Check(Engine.CompileArtifact(Dir + 'bom-detect-link.js', #$FEFF + 'import { missing } from "./bom-dep.mjs";', Bytes, R) and R.IsModule,
      'BOM detect CompileArtifact: ' + R.ErrorMessage);
  finally
    Engine.Free;
  end;

  { Unrestricted embedders (Profile.Restricted = False) keep the raw module parser (no JSX) even under eager
    compilation such as CompileArtifact or ModuleCacheStore }
  Cache := TTestCache.Create;
  try
    Engine := TGocciaEngine.Create;
    try
      Profile := Engine.Profile;
      Profile.Restricted := False;
      Engine.Profile := Profile;
      Engine.SourceKind := gskModule;
      Engine.ModuleCacheStore := Cache.Store;
      R := Engine.Run(Dir + 'unr-jsx.mjs', 'export const el = <div/>;');
      Check(not R.Ok and (R.ErrorName = 'SyntaxError'),
        'unrestricted Run must use raw parser (reject JSX): ' + R.ErrorName + ': ' + R.ErrorMessage);
      Check(not Engine.CompileArtifact(Dir + 'unr-jsx.mjs', 'export const el = <div/>;', Bytes, R) and
        (R.ErrorName = 'SyntaxError'),
        'unrestricted CompileArtifact must use raw parser (reject JSX): ' + R.ErrorName + ': ' + R.ErrorMessage);
    finally
      Engine.Free;
    end;
  finally
    Cache.Free;
  end;

  { CompileArtifact reports restricted-profile module warnings through OnModuleWarning once }
  ModuleWarnings := TWarnings.Create;
  try
    Engine := TGocciaEngine.Create;
    try
      Profile := Engine.Profile;
      Profile.WarningUnsupported := True;
      Engine.Profile := Profile;
      Engine.SourceKind := gskModule;
      Engine.OnModuleWarning := ModuleWarnings.Warning;
      Check(Engine.CompileArtifact(Dir + 'warn-artifact.mjs', 'export var x = 1;', Bytes, R) and R.IsModule,
        'CompileArtifact warning module: ' + R.ErrorMessage);
      Check(ModuleWarnings.Count = 1,
        Format('CompileArtifact fired OnModuleWarning %d times, expected 1', [ModuleWarnings.Count]));
    finally
      Engine.Free;
    end;
  finally
    ModuleWarnings.Free;
  end;

  { A filling module-cache run parses the entry once, stores it, a reused engine hits FindModule cleanly, and a
    cache hit with an import runs cleanly }
  Cache := TTestCache.Create;
  try
    WriteFile('cache-dep.mjs', 'export const dep = 2;');
    TGocciaCompileProfiler.Initialize;
    try
      Engine := TGocciaEngine.Create;
      try
        Engine.SourceKind := gskModule;
        Engine.ResultForm := grfString;
        Engine.ModuleCacheLookup := Cache.Lookup;
        Engine.ModuleCacheStore := Cache.Store;
        R := Engine.Run(Dir + 'cached-once.mjs', MODULE_SRC);
        Check(R.Ok and (R.ResultText = '3'), 'cache fill Run: ' + R.ErrorMessage);
        CacheFillTokens := TotalProfiledTokens;
        { Running the same entry again on the same engine parses once in HostCompileEntry then hits FindModule }
        R := Engine.Run(Dir + 'cached-once.mjs', MODULE_SRC);
        Check(R.Ok, 'reused engine same entry: ' + R.ErrorMessage);
        ReusedTokens := TotalProfiledTokens;
      finally
        Engine.Free;
      end;
    finally
      TGocciaCompileProfiler.Shutdown;
    end;
    Check((Cache.Lookups = 1) and (Cache.Hits = 0) and (Cache.Stores = 1),
      Format('cache fill: %d lookups, %d hits, %d stores', [Cache.Lookups, Cache.Hits, Cache.Stores]));
    Check(CacheFillTokens = MjsTokens,
      Format('cache fill module Run scanned %d tokens, expected %d', [CacheFillTokens, MjsTokens]));
    Check(ReusedTokens = CacheFillTokens + MjsTokens,
      Format('reused engine scanned %d total tokens, expected %d', [ReusedTokens, CacheFillTokens + MjsTokens]));

    { Cache hit on a fresh engine with an import succeeds cleanly }
    Engine := TGocciaEngine.Create;
    try
      Engine.SourceKind := gskModule;
      Engine.ResultForm := grfString;
      Engine.ModuleCacheLookup := Cache.Lookup;
      Engine.ModuleCacheStore := Cache.Store;
      R := Engine.Run(Dir + 'cached-with-dep.mjs', 'import { dep } from "./cache-dep.mjs";' + LineEnding + 'dep + 1;');
      Check(R.Ok and (R.ResultText = '3'), 'cache fill with dep: ' + R.ErrorMessage);
    finally
      Engine.Free;
    end;
    Cache.ResetCounts;
    Engine := TGocciaEngine.Create;
    try
      Engine.SourceKind := gskModule;
      Engine.ResultForm := grfString;
      Engine.ModuleCacheLookup := Cache.Lookup;
      R := Engine.Run(Dir + 'cached-with-dep.mjs', 'import { dep } from "./cache-dep.mjs";' + LineEnding + 'dep + 1;');
      Check(R.Ok and (R.ResultText = '3'), 'cache hit with dep: ' + R.ErrorMessage);
    finally
      Engine.Free;
    end;
    Check((Cache.Lookups = 2) and (Cache.Hits = 2) and (Cache.Stores = 0),
      Format('cache hit with dep: %d lookups, %d hits, %d stores (expected 2/2/0)',
        [Cache.Lookups, Cache.Hits, Cache.Stores]));
  finally
    Cache.Free;
  end;
  WriteLn('ok   CompileArtifact and Run parse a module entry once across module modes, BOM, and cache fill');
end;

begin
  Dir := IncludeTrailingPathDelimiter(CreateUniqueTempDir('goccia-module-cache-'));
  try
  try
    TestFillThenHit;
    TestRefusedEntries;
    TestCompletionIsPartOfTheKey;
    TestLinkErrorLocations;
    TestReloadOnReusedEngine;
    TestSuspensionKeepsCompiledLiveness;
    TestWarningsAreNotCached;
    TestEntryModuleWarningsAreNotCached;
    TestEntryModuleParsedOnce;
    TestFailedRunLeavesNoHook;
    TestThrowingWarningHandlerLeavesNoHook;
    TestClassErrorsMatch;
    TestOversizedModuleIsNotStored;
  except
    on E: ECheckFailed do
    begin
      WriteLn(ErrOutput, 'FAIL ', E.Message);
      ExitCode := 1;
    end;
  end;
  finally
    RemoveTempTree(Dir);
  end;
end.
