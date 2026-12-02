program ModuleCompileCacheTest;

{ An embedder's compiled module cache (TGocciaEngine.ModuleCacheLookup and ModuleCacheStore, docs/embedding.md):
  a run that fills it and a run that hits it print the same, report errors at the same place and keep a changed file
  reloading; an entry the cache answers with that does not fit (damaged, another profile, another path) compiles
  from source instead. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  Generics.Collections,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI;

type
  TTestCache = class
  public
    Entries: TDictionary<UnicodeString, RawByteString>;
    Lookups, Hits, Stores: Integer;
    { what the next lookups answer instead of a stored entry, for the module whose path ends with OverridePath }
    OverridePath: UnicodeString;
    OverrideBytes: RawByteString;
    constructor Create;
    destructor Destroy; override;
    class function KeyOf(const Path, Source: UnicodeString; Completion: Boolean): UnicodeString; static;
    function Lookup(const Path, Source: UnicodeString; Completion: Boolean; out Bytes: RawByteString): Boolean;
    procedure Store(const Path, Source: UnicodeString; Completion: Boolean; const Bytes: RawByteString);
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

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then
  begin
    WriteLn(ErrOutput, 'FAIL ', AMessage);
    Halt(1);
  end;
end;

constructor TTestCache.Create;
begin
  inherited Create;
  Entries := TDictionary<UnicodeString, RawByteString>.Create;
end;

destructor TTestCache.Destroy;
begin
  Entries.Free;
  inherited;
end;

class function TTestCache.KeyOf(const Path, Source: UnicodeString; Completion: Boolean): UnicodeString;
begin
  Result := Path + #0 + Source + #0 + BoolToStr(Completion, True);
end;

function TTestCache.Lookup(const Path, Source: UnicodeString; Completion: Boolean; out Bytes: RawByteString): Boolean;
begin
  Inc(Lookups);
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

procedure TTestCache.ResetCounts;
begin
  Lookups := 0;
  Hits := 0;
  Stores := 0;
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
    end
    else
    begin
      Engine.ModuleCacheLookup := nil;
      Engine.ModuleCacheStore := nil;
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
  WriteLn('ok   entries that fail the bytecode checks, another path''s and another profile''s compile from source');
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
    Check(Cache.Hits = 2, Format('cached completion: %d hits', [Cache.Hits]));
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
    Check(Cache.Hits = 2, Format('link error run: %d hits', [Cache.Hits]));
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
    { collections all through the runs; stress stays off while an engine is created or freed (#2549) }
    GCStress := True;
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
      GCStress := False;
      Engine.Free;
    end;
  end;
var Cache: TTestCache; Plain, Cached: UnicodeString;
begin
  begin
    Plain := Sequence(nil);
    Check(Pos('goodbye cache', Plain) > 0, 'uncached reused engine did not reload the changed file: ' + Plain);
    Cache := TTestCache.Create;
    try
      Cached := Sequence(Cache);
      Cache.ResetCounts;
      Cached := Sequence(Cache);
      Check(Cache.Hits > 0, 'reused engine: no hits');
      Check(Cached = Plain, 'reused engine, cached: ' + Cached + LineEnding + 'uncached: ' + Plain);
    finally
      Cache.Free;
    end;
  end;
  WriteLn('ok   a reused engine with collections keeps reloading a changed module file');
end;

begin
  Dir := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'goccia-module-cache-' + IntToStr(GetProcessID) +
    PathDelim;
  ForceDirectories(Dir);
  try
    TestFillThenHit;
    TestRefusedEntries;
    TestCompletionIsPartOfTheKey;
    TestLinkErrorLocations;
    TestReloadOnReusedEngine;
  finally
    DeleteFile(Dir + 'main.mjs');
    DeleteFile(Dir + 'lib.mjs');
    RemoveDir(Dir);
  end;
end.
