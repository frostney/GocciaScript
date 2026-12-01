program FreeTemplatesTest;

{ An embedder that compiles a module only to read its bytecode gives the templates back with a mark taken before the
  compile (Goccia.Instructions' TemplateMark and FreeTemplatesFrom), while its engine keeps running code compiled
  before the mark. Compiles released this way leave the heap flat; without the release each one keeps its template
  tree until the engine ends. A lazy compile's release frees its stubs too. A mark outside the list is refused.
  Prints "Free templates: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Compiler,
  Goccia.Embed,
  Goccia.Eval,
  Goccia.Instructions;

const
  WARM_UP = 5;
  COMPILES = 50;
  { the allocator's own slack over COMPILES released compiles; one compile of SOURCE keeps several kilobytes }
  MAX_GROWTH = 4 * 1024;
  SOURCE =
    'export const area = (w: number, h: number): number => w * h;' + #10 +
    'export class Box {' + #10 +
    '  w: number; h: number;' + #10 +
    '  constructor(w: number, h: number) { this.w = w; this.h = h; }' + #10 +
    '  size(): number { return area(this.w, this.h); }' + #10 +
    '}' + #10 +
    'export const boxes = [1, 2, 3].map((n) => new Box(n, n + 1));' + #10 +
    'export const total = (): number => { let t = 0; for (const b of boxes) t += b.size(); return t; };' + #10;
  { the same module without its types: the lazy compile's pre-parser reads JavaScript (a TypeScript file compiles now) }
  SOURCE_JS =
    'export const area = (w, h) => w * h;' + #10 +
    'export class Box {' + #10 +
    '  w; h;' + #10 +
    '  constructor(w, h) { this.w = w; this.h = h; }' + #10 +
    '  size() { return area(this.w, this.h); }' + #10 +
    '}' + #10 +
    'export const boxes = [1, 2, 3].map((n) => new Box(n, n + 1));' + #10 +
    'export const total = () => { let t = 0; for (const b of boxes) t += b.size(); return t; };' + #10;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ Whether a compiled module's functions wait as lazy stubs (compiled on their first call). }
function HasLazyChild(T: PFuncTemplate): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(T^.Children) do
    if (T^.Children[I] <> nil) and (T^.Children[I]^.Lazy <> nil) then Exit(True);
end;

{ One compile of SOURCE into templates the caller never runs: the number of templates it registered. A lazy compile
  runs under an unrestricted profile (a restricted one compiles every function now) and must make stubs. }
function CompileTop(AEager: Boolean; out T: PFuncTemplate): Integer;
var
  Info: TModuleInfo;
  Err, ErrName: UnicodeString;
  Before: Integer;
  Saved: TLangProfile;
begin
  Before := TemplateMark;
  Saved := ActiveProfile;
  if not AEager then SetActiveProfile(Default(TLangProfile));
  SetEagerCompile(AEager);
  try
    if AEager then
      Check(ParseAndCompileModule(SOURCE, '/compiled.ts', 0, T, Info, Err, ErrName), 'compile: ' + Err)
    else
      Check(ParseAndCompileModule(SOURCE_JS, '/compiled.js', 0, T, Info, Err, ErrName), 'compile: ' + Err);
    if not AEager then Check(HasLazyChild(T), 'the lazy compile made no lazy stub');
  finally
    SetEagerCompile(False);
    SetActiveProfile(Saved);
    Info.Free;
  end;
  Result := TemplateMark - Before;
end;

function CompileOnly(AEager: Boolean): Integer;
var
  T: PFuncTemplate;
begin
  Result := CompileTop(AEager, T);
end;

{ The lazy stubs a compiled module holds, in its whole template tree. }
function LazyStubs(T: PFuncTemplate): Integer;
var
  I: Integer;
begin
  Result := 0;
  if T = nil then Exit;
  if T^.Lazy <> nil then Inc(Result);
  for I := 0 to High(T^.Children) do Inc(Result, LazyStubs(T^.Children[I]));
end;

var
  OriginalFreeLazyStub: procedure(P: Pointer);
  StubsFreed: Integer;

procedure CountingFreeLazyStub(P: Pointer);
begin
  Inc(StubsFreed);
  OriginalFreeLazyStub(P);
end;

procedure CompileAndRelease(AEager: Boolean);
var
  Mark: Integer;
begin
  Mark := TemplateMark;
  Check(CompileOnly(AEager) > 0, 'the compile registered no template');
  FreeTemplatesFrom(Mark);
  Check(TemplateMark = Mark, 'the list is back at its mark');
end;

function Run(AEngine: TGocciaEngine; const ASource: UnicodeString): TGocciaRunResult;
begin
  Result := AEngine.Run('/main.js', ASource);
  Check(Result.Ok, 'run: ' + Result.ErrorMessage);
end;

var
  KeptByOne, LazyKept, LazyReleasedKeeps: PtrInt;

procedure ReleasedCompilesLeaveTheHeapFlat(AEngine: TGocciaEngine);
var
  I: Integer;
  Before, Kept, After: PtrInt;
begin
  for I := 1 to WARM_UP do CompileAndRelease(True);
  { what one compile keeps when it is not released: the growth this test would see per compile without the API }
  Before := GetFPCHeapStatus.CurrHeapUsed;
  I := TemplateMark;
  CompileOnly(True);
  Kept := GetFPCHeapStatus.CurrHeapUsed - Before;
  FreeTemplatesFrom(I);
  KeptByOne := Kept;
  Check(Kept > MAX_GROWTH, 'one compile kept only ' + IntToStr(Kept) + ' bytes, too few for the bound to tell');
  Before := GetFPCHeapStatus.CurrHeapUsed;
  for I := 1 to COMPILES do CompileAndRelease(True);
  After := GetFPCHeapStatus.CurrHeapUsed;
  Check(After - Before <= MAX_GROWTH, 'the heap grew by ' + IntToStr(After - Before) + ' bytes over ' +
    IntToStr(COMPILES) + ' released compiles (one unreleased compile keeps ' + IntToStr(Kept) + ')');
end;

procedure EarlierCodeStillRuns(AEngine: TGocciaEngine);
begin
  { a function compiled and run before the marks, called after every release }
  Run(AEngine, 'if (globalThis.earlier(6, 7) !== 42) throw new Error("earlier code after the releases");');
end;

{ A lazy compile's release frees its templates and stubs; only the source it records stays until the engine ends,
  so a released lazy compile keeps far less than an unreleased one. }
procedure LazyCompileReleases;
var
  I, M, Stubs: Integer;
  Top: PFuncTemplate;
  Before, Kept, PerCompile: PtrInt;
begin
  for I := 1 to WARM_UP do CompileAndRelease(False);
  { the release frees every stub the compile made, through the lazy unit's hook }
  M := TemplateMark;
  CompileTop(False, Top);
  Stubs := LazyStubs(Top);
  Check(Stubs > 0, 'the lazy compile made no stub');
  OriginalFreeLazyStub := FreeLazyStubHook;
  StubsFreed := 0;
  FreeLazyStubHook := @CountingFreeLazyStub;
  try
    FreeTemplatesFrom(M);
  finally
    FreeLazyStubHook := OriginalFreeLazyStub;
  end;
  Check(StubsFreed = Stubs, 'the release freed ' + IntToStr(StubsFreed) + ' of the compile''s ' + IntToStr(Stubs) +
    ' lazy stubs');
  Before := GetFPCHeapStatus.CurrHeapUsed;
  M := TemplateMark;
  CompileOnly(False);
  Kept := GetFPCHeapStatus.CurrHeapUsed - Before;
  FreeTemplatesFrom(M);
  Before := GetFPCHeapStatus.CurrHeapUsed;
  for I := 1 to COMPILES do CompileAndRelease(False);
  PerCompile := (GetFPCHeapStatus.CurrHeapUsed - Before) div COMPILES;
  LazyKept := Kept;
  LazyReleasedKeeps := PerCompile;
  Check(PerCompile * 2 < Kept, 'a released lazy compile kept ' + IntToStr(PerCompile) + ' bytes, an unreleased one ' +
    IntToStr(Kept));
end;

procedure MarkOutsideTheListIsRefused;
var
  Refused: Boolean;
begin
  Refused := False;
  try
    FreeTemplatesFrom(TemplateMark + 1);
  except
    on E: EArgumentOutOfRangeException do Refused := True;
  end;
  Check(Refused, 'a mark past the list is refused');
  Refused := False;
  try
    FreeTemplatesFrom(-1);
  except
    on E: EArgumentOutOfRangeException do Refused := True;
  end;
  Check(Refused, 'a negative mark is refused');
  { a mark at the end frees nothing }
  FreeTemplatesFrom(TemplateMark);
end;

var
  E: TGocciaEngine;
  Err: UnicodeString;
begin
  E := TGocciaEngine.Create;
  try
    E.SourceKind := gskScript;
    E.ExposeTimers := False;
    Check(E.PrepareHost(Err), 'prepare: ' + Err);
    Run(E, 'globalThis.earlier = (a, b) => a * b; earlier(1, 2);');
    ReleasedCompilesLeaveTheHeapFlat(E);
    LazyCompileReleases;
    MarkOutsideTheListIsRefused;
    EarlierCodeStillRuns(E);
  finally
    E.Free;
  end;
  WriteLn('Free templates: passed (one compile kept ', KeptByOne, ' bytes until released; a lazy one ', LazyKept,
    ', of which its recorded source keeps ', LazyReleasedKeeps, ' after the release)');
end.
