program LazyBytecodeBodiesTest;

{ An embedder that links a bytecode file into its program loads it with aloLazyBodies (Goccia.Artifact): the functions in
  it are read and verified on their first call. The program runs as one loaded whole does, whatever was called before
  what; only the called functions' bodies are read, so the load takes far less memory; a class is read with its field
  initializers; aloWithoutSource leaves the source texts out, and Function.prototype.toString answers as for a built-in.
  A damaged body is a SyntaxError at each call of its function, nothing of it runs, and the rest of the program does.
  Prints "Lazy bytecode bodies: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Artifact,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Instructions,
  Goccia.Lazy,
  Goccia.VM;

const
  PROGRAM_JS =
    '{' + #10 + { a block of its own: the test runs the program more than once in one realm }
    'const order = [];' + #10 +
    'const twice = (n) => n * 2;' + #10 +
    'const deep = (n) => { const inner = (m) => { const leaf = () => n + m; return leaf(); }; return inner(1); };' + #10 +
    'function* count(to) { for (let i = 0; i < to; i++) yield i; }' + #10 +
    'const later = async (n) => { await null; order.push("later " + n); return n; };' + #10 +
    'class Base { tag = "base"; static made = 0; #own = twice(4); constructor() { Base.made++; }' +
    ' own() { return this.#own; } get label() { return this.tag + "!"; } }' + #10 +
    'class Derived extends Base { list = [1, 2].map((n) => n + this.own()); static { order.push("static"); } }' + #10 +
    'const tagged = (parts, ...values) => parts.raw.join("|") + values.join(",");' + #10 +
    'const text = () => tagged`a${1}b${2}c`;' + #10 +
    'const guarded = () => { try { throw new Error("thrown"); } catch (e) { return e.message; } finally { order.push("finally"); } };' + #10 +
    'function unused(a, b) { return "never called " + a + b + [1, 2, 3, 4].map((n) => n * a).join() + /x+/.exec(b); }' + #10 +
    'globalThis.answers = () => {' + #10 +
    '  const d = new Derived();' + #10 +
    '  later(3);' + #10 +
    '  return JSON.stringify([twice(21), twice(1), deep(5), [...count(3)], d.own(), d.label, d.list, Base.made, text(),' +
    ' guarded(), order, unused.length, unused.name, typeof later]);' + #10 +
    '};' + #10 +
    'globalThis.source = () => twice.toString();' + #10 +
    'const damaged = () => { order.push("damaged body ran"); return "ran"; };' + #10 +
    'globalThis.damaged = damaged;' + #10 +
    'globalThis.log = () => order.join();' + #10;
  ANSWERS = '[42,2,6,[0,1,2],8,"base!",[9,10],1,"a|b|c1,2","thrown",["static","finally"],2,"unused","function"]';

  { functions of the program that are never called: most of a library a program links }
  NEVER_CALLED = 100;

{ the program's source, with the functions it never calls }
function ProgramSource: UnicodeString;
var
  I: Integer;
begin
  Result := PROGRAM_JS;
  for I := 1 to NEVER_CALLED do
    Result := Result + 'const never' + IntToStr(I) + ' = (a, b) => { const c = a.map((n) => n * b); return c.length > ' +
      IntToStr(I) + ' ? c.join("-") : { c, b, at: [' + IntToStr(I) + ', a[0]] }; };' + #10;
  Result := Result + '}' + #10;
end;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ the functions of T's tree that wait for their first call, and all of them that were read }
procedure Count(T: PFuncTemplate; var AWaiting, ARead: Integer);
var
  I: Integer;
begin
  if T^.Lazy <> nil then
  begin
    Inc(AWaiting);
    Exit;
  end;
  Inc(ARead);
  for I := 0 to High(T^.Children) do Count(T^.Children[I], AWaiting, ARead);
end;

function ChildNamed(T: PFuncTemplate; const AName: UnicodeString): PFuncTemplate;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to High(T^.Children) do
    if (T^.Children[I]^.Name <> nil) and (StrToUnicode(T^.Children[I]^.Name) = AName) then Exit(T^.Children[I]);
end;

{ the program loaded from ABytes and run }
function LoadAndRun(const ABytes: TBytes; AOptions: TGocciaArtifactLoadOptions): PFuncTemplate;
var
  A: TGocciaArtifact;
  Err: UnicodeString;
  Closure: TValue;
begin
  Err := '';
  if not LoadArtifact(PByte(ABytes), Length(ABytes), '/program.js', 0, A, Err, AOptions) then
    raise Exception.Create('load: ' + Err);
  Result := A.Top;
  Check(MakeScriptClosure(A.Top, Closure), 'closure');
  PushRoot(Closure);
  try
    Check(CallValue(RootAt(TempTop - 1), VUndefined, nil, 0, Closure), 'the program threw');
  finally
    PopRoots(1);
  end;
end;

{ whether a load that reads everything takes ABytes }
function LoadsWhole(const ABytes: TBytes): Boolean;
var
  A: TGocciaArtifact;
  Err: UnicodeString;
begin
  Err := '';
  Result := LoadArtifact(PByte(ABytes), Length(ABytes), '/program.js', 0, A, Err);
end;

function Run(AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/caller.js', ASource);
  Check(R.Ok, 'run: ' + R.ErrorMessage);
  Result := R.ResultText;
end;

{ what the call ASource throws }
function Thrown(AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
begin
  Result := Run(AEngine, 'try { ' + ASource + '; "nothing"; } catch (e) { e.name + ": " + e.message; }');
end;

const
  DAMAGE: array[0..1] of UnicodeString = ('its first instruction', 'its length of code');

var
  E: TGocciaEngine;
  Bytes, Damaged: TBytes;
  Compiled: TGocciaRunResult;
  Err, Answer: UnicodeString;
  Profile: TLangProfile;
  Whole, Later, Inner: PFuncTemplate;
  Before, WholeKept, LaterKept: PtrInt;
  Waiting, WaitingAfter, WereRead, All, I, At, N: Integer;
begin
  E := TGocciaEngine.Create;
  try
    E.SourceKind := gskScript;
    E.ResultForm := grfString;
    E.ExposeTimers := False;
    Profile := E.Profile;
    Profile.FuncDecl := True;
    Profile.ForLoop := True;
    E.Profile := Profile;
    if not E.PrepareHost(Err) then raise Exception.Create('prepare: ' + Err);
    if not E.CompileArtifact('/program.js', ProgramSource, Bytes, Compiled) then
      raise Exception.Create('compile: ' + Compiled.ErrorMessage);
    { a first load, for what the engine keeps once: its atoms }
    LoadAndRun(Bytes, []);

    Before := GetFPCHeapStatus.CurrHeapUsed;
    Whole := LoadAndRun(Bytes, []);
    WholeKept := GetFPCHeapStatus.CurrHeapUsed - Before;
    Waiting := 0;
    All := 0;
    Count(Whole, Waiting, All);
    Check(Waiting = 0, 'a load without the option left a function for its first call');
    Answer := Run(E, 'answers()');
    Check(Answer = ANSWERS, 'loaded whole: ' + Answer);
    Answer := Run(E, 'source()');
    Check(Answer = '(n) => n * 2', 'the source text of a load that keeps it: ' + Answer);

    Before := GetFPCHeapStatus.CurrHeapUsed;
    Later := LoadAndRun(Bytes, [aloLazyBodies, aloWithoutSource]);
    LaterKept := GetFPCHeapStatus.CurrHeapUsed - Before;
    Check(LaterKept * 2 < WholeKept, 'a load that leaves the bodies kept ' + IntToStr(LaterKept) + ' bytes, one whole ' +
      IntToStr(WholeKept));
    Waiting := 0;
    WereRead := 0;
    Count(Later, Waiting, WereRead);
    { the program, the two constructors and what makes their fields; the static block ran }
    Check((Waiting > 10) and (WereRead < All div 2), 'left for later: ' + IntToStr(Waiting) + ', read: ' +
      IntToStr(WereRead) + ' of ' + IntToStr(All));
    Answer := Run(E, 'answers()');
    Check(Answer = ANSWERS, 'read on its first call: ' + Answer);
    WaitingAfter := 0;
    WereRead := 0;
    Count(Later, WaitingAfter, WereRead);
    Check(WaitingAfter < Waiting, 'the calls read no body');
    Check(ChildNamed(Later, 'unused')^.Lazy <> nil, 'a function never called was read');
    Check(ChildNamed(Later, 'twice')^.Lazy = nil, 'a function that was called still waits');
    Answer := Run(E, 'source()');
    Check(Answer = 'function twice() { [native code] }', 'the source text of a load without it: ' + Answer);

    { a body with an unknown instruction, and one whose code would pass the file's end }
    for I := 0 to High(DAMAGE) do
    begin
      Damaged := Copy(Bytes, 0, Length(Bytes));
      { a load of these bytes finds where the body of damaged() starts }
      Inner := ChildNamed(LoadAndRun(Damaged, [aloLazyBodies]), 'damaged');
      At := PLazyStub(Inner^.Lazy)^.SnapPos - PByte(Damaged);
      if I = 0 then
        { past the code's length and its entry }
        for N := 8 to 15 do Damaged[At + N] := $FF
      else
        for N := 0 to 2 do Damaged[At + N] := $FF;
      Err := '';
      Check(not LoadsWhole(Damaged), 'a whole load accepts a function damaged in ' + DAMAGE[I]);
      LoadAndRun(Damaged, [aloLazyBodies]);
      for N := 1 to 2 do
      begin
        Answer := Thrown(E, 'damaged()');
        Check(Copy(Answer, 1, 13) = 'SyntaxError: ', 'call ' + IntToStr(N) + ' of a function damaged in ' + DAMAGE[I] +
          ': ' + Answer);
      end;
      Check(Run(E, 'log()') = 'static', 'a damaged function ran: ' + Run(E, 'log()'));
      Answer := Run(E, 'answers()');
      Check(Answer = ANSWERS, 'the rest of a program with a damaged function: ' + Answer);
    end;
  finally
    E.Free;
  end;
  WriteLn('Lazy bytecode bodies: passed (a load kept ', LaterKept, ' bytes, a whole one ', WholeKept, ')');
end.
