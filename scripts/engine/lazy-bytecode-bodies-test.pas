program LazyBytecodeBodiesTest;

{ An embedder that links a bytecode file into its program loads it with aloLazyBodies (Goccia.Artifact): the functions in
  it are read and verified on their first call. The program runs as one loaded whole does, whatever was called before
  what; only the called functions' bodies are read, so the load takes far less memory; a class is read with its field
  initializers; aloWithoutSource leaves the source texts out, and Function.prototype.toString answers as for a built-in.
  A damaged body is a SyntaxError at each call of its function, nothing of it runs or stays, and the rest of the program
  does run. A damage to what a closure is made from is refused by the load. The run's limits stop the reading of a body,
  and a later call reads it. A collection frees what a function dropped before the call that waits, whose callee's body
  was read by that call. A loaded constructor of a class with fields is one the inliner takes, as a compiled one is.
  A compiled loop calls functions of every kind for the first time, and gets from them what it gets from a program loaded
  whole.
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
  Goccia.Modules,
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
    'function damaged() { const inner = () => order; inner().push("damaged body ran"); return "ran"; }' + #10 +
    'globalThis.damaged = damaged;' + #10 +
    { functions of other kinds, each with a constant of its own to damage: MARKS }
    'globalThis.inAsync = async () => 90071992547409931n;' + #10 +
    'globalThis.inGenerator = () => [...(function* () { yield 90071992547409932n; })()];' + #10 +
    'globalThis.inGetter = () => ({ get it() { return 90071992547409933n; } }).it;' + #10 +
    'globalThis.inField = () => new (class { first = 1; value = 90071992547409934n; })().value;' + #10 +
    'globalThis.inFieldFunction = () => new (class { value = (() => 90071992547409935n)(); })().value;' + #10 +
    'globalThis.log = () => order.join();' + #10;
  ANSWERS = '[42,2,6,[0,1,2],8,"base!",[9,10],1,"a|b|c1,2","thrown",["static","finally"],2,"unused","function"]';

  { hot() loops until it is compiled, then calls the others for the first time, often enough that they are compiled too }
  HOT_JS =
    '{' + #10 +
    'const late = (n) => { let s = 0; for (let i = 0; i < 40; i++) s += i % 7 + n; return s; };' + #10 +
    'const nested = (n) => { const inner = (m) => { const leaf = () => n * 2 + m; return leaf(); }; return inner(n); };' + #10 +
    'function* upTo(n) { for (let i = 0; i < n; i++) yield i; }' + #10 +
    'class Late { #n; y = 5; constructor(n) { this.#n = n; } add(m) { return this.#n + m; } get half() { return this.#n / 2; } }' + #10 +
    'const make = (n) => new Late(n);' + #10 +
    'const made = make(8);' + #10 +
    'globalThis.hot = () => {' + #10 +
    '  let s = 0;' + #10 +
    '  for (let i = 0; i < 6000; i++) {' + #10 +
    '    if (i < 3000) { s += i & 3; continue; }' + #10 +
    '    s += late(i & 7) + nested(i & 7) + made.add(i & 7) + made.half + make(i & 7).add(1) + made.y;' + #10 +
    '    if ((i & 7) === 0) for (const v of upTo(4)) s += v;' + #10 +
    '  }' + #10 +
    '  return s;' + #10 +
    '};' + #10 +
    '}' + #10;
  HOT_LATER: array[0..2] of UnicodeString = ('late', 'nested', 'upTo');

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

{ why a load refuses ABytes, '' when it takes them }
function Refusal(const ABytes: TBytes; AOptions: TGocciaArtifactLoadOptions): UnicodeString;
var
  A: TGocciaArtifact;
begin
  Result := '';
  if LoadArtifact(PByte(ABytes), Length(ABytes), '/program.js', 0, A, Result, AOptions) then Exit('');
  Check(Result <> '', 'a load refused without a reason');
end;

function Run(AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/caller.js', ASource);
  Check(R.Ok, 'run: ' + R.ErrorMessage);
  Result := R.ResultText;
end;

{ ABytes with ACount bytes at AAt gone and AAdded zero bytes there instead, and what says how long the rest of the program
  is made to fit: the one length that reaches to the file's end }
function Resized(const ABytes: TBytes; AAt, ACount, AAdded: Integer): TBytes;
var
  I, Found: Integer;
begin
  Found := -1;
  for I := 0 to AAt - 4 do
    if PInteger(@ABytes[I])^ = Length(ABytes) - I - 4 then
    begin
      Check(Found < 0, 'two lengths reach to the end of the file');
      Found := I;
    end;
  Check(Found >= 0, 'no length reaches to the end of the file');
  SetLength(Result, Length(ABytes) - ACount + AAdded);
  Move(ABytes[0], Result[0], AAt);
  FillChar(Result[AAt], AAdded, 0);
  Move(ABytes[AAt + ACount], Result[AAt + AAdded], Length(ABytes) - AAt - ACount);
  PInteger(@Result[Found])^ := Length(Result) - Found - 4;
end;

{ where the head of the function AName starts, whose body is at ABody: with its name, a length and UTF-16 }
function HeadAt(const ABytes: TBytes; const AName: UnicodeString; ABody: Integer): Integer;
begin
  for Result := ABody downto 0 do
    if (PInteger(@ABytes[Result])^ = Length(AName)) and
      CompareMem(@ABytes[Result + 4], PWideChar(AName), Length(AName) * SizeOf(WideChar)) then Exit;
  raise Exception.Create('no function ' + AName);
end;

{ where the only text AText of the file is }
function TextAt(const ABytes: TBytes; const AText: UnicodeString): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to Length(ABytes) - 4 - Length(AText) * SizeOf(WideChar) do
    if (PInteger(@ABytes[I])^ = Length(AText)) and
      CompareMem(@ABytes[I + 4], PWideChar(AText), Length(AText) * SizeOf(WideChar)) then
    begin
      Check(Result < 0, 'the file has more than one text ' + AText);
      Result := I;
    end;
  Check(Result >= 0, 'the file has no text ' + AText);
end;

{ the functions a run of ASource leaves in the engine }
function Left(AEngine: TGocciaEngine; const ASource: UnicodeString; out AAnswer: UnicodeString): Integer;
begin
  Result := TemplateMark;
  AAnswer := Run(AEngine, ASource);
  Result := TemplateMark - Result;
end;

{ what the call ASource throws }
function Thrown(AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
begin
  Result := Run(AEngine, 'try { ' + ASource + '; "nothing"; } catch (e) { e.name + ": " + e.message; }');
end;

{ the constructor among T's functions has a field initializer, which does not keep the inliner from it }
procedure CheckConstructor(T: PFuncTemplate);
var
  I: Integer;
begin
  for I := 0 to High(T^.Children) do
    if T^.Children[I]^.IsClassCtor then
    begin
      Check(T^.Children[I]^.FieldInit <> nil, 'a class with a field has no initializer');
      Check(T^.Children[I]^.NoCaptures, 'the inliner leaves a loaded constructor with a field alone');
      Exit;
    end;
  raise Exception.Create('no constructor');
end;

{ whether T has been compiled to machine code }
function IsCompiled(T: PFuncTemplate): Boolean;
begin
  Result := (T^.JitState = 1) and (T^.Jit <> nil);
end;

{ hot() of HOT_JS gives the same with the bodies left for their first call as loaded whole, and it and what it calls
  first are compiled where the engine compiles }
procedure CheckHotLoop(AEngine: TGocciaEngine);
var
  Bytes: TBytes;
  Compiled: TGocciaRunResult;
  Whole, Answer: UnicodeString;
  Top, Later: PFuncTemplate;
  I: Integer;
begin
  if not AEngine.CompileArtifact('/program.js', HOT_JS, Bytes, Compiled) then
    raise Exception.Create('compile: ' + Compiled.ErrorMessage);
  LoadAndRun(Bytes, []);
  Whole := Run(AEngine, 'String(hot())');
  Top := LoadAndRun(Bytes, [aloLazyBodies]);
  for I := 0 to High(HOT_LATER) do
    Check(ChildNamed(Top, HOT_LATER[I])^.Lazy <> nil, HOT_LATER[I] + ' was read before its first call');
  Answer := Run(AEngine, 'String(hot())');
  Check(Answer = Whole, 'a hot loop that reads bodies gives ' + Answer + ', with all of them read ' + Whole);
  for I := 0 to High(HOT_LATER) do
  begin
    Later := ChildNamed(Top, HOT_LATER[I]);
    Check(Later^.Lazy = nil, HOT_LATER[I] + ' was called and still waits');
    Check(IsCompiled(Later) = JitRunsHere, HOT_LATER[I] + ' compiled: ' + BoolToStr(IsCompiled(Later), True));
  end;
  Check(Run(AEngine, 'String(hot())') = Whole, 'a second run of the hot loop gives another result');
end;

const
  DAMAGE: array[0..3] of UnicodeString = ('its first instruction', 'its length of code', 'a register',
    'the length of its body');
  { the ways to a call, each twice in one script: a refused function must not run at the second }
  CALLS: array[0..2] of UnicodeString = ('damaged()', 'damaged.call(null)', 'new damaged()');
  { the functions of other kinds and the constants to damage in them }
  MARKED: array[0..4] of UnicodeString = ('inAsync', 'inGenerator', 'inGetter', 'inField', 'inFieldFunction');
  MARKS: array[0..4] of UnicodeString = ('90071992547409931', '90071992547409932', '90071992547409933',
    '90071992547409934', '90071992547409935');
  { bodies that take several times SHORT_MS to read, on a fast machine too (#3942): a long BigInt, many that are not,
    and plain code }
  LONG: array[0..2] of UnicodeString = ('a long BigInt', 'many BigInts', 'much code');
  SHORT_MS: array[0..2] of Integer = (30, 30, 5);
  LONG_DIGITS = 500000;
  MANY = 1500;
  MANY_DIGITS = 4000;
  STATEMENTS = 750000;

{ what an arrow function that takes long to read answers, a BigInt: LONG's }
function LongBody(AKind: Integer): UnicodeString;
var
  I: Integer;
  Text: TStringBuilder;
begin
  case AKind of
    0: Exit('1' + StringOfChar(WideChar('7'), LONG_DIGITS) + 'n');
    1: Result := '1' + StringOfChar(WideChar('7'), MANY_DIGITS);
  end;
  Text := TStringBuilder.Create;
  try
    Text.Append('{ let b = 0n; ');
    if AKind = 1 then
      for I := 1 to MANY do Text.Append('b = ').Append(IntToStr(I)).Append(Result).Append('n; ')
    else
      for I := 1 to STATEMENTS do Text.Append('a = a + 1; ');
    Result := Text.Append('return b; }').ToString;
  finally
    Text.Free;
  end;
end;

var
  E: TGocciaEngine;
  Bytes, Damaged: TBytes;
  Compiled: TGocciaRunResult;
  Err, Answer, Reason, Script: UnicodeString;
  R: TGocciaRunResult;
  Profile: TLangProfile;
  Whole, Later, Inner: PFuncTemplate;
  Before, WholeKept, LaterKept: PtrInt;
  Waiting, WaitingAfter, WereRead, All, I, At, BodyEnd, N, Mark, Expected: Integer;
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
    { a host names the Script its imports resolve from after the load }
    MarkScriptTemplates(Later, -1);
    Answer := Run(E, 'answers()');
    Check(Answer = ANSWERS, 'read on its first call: ' + Answer);
    Check(ChildNamed(ChildNamed(Later, 'deep'), 'inner')^.ModuleId = -1,
      'a function read on a call is of another Script than the one around it');
    WaitingAfter := 0;
    WereRead := 0;
    Count(Later, WaitingAfter, WereRead);
    Check(WaitingAfter < Waiting, 'the calls read no body');
    Check(ChildNamed(Later, 'unused')^.Lazy <> nil, 'a function never called was read');
    Check(ChildNamed(Later, 'twice')^.Lazy = nil, 'a function that was called still waits');
    Answer := Run(E, 'source()');
    Check(Answer = 'function twice() { [native code] }', 'the source text of a load without it: ' + Answer);

    { a body with an unknown instruction, one whose code would pass the file's end, one that names a register its frame
      does not have, and one that is longer than what is in it }
    for I := 0 to High(DAMAGE) do
    begin
      Damaged := Copy(Bytes, 0, Length(Bytes));
      { a load of these bytes finds where the body of damaged() starts and ends }
      Inner := ChildNamed(LoadAndRun(Damaged, [aloLazyBodies]), 'damaged');
      At := PLazyStub(Inner^.Lazy)^.SnapPos - PByte(Damaged);
      BodyEnd := PLazyStub(Inner^.Lazy)^.BodyEnd - PByte(Damaged);
      case I of
        { past the code's length and its entry }
        0: for N := 8 to 15 do Damaged[At + N] := $FF;
        1: for N := 0 to 2 do Damaged[At + N] := $FF;
        { the closure of inner: the operand A of the first instruction }
        2: PQWord(@Damaged[At + 8])^ := Ins(opLoadUndef, $FFF0, 0, 0);
      else
        Damaged := Resized(Damaged, BodyEnd, 0, 4);
        PInteger(@Damaged[At - 4])^ := BodyEnd + 4 - At;
      end;
      Reason := Refusal(Damaged, []);
      Check(Reason <> '', 'a whole load accepts a function damaged in ' + DAMAGE[I]);
      for N := 0 to High(CALLS) do
      begin
        Later := LoadAndRun(Damaged, [aloLazyBodies]);
        Script := '(() => { let said = ""; for (let i = 0; i < 2; i++) { try { ' + CALLS[N] +
          '; said += "ran "; } catch (e) { said += e.name + ": " + e.message + "; "; } } return said; })()';
        { the calling script's own functions, as when it throws for another reason }
        Expected := Left(E, StringReplace(Script, 'damaged', 'nothing', []), Answer);
        Mark := Left(E, Script, Answer);
        Check(Answer = 'SyntaxError: ' + Reason + '; SyntaxError: ' + Reason + '; ', CALLS[N] +
          ' of a function damaged in ' + DAMAGE[I] + ': ' + Answer);
        Check(Mark = Expected, 'a call of a function damaged in ' + DAMAGE[I] + ' leaves functions: ' +
          IntToStr(Mark - Expected));
        Inner := ChildNamed(Later, 'damaged');
        Check((Inner^.Lazy <> nil) and not Inner^.FastCall and (Inner^.Code = nil) and (Inner^.Children = nil),
          'something stays of a function damaged in ' + DAMAGE[I]);
        Check(Thrown(E, 'damaged()') = 'SyntaxError: ' + Reason, 'another message at a later call');
      end;
      Check(Run(E, 'log()') = 'static', 'a damaged function ran: ' + Run(E, 'log()'));
      Answer := Run(E, 'answers()');
      Check(Answer = ANSWERS, 'the rest of a program with a damaged function: ' + Answer);
    end;

    { the same in functions of other kinds, whose bodies are read with the function around them or on their own }
    for I := 0 to High(MARKED) do
    begin
      LoadAndRun(Bytes, [aloLazyBodies]);
      Script := MARKED[I] + '()';
      if I = 0 then Script := 'typeof ' + Script;
      Answer := Run(E, 'String(' + Script + ')');
      if I = 0 then Check(Answer = 'object', MARKED[I] + ' answers ' + Answer)
      else Check(Answer = MARKS[I], MARKED[I] + ' answers ' + Answer);
      Damaged := Copy(Bytes, 0, Length(Bytes));
      PWideChar(@Damaged[TextAt(Damaged, MARKS[I]) + 4])^ := 'x';
      Reason := Refusal(Damaged, []);
      Check(Reason <> '', 'a whole load accepts a damaged constant ' + MARKED[I]);
      LoadAndRun(Damaged, [aloLazyBodies]);
      { an async function's refusal is thrown by the call: there is no promise yet }
      for N := 1 to 2 do
        Check(Thrown(E, Script) = 'SyntaxError: ' + Reason, MARKED[I] + ' with a damaged constant: ' + Thrown(E, Script));
      Answer := Run(E, 'answers()');
      Check(Answer = ANSWERS, 'the rest of a program with a damaged constant ' + MARKED[I] + ': ' + Answer);
    end;

    { a function without a name, which its closure would hold: both loads refuse it }
    At := HeadAt(Bytes, 'damaged', At);
    Damaged := Resized(Bytes, At + 4, Length('damaged') * SizeOf(WideChar), 0);
    PInteger(@Damaged[At])^ := -1;
    Check(Refusal(Damaged, []) <> '', 'a whole load accepts a function without a name');
    Check(Refusal(Damaged, [aloLazyBodies]) <> '', 'a load that leaves the bodies accepts a function without a name');

    { bodies that take long to read: the run's deadline stops them, and a call without one reads them }
    for I := 0 to High(LONG) do
    begin
      if not E.CompileArtifact('/program.js', 'globalThis.long = (a) => ' + LongBody(I) + ';', Bytes, Compiled) then
        raise Exception.Create('compile: ' + Compiled.ErrorMessage);
      Later := LoadAndRun(Bytes, [aloLazyBodies]);
      E.TimeoutMs := SHORT_MS[I];
      R := E.Run('/caller.js', 'long(1)');
      E.TimeoutMs := 0;
      Check(not R.Ok and (R.Aborted = gaTimeout), LONG[I] + ' to read, with a deadline: ' + R.ResultText + R.ErrorMessage);
      Check(Later^.Children[0]^.Lazy <> nil, 'the deadline came only after ' + LONG[I] + ' had been read');
      Answer := Run(E, 'typeof long(1)');
      Check(Answer = 'bigint', LONG[I] + ' whose reading a deadline stopped: ' + Answer);
    end;

    { a class with a field, made by the program and by a function that is read on its first call }
    if not E.CompileArtifact('/program.js', '{ globalThis.Outer = class { x = 1; constructor(a) { this.a = a; } };' +
      ' const make = () => class { x = 2; constructor(a) { this.a = a; } }; globalThis.make = make; }', Bytes, Compiled) then
      raise Exception.Create('compile: ' + Compiled.ErrorMessage);
    for I := 0 to 1 do
    begin
      if I = 0 then Later := LoadAndRun(Bytes, []) else Later := LoadAndRun(Bytes, [aloLazyBodies]);
      Answer := Run(E, '(() => { const o = new Outer(3), i = new (make())(4); return [o.x, o.a, i.x, i.a].join(); })()');
      Check(Answer = '1,3,2,4', 'classes with a field: ' + Answer);
      CheckConstructor(Later);
      CheckConstructor(ChildNamed(Later, 'make'));
    end;
    CheckHotLoop(E);

    { a value a function dropped while it waits for a call is freed by a collection in the callee (ADR 0394), whose body
      that call read: under a limit that holds one of the buffers no allocation is refused }
    if not E.CompileArtifact('/program.js', '{ const size = 36 * 1024 * 1024;' +
      ' const collect = () => new ArrayBuffer(size).byteLength;' +
      ' globalThis.refusals = () => { let refused = 0; for (let i = 0; i < 3; i++) { try {' +
      ' const kept = new ArrayBuffer(size); if (kept.byteLength + collect() !== 2 * size) return -1; }' +
      ' catch (e) { refused++; } } return refused; }; }', Bytes, Compiled) then
      raise Exception.Create('compile: ' + Compiled.ErrorMessage);
    for I := 0 to 1 do
    begin
      if I = 0 then LoadAndRun(Bytes, []) else LoadAndRun(Bytes, [aloLazyBodies]);
      E.MaxMemory := 64 * 1024 * 1024;
      Answer := Run(E, 'refusals()');
      E.MaxMemory := 0;
      Check(Answer = '0', 'allocations refused after a dropped value: ' + Answer);
    end;
  finally
    E.Free;
  end;
  WriteLn('Lazy bytecode bodies: passed (a load kept ', LaterKept, ' bytes, a whole one ', WholeKept, ')');
end.
