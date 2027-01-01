program JitNoMemoryTest;

{ Refused memory while the JIT compiles leaves the function to the interpreter, and the compiler works for the next one
  (#4030). In each case the test's memory manager refuses the first allocation after the script's arm(), then in an
  engine of its own the second, and so on until nothing is refused. The compiler's own allocations are most of them: its
  code buffer and the tables of both tiers, several of which grow together. A run gives the right result, or ends as
  out of memory where the refused memory was the script's. The functions compiled in the runs after it give theirs, and
  the engine frees all that it took.

  Two more cases: while memory stays refused, the compiles that fail keep nothing, and a function whose code is too
  large for the compiler stays with the interpreter.

  GOCCIA_JIT_HOT=2 has functions compiled at once. A number as the argument runs that case alone.
  Prints "compiles without memory: ok". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  StrUtils,
  SysUtils,

  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.VM;

type
  TCase = record
    Name: UnicodeString;
    { a function f of n iterations, whose result Expected is }
    Source: UnicodeString;
    Expected: UnicodeString;
  end;

const
  CASES: array[0..4] of TCase = (
    { a loop's region with calls inlined in it, two deep }
    (Name: 'inlined calls';
     Source: 'const add = (a, b) => a + b; const twice = (a) => add(a, a); ' +
       'const f = (n) => { let s = 0; for (let i = 0; i < n; i++) s = (s + twice(i) + add(i, 1)) | 0; return s; };';
     Expected: '13498500'),
    { inline caches for properties defined, read through a getter and private }
    (Name: 'objects';
     Source: 'class P { #q; constructor(x) { this.x = x; this.#q = x + 1; } get q() { return this.#q; } ' +
       'move(d) { return new P(this.x + d); } }; ' +
       'const f = (n) => { let p = new P(0), s = 0; for (let i = 0; i < n; i++) { p = p.move(1); ' +
       'const o = { a: p.x, b: p.q }; s += o.a + o.b; } return s; };';
     Expected: '9006000'),
    { code that a generator suspends and goes on with }
    (Name: 'generators';
     Source: 'function* g(n) { let k = 0; while (k < n) { yield k; k += 1; } } ' +
       'const f = (n) => { let s = 0; for (const v of g(n)) { try { s += v; if (v < 0) throw v; } catch { s = 0; } } return s; };';
     Expected: '4498500'),
    { a generator that a spread runs: its steps are direct ones, whose jumps have a table of their own. Refused its
      growth, the compiler stayed at direct steps, and a function it compiled next crashed or never ended }
    (Name: 'a generator in a spread';
     Source: 'function* upTo(n) { for (let i = 0; i < n; i++) yield i; } ' +
       'const f = (n) => [...upTo(n)].reduce((a, b) => a + b, 0);';
     Expected: '4498500'),
    { typed arrays, doubles and strings }
    (Name: 'elements';
     Source: 'const f = (n) => { const a = new Float64Array(16), b = [1, 2, 3, 4]; let s = ""; ' +
       'for (let i = 0; i < n; i++) { a[i & 15] += b[i & 3] * 0.5; if ((i & 1023) === 0) s += String(i); } ' +
       'let t = 0; for (let i = 0; i < 16; i++) t += a[i]; return s + t; };';
     Expected: '0102420483750')
  );
  ITERATIONS = 3000;

  { which allocations are refused in turn: each of the first ones, then ever fewer, so that a case with many ends }
  EACH_OF_THE_FIRST = 400;
  STEP_DIVISOR = 200;
  { the allocations that raising an exception makes }
  TAKEN_BY_RAISE = 4;

  LASTING_CASE = High(CASES) + 1;
  LARGE_CASE = High(CASES) + 2;
  { statements whose code is past JIT_MAX_CODE_BYTES }
  LARGE_STATEMENTS = 60000;

var
  { Lasting: after a refusal the next is due, until the script's calm() }
  Armed, Refused, Lasting: Boolean;
  { the thread whose allocations count: an engine's timer thread allocates too }
  TestThread: TThreadID;
  Remaining, RefuseAt, Refusals, Failures: Integer;
  { memory blocks that are not freed, on all threads }
  Blocks: LongInt;
  { the refusals and Blocks at each of the script's note() }
  Notes: Integer;
  Noted: array[0..1] of record Refusals: Integer; Blocks: LongInt; end;
  OldManager, NewManager: TMemoryManager;

procedure Fail(const AMessage: UnicodeString);
begin
  Inc(Failures);
  WriteLn(ErrOutput, 'FAIL ', AMessage);
end;

{ an allocation of any kind: refused when its turn has come }
procedure MeetAllocation;
begin
  if not Armed or (GetCurrentThreadId <> TestThread) then Exit;
  Dec(Remaining);
  if Remaining > 0 then Exit;
  Armed := Lasting;
  Remaining := RefuseAt + TAKEN_BY_RAISE;
  Refused := True;
  Inc(Refusals);
  raise EOutOfMemory.Create('refused by the test');
end;

function CountedGetMem(ASize: PtrUInt): Pointer;
begin
  MeetAllocation;
  Result := OldManager.GetMem(ASize);
  InterlockedIncrement(Blocks);
end;

function CountedAllocMem(ASize: PtrUInt): Pointer;
begin
  MeetAllocation;
  Result := OldManager.AllocMem(ASize);
  InterlockedIncrement(Blocks);
end;

function CountedFreeMem(AMemory: Pointer): PtrUInt;
begin
  if AMemory <> nil then InterlockedDecrement(Blocks);
  Result := OldManager.FreeMem(AMemory);
end;

function CountedFreeMemSize(AMemory: Pointer; ASize: PtrUInt): PtrUInt;
begin
  if AMemory <> nil then InterlockedDecrement(Blocks);
  Result := OldManager.FreeMemSize(AMemory, ASize);
end;

function CountedReallocMem(var AMemory: Pointer; ASize: PtrUInt): Pointer;
begin
  if ASize > 0 then MeetAllocation;
  if (AMemory = nil) and (ASize > 0) then InterlockedIncrement(Blocks)
  else if (AMemory <> nil) and (ASize = 0) then InterlockedDecrement(Blocks);
  Result := OldManager.ReallocMem(AMemory, ASize);
end;

function ArmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Remaining := RefuseAt;
  Armed := True;
  Res := VUndefined;
  Result := True;
end;

function CalmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Armed := False;
  Res := VUndefined;
  Result := True;
end;

function NoteNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Armed := False;
  Noted[Notes].Refusals := Refusals;
  Noted[Notes].Blocks := Blocks;
  Inc(Notes);
  Res := VUndefined;
  Result := True;
end;

{ what the script gives, '<out of memory>' when the run ended so, or the error it threw }
function RunOf(const AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  try
    R := AEngine.Run('/case.js', ASource);
    if R.Ok then Result := R.ResultText
    else Result := '<' + R.ErrorMessage + '>';
  except
    on E: EOutOfMemory do Result := '<out of memory>';
  end;
  Armed := False;
end;

{ ACase's function in a block of its own, so that each run compiles it anew }
function Script(const ACase: TCase; const AFirst: UnicodeString): UnicodeString;
begin
  Result := '{ ' + ACase.Source + AFirst + ' f(3); f(3); f(3); f(' + IntToStr(ITERATIONS) + '); }';
end;

function NewEngine: TGocciaEngine;
var
  Error: UnicodeString;
begin
  Result := TGocciaEngine.Create;
  Result.ResultForm := grfString;
  Result.SourceKind := gskScript;
  { the whole language }
  Result.Profile := Default(TLangProfile);
  if not Result.PrepareHost(Error) then raise Exception.Create('prepare: ' + string(Error));
  DefineNative(GlobalObj, 'arm', @ArmNative, 0);
end;

procedure CheckCase(const ACase: TCase);
var
  Engine: TGocciaEngine;
  Got, Turn: UnicodeString;
  I, Turns, WentOn: Integer;
  { the blocks left after an engine that was refused nothing }
  Kept: LongInt;
begin
  { the first engine is refused nothing }
  RefuseAt := MaxInt;
  Kept := -1;
  Turns := 0;
  WentOn := 0;
  repeat
    Turn := ACase.Name + ', allocation ' + IntToStr(RefuseAt) + ' refused: ';
    Refused := False;
    Engine := NewEngine;
    try
      Got := RunOf(Engine, Script(ACase, ' arm();'));
      if Refused and (Got = ACase.Expected) then Inc(WentOn)
      else if (Got <> ACase.Expected) and not (Refused and (Got = '<out of memory>')) then Fail(Turn + Got);

      { every case's functions, compiled with the tables the refusal left }
      for I := Low(CASES) to High(CASES) do
      begin
        Got := RunOf(Engine, Script(CASES[I], ''));
        if Got <> CASES[I].Expected then Fail(Turn + 'then ' + CASES[I].Name + ': ' + Got);
      end;
      if Failures > 5 then Exit;
    finally
      Engine.Free;
    end;
    { what an engine that was refused nothing leaves behind, the process keeps }
    if Kept < 0 then Kept := Blocks
    else if Blocks > Kept then Fail(Turn + IntToStr(Blocks - Kept) + ' memory blocks are not freed with the engine');
    if RefuseAt = MaxInt then
    begin
      RefuseAt := 1;
      Continue;
    end;
    if not Refused then Break;
    Inc(Turns);
    if RefuseAt < EACH_OF_THE_FIRST then Inc(RefuseAt) else Inc(RefuseAt, RefuseAt div STEP_DIVISOR);
  until False;
  if WentOn = 0 then Fail(ACase.Name + ': no compile was refused memory');
  WriteLn(ACase.Name, ': ', Turns, ' refusals, ', WentOn, ' of them with the run''s result');
end;

{ AFunction, called as f(o, 2), whose compile is refused the same allocation each time it is tried: many more calls leave
  as many memory blocks as in an engine that is refused nothing, and the tries become rare }
procedure CheckLastingShortage(const AName, AFunction, AExpected: UnicodeString);
const
  TRIES_MAX = 40;
var
  Engine: TGocciaEngine;
  Got, Turn: UnicodeString;
  Turns, Growth, Own: Integer;
begin
  Lasting := True;
  Turns := 0;
  Own := 0;
  RefuseAt := MaxInt div 2;
  repeat
    Engine := NewEngine;
    try
      DefineNative(GlobalObj, 'calm', @CalmNative, 0);
      DefineNative(GlobalObj, 'note', @NoteNative, 0);
      Notes := 0;
      Refusals := 0;
      Got := RunOf(Engine, '{ const C = class { #a = 1; #b = 2; #c = 3; static f(o, n) { let s = 0; ' +
        'for (let i = 0; i < n; i++) { ' + AFunction + ' } return s; } }; const o = new C(), f = C.f; ' +
        'const calls = (n) => { let s = 0; for (let i = 0; i < n; i++) { arm(); s += f(o, 2); calm(); } return s; }; ' +
        'const early = calls(100) + calls(4000); note(); const late = calls(40000); note(); early + late; }');
    finally
      Engine.Free;
    end;
    Turn := AName + ', allocation ' + IntToStr(RefuseAt) + ' refused each time: ';
    Growth := Noted[1].Blocks - Noted[0].Blocks;
    if RefuseAt > MaxInt div 4 then
    begin
      if Got <> AExpected then Fail(AName + ': ' + Got);
      Own := Growth;
      RefuseAt := 1;
      Continue;
    end;
    { (the first call makes the shapes of what f makes) }
    if (Got <> AExpected) and (Got <> '<out of memory>') then Fail(Turn + Got);
    if (Got = AExpected) and (Noted[0].Refusals > 0) and (Noted[1].Refusals > Noted[0].Refusals) then
    begin
      Inc(Turns);
      if Growth > Own then Fail(Turn + IntToStr(Growth - Own) + ' memory blocks are kept');
      if Noted[1].Refusals > TRIES_MAX then Fail(Turn + IntToStr(Noted[1].Refusals) + ' compiles were tried');
    end;
    Inc(RefuseAt);
  until (Refusals = 0) and (RefuseAt > 1);
  if Turns = 0 then Fail(AName + ': no compile was refused memory again and again');
  WriteLn(AName, ': ', Turns, ' allocations refused each time');
  Lasting := False;
end;

{ code past what one function may have }
procedure CheckLargeFunction;
var
  Engine: TGocciaEngine;
  Got: UnicodeString;
begin
  RefuseAt := MaxInt;
  Engine := NewEngine;
  try
    Got := RunOf(Engine, '{ const f = (x) => { let s = 0; ' +
      UnicodeString(DupeString('s = (s + x * 3) | 0; ', LARGE_STATEMENTS)) + 'return s; }; f(1); f(1); f(1); f(2); }');
    if Got <> IntToStr(LARGE_STATEMENTS * 6) then Fail('large function: ' + Got);
    Got := RunOf(Engine, Script(CASES[0], ''));
    if Got <> CASES[0].Expected then Fail('after the large function: ' + Got);
  finally
    Engine.Free;
  end;
  WriteLn('large function: checked');
end;

var
  I: Integer;
begin
  TestThread := GetCurrentThreadId;
  GetMemoryManager(OldManager);
  NewManager := OldManager;
  NewManager.GetMem := @CountedGetMem;
  NewManager.AllocMem := @CountedAllocMem;
  NewManager.ReallocMem := @CountedReallocMem;
  NewManager.FreeMem := @CountedFreeMem;
  NewManager.FreeMemSize := @CountedFreeMemSize;
  SetMemoryManager(NewManager);
  for I := Low(CASES) to High(CASES) do
    if (ParamStr(1) = '') or (IntToStr(I) = ParamStr(1)) then CheckCase(CASES[I]);
  if (ParamStr(1) = '') or (IntToStr(LASTING_CASE) = ParamStr(1)) then
  begin
    { f's code has a cache for each private member it reads, or for each property it defines past a condition }
    CheckLastingShortage('private members', 's += o.#a + o.#b + o.#c + o.#a * o.#b + o.#c;', '970200');
    CheckLastingShortage('defined properties',
      'const t = { a: i ? 1 : 2, b: i, c: 3, d: n }; s += t.a + t.b + t.c + t.d;', '617400');
  end;
  if (ParamStr(1) = '') or (IntToStr(LARGE_CASE) = ParamStr(1)) then CheckLargeFunction;
  if Failures > 0 then
  begin
    WriteLn(Failures, ' checks failed');
    Halt(1);
  end;
  WriteLn('compiles without memory: ok');
end.
