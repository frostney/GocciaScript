program SeveralEnginesTest;

{ Several engines on one thread (Goccia.EngineSwitch, docs/several-engines.md).

  The cases. Engines freed in every order leave the others as they were. Engines that call one another through host
  functions keep apart, with script errors and the host's own exceptions crossing between them. What cannot work is
  refused by name. A deadline, a stop request, an instruction and a memory limit reach the engine they are for and no
  other, and so do the refusals of a memory limit, whose row belongs to one run. An engine that is used from a coroutine
  or a fiber has the limits of that stack there, and those of its thread's afterwards. A waiter of Atomics.waitAsync, a
  suspended generator, a handle that another thread releases, native code that calls back and a module that the host
  supplies later all find their engine, whichever is current. An engine that cannot be made leaves the others alone,
  and one engine's fetch requests hold up no other's. No global of the program is left pointing into the memory of the
  engine that was left.

  The model. A random walk makes, runs, collects, suspends and frees engines, built ones and clones, at every depth of
  calls between them, and compares every engine with what the host knows of it after each step that no engine's call is
  around.

  Prints "Several engines: passed". Arguments: a number is the walk's seed; "walk" (with a seed and the engines at once)
  leaves out what measures time and memory, for a small nursery (GOCCIA_NURSERY_KB), GCSTRESS=1 or a verified heap
  (GOCCIA_GC_VERIFY=1); "state" lists the registered threadvars for scripts/engine/thread-state-test.py; "cost" times a
  change of engine. }

{$mode delphiunicode}{$H+}
{$POINTERMATH ON}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  {$IFDEF LINUX}Sockets,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.EngineSwitch,
  Goccia.Handles,
  Goccia.Engine,
  Goccia.HostAPI,
  Goccia.NativeStackBounds,
  Goccia.Sandbox,
  Goccia.Sandbox.Context,
  Goccia.ThreadCleanupRegistry,
  Goccia.ThreadState,
  Goccia.TimingUtils,
  Goccia.VM;

const
  SHORT_MS = 60;
  { a deadline that no case is to reach }
  FAR_MS = 600000;
  { what a script and another thread wait for each other at most, on a busy machine }
  MEET_MS = 20000;
  WALK_STEPS = 3000;
  WALK_ENGINES = 6;
  WALK_DEPTH = 6;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function TestProfile: TLangProfile;
begin
  Result := RecommendedProfile;
  Result.WhileLoop := True;
  Result.ForLoop := True;
  Result.FuncDecl := True;
end;

function NewEngine(ATemplate: TGocciaEngineTemplate = nil): TGocciaEngine;
begin
  if ATemplate <> nil then Exit(ATemplate.NewEngine);
  Result := TGocciaEngine.Create;
  Result.Profile := TestProfile;
end;

{ ASource's value as text, or what went wrong. A script is run as a block, so that the next one can declare its names }
function TryEval(AEngine: TGocciaEngine; const ASource: UnicodeString; out AError: string): string;
var
  R: TGocciaRunResult;
begin
  AEngine.ResultForm := grfString;
  if AEngine.SourceKind = gskModule then R := AEngine.Run('/several.js', ASource)
  else R := AEngine.Run('/several.js', '{ ' + ASource + ' }');
  AError := '';
  if not R.Ok then
  begin
    AError := string(R.ErrorMessage);
    if AError = '' then AError := 'failed without a message';
  end;
  Result := string(R.ResultText);
end;

function Eval(AEngine: TGocciaEngine; const ASource: UnicodeString): string;
var
  Error: string;
begin
  Result := TryEval(AEngine, ASource, Error);
  Check(Error = '', string(ASource) + ': ' + Error);
end;

procedure Expect(AEngine: TGocciaEngine; const ASource: UnicodeString; const AWant, AWhat: string);
var
  Got: string;
begin
  Got := Eval(AEngine, ASource);
  Check(Got = AWant, AWhat + ': ' + Got + ', not ' + AWant);
end;

type
  TAction = procedure(AEngine: TGocciaEngine);

{ AAct on AEngine raises an error whose message has AText }
procedure Refused(const AWhat, AText: string; AAct: TAction; AEngine: TGocciaEngine);
begin
  try
    AAct(AEngine);
  except
    on E: Exception do
    begin
      Check(Pos(AText, E.Message) > 0, AWhat + ' was refused with: ' + E.Message);
      Exit;
    end;
  end;
  raise Exception.Create(AWhat + ' was not refused');
end;

{ ---- host functions ---- }

type
  { what the host function "host" of an engine does: it calls ADo, with the text that the script gave }
  TVisit = class
  public
    Engine: TGocciaEngine;
    { the engine that the visit is to }
    Other: TGocciaEngine;
    Act: function(AVisit: TVisit; const AText: string): string;
    Calls, Dropped: Integer;
    constructor Create(AEngine: TGocciaEngine; AOther: TGocciaEngine = nil);
  end;

procedure Visit(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var AResult: TGocciaHandle);
var
  V: TVisit;
  Text: string;
begin
  V := TVisit(AData);
  Inc(V.Calls);
  Text := '';
  if Length(AArgs) > 0 then Text := string(AValues.ToText(AArgs[0]));
  AResult := AValues.NewString(UnicodeString(V.Act(V, Text)));
end;

constructor TVisit.Create(AEngine, AOther: TGocciaEngine);
var
  F: TGocciaHandle;
begin
  inherited Create;
  Engine := AEngine;
  Other := AOther;
  F := AEngine.Values.NewFunction('host', 1, Visit, Self);
  AEngine.Values.DefineGlobal('host', F);
  AEngine.Values.Release(F);
end;

{ the visit runs the script it is given in the other engine }
function RunOther(AVisit: TVisit; const AText: string): string;
begin
  Result := Eval(AVisit.Other, UnicodeString(AText));
end;

{ ---- the order they are freed in ---- }

{ each engine's own: a changed built-in, a symbol, an object graph, what a closure holds }
procedure Furnish(AEngine: TGocciaEngine; AIndex: Integer);
begin
  Eval(AEngine, UnicodeString(Format('Array.prototype.owner = "e%d"; globalThis.kept = Array.from({ length: 2000 }, ' +
    '(_, i) => ({ i, text: "e%d:" + i, s: Symbol("e%d") })); globalThis.next = (() => { let n = %d; return () => ++n; })();',
    [AIndex, AIndex, AIndex, AIndex * 100])));
end;

procedure ExpectFurnished(AEngine: TGocciaEngine; AIndex, ATimes: Integer; const AWhat: string);
begin
  Expect(AEngine, '[[].owner, kept.length, kept[1999].text, kept.every((o, i) => o.i === i && o.s.description === ' +
    '[].owner), next(), new Intl.NumberFormat("de-DE").format(1234.5)].join()',
    Format('e%d,2000,e%d:1999,true,%d,1.234,5', [AIndex, AIndex, AIndex * 100 + ATimes]), AWhat);
end;

procedure CheckOrders;
const
  COUNT = 4;
var
  Engines: array[0..COUNT - 1] of TGocciaEngine;
  Times: array[0..COUNT - 1] of Integer;
  Order: array[0..COUNT - 1] of Integer;
  Permutation, Rest, I, J, K: Integer;
  Left: TStringList;
begin
  for Permutation := 0 to 23 do
  begin
    { the numbers 0 to 3 in the order that Permutation counts }
    Left := TStringList.Create;
    try
      for I := 0 to COUNT - 1 do Left.Add(IntToStr(I));
      Rest := Permutation;
      for I := COUNT downto 1 do
      begin
        Order[COUNT - I] := StrToInt(Left[Rest mod I]);
        Left.Delete(Rest mod I);
        Rest := Rest div I;
      end;
    finally
      Left.Free;
    end;
    for I := 0 to COUNT - 1 do
    begin
      Engines[I] := NewEngine;
      Times[I] := 0;
      Furnish(Engines[I], I);
    end;
    Check(EnginesOnThread = COUNT, 'the thread''s engines');
    for I := 0 to COUNT - 1 do
    begin
      for J := I to COUNT - 1 do
      begin
        K := Order[J];
        Inc(Times[K]);
        ExpectFurnished(Engines[K], K, Times[K], Format('engine %d after %d were freed in order %d', [K, I, Permutation]));
      end;
      FreeAndNil(Engines[Order[I]]);
    end;
    Check(EnginesOnThread = 0, 'the thread''s engines at the end');
    Check(not ThreadHasEngine, 'the thread has an engine at the end');
  end;
end;

{ ---- calls between them ---- }

type
  EHostsOwn = class(Exception);

{ the visit calls the other engine's function "back", as a host's function may, whatever the other one is doing }
function CallOther(AVisit: TVisit; const AText: string): string;
var
  V: IGocciaValues;
  S: TGocciaHandleScope;
begin
  V := AVisit.Other.Values;
  S := V.OpenScope;
  try
    Result := string(V.ToText(V.Call(V.GetProperty(V.GlobalObject, 'back'), V.Undefined, [V.NewString(UnicodeString(AText))])));
  finally
    V.CloseScope(S);
  end;
end;

function RaiseOwn(AVisit: TVisit; const AText: string): string;
begin
  raise EHostsOwn.Create('the host''s: ' + AText);
end;

procedure CheckCalls;
var
  A, B: TGocciaEngine;
  InA, InB: TVisit;
  Error: string;
  Deepest: string;
begin
  A := NewEngine;
  B := NewEngine;
  InA := TVisit.Create(A, B);
  InB := TVisit.Create(B, A);
  try
    Furnish(A, 1);
    Furnish(B, 2);
    InA.Act := RunOther;
    Expect(A, 'const before = kept[5]; const got = host("[[].owner, next()].join()"); [[].owner, got, before === kept[5], ' +
      'host("typeof before")].join()', 'e1,e2,201,true,undefined', 'one inside the other');
    { a script's error is an error of the outer engine's }
    Error := '';
    try
      TryEval(A, 'try { host("throw new RangeError(`inner`)"); } catch (e) { globalThis.met = e; } 0;', Error);
    except
      on E: Exception do Error := E.Message;
    end;
    Check(Pos('inner', Error) > 0, 'a host''s exception reaches the host: ' + Error);
    InA.Act := CallOther;
    Eval(B, 'globalThis.back = (t) => { if (t === "throw") throw new RangeError("from " + [].owner); return t + [].owner; };');
    Expect(A, 'let met; try { host("throw"); } catch (e) { met = e; } [met instanceof Error, met.message, host("x")].join()',
      'true,RangeError: from e2,xe2', 'a script''s error that crosses');
    { back and forth, each time deeper: both engines' values survive the collections of either }
    InB.Act := CallOther;
    Eval(A, 'globalThis.back = (t) => { const mine = { t, owner: [].owner }; Goccia.gc(); const r = t.length > 30 ? t : host(t + "a"); ' +
      'if (mine.t !== t || mine.owner !== [].owner) throw new Error("lost"); return r; };');
    Eval(B, 'globalThis.back = (t) => { const mine = { t, owner: [].owner }; Goccia.gc(); const r = t.length > 30 ? t : host(t + "b"); ' +
      'if (mine.t !== t || mine.owner !== [].owner) throw new Error("lost"); return r; };');
    Expect(A, 'back("")', 'abababababababababababababababa', 'calls back and forth');
    { without an end: a RangeError of one of them, not the end of the process }
    Eval(A, 'globalThis.depth = 0; globalThis.back = () => { depth++; return host(""); };');
    Eval(B, 'globalThis.depth = 0; globalThis.back = () => { depth++; return host(""); };');
    Deepest := Eval(A, 'let end = "none"; try { back(); } catch (e) { end = e.name + ": " + e.message; } end;');
    Check(Pos('Maximum call stack', Deepest) > 0, 'calls back and forth without an end: ' + Deepest);
    Check(StrToInt(Eval(A, 'depth')) > 20, 'how deep they went: ' + Eval(A, 'depth'));
    Check(Abs(StrToInt(Eval(A, 'depth')) - StrToInt(Eval(B, 'depth'))) <= 1, 'they took turns');
    { an exception of the host's own passes both, and both go on }
    InB.Act := RaiseOwn;
    Eval(B, 'globalThis.back = (t) => { try { return host(t); } catch { return "caught"; } finally { globalThis.ran = true; } };');
    Error := '';
    try
      Eval(A, 'let r = 0; try { r = host("through"); } catch { r = 1; } r;');
    except
      on E: EHostsOwn do Error := E.Message;
    end;
    Check(Error = 'the host''s: through', 'the host''s own exception through both: ' + Error);
    ExpectFurnished(A, 1, 1, 'the outer one after the host''s exception');
    ExpectFurnished(B, 2, 2, 'the inner one after the host''s exception');
    Expect(B, 'typeof ran', 'undefined', 'no handler of a script''s ran');
  finally
    B.Free;
    A.Free;
    InA.Free;
    InB.Free;
  end;
end;

{ ---- the row of memory refusals ---- }

const
  { more than the room that a script leaves in CheckRefusalRows }
  CHARGE = 2 * 1024 * 1024;

var
  KeptRefusal: THeapRefusal;

function ChargeOther(AVisit: TVisit; const AText: string): string;
begin
  AVisit.Other.ChargeHostMemory(CHARGE);
  Result := AText;
end;

function KeepRefusal(AVisit: TVisit; const AText: string): string;
begin
  Result := AText;
  try
    AVisit.Other.ChargeHostMemory(CHARGE);
  except
    on E: EHeapExternalMemoryLimit do KeptRefusal := E.Refusal;
  end;
end;

{ what KeepRefusal kept, as an error of the host's own }
function CountKept(AVisit: TVisit; const AText: string): string;
begin
  Result := CallOther(AVisit, AText);
  if not CountHostRefusal(KeptRefusal) then AVisit.Engine.Values.ThrowError('RangeError', 'no room');
end;

{ how a run of AEngine's that asks for too much in rounds ended: its value, or "memory" }
function Rounds(AEngine: TGocciaEngine; const ASource: UnicodeString): string;
var
  R: TGocciaRunResult;
begin
  AEngine.ResultForm := grfString;
  R := AEngine.Run('/rounds.js', '{ ' + ASource + ' }');
  if R.Aborted = gaMemoryLimit then Exit('memory');
  Check(R.Ok, string(ASource) + ': ' + string(R.ErrorMessage));
  Result := string(R.ResultText);
end;

{ The eighth refusal in a row that a script catches, keeping what it holds, ends the run (ADR 0423), whether the
  script's own code catches it or a function that the host calls has thrown it. A row is one run's: seven in the next
  run, or in another engine in the middle of it, are not added }
procedure CheckRefusalRows;
const
  FULL = 'globalThis.held = []; globalThis.part = "abcdefgh".repeat(4096); ' +
    'for (let i = 0; i < 100000; i++) { try { held.push(new Uint8Array(65536)); } catch { break; } } held.length -= 8; ' +
    'globalThis.ask = () => Array(64).fill(part).join("-"); ' +
    'globalThis.refuse = (n, collect) => { let caught = 0; for (let i = 0; i < n; i++) { try { ask(); } catch (e) { ' +
    'if (e instanceof RangeError) caught++; if (collect) Goccia.gc(); } } return caught; }; Goccia.gc(); held.length > 8;';
var
  A, B: TGocciaEngine;
  InA, Own: TVisit;
  F: TGocciaHandle;
  R: TGocciaRunResult;
begin
  A := NewEngine;
  B := NewEngine;
  InA := TVisit.Create(A, B);
  Own := TVisit.Create(B, B);
  try
    A.MaxMemory := 24 * 1024 * 1024;
    B.MaxMemory := 24 * 1024 * 1024;
    Expect(A, FULL, 'true', 'the first engine is full');
    Expect(B, FULL, 'true', 'the second engine is full');
    Check(Rounds(A, 'refuse(7, false)') = '7', 'seven refusals');
    Check(Rounds(A, 'refuse(7, true)') = '7', 'seven refusals in the next run');
    Check(Rounds(A, 'refuse(8, false)') = 'memory', 'eight refusals');
    Check(Rounds(A, 'refuse(8, true)') = 'memory', 'eight refusals with a collection after each');
    { another engine's, in the middle of this one's }
    InA.Act := RunOther;
    Check(Rounds(A, '[refuse(4, true), host("refuse(7, true)"), refuse(3, true)].join()') = '4,7,3',
      'another engine''s refusals between this one''s');
    Check(Rounds(A, '[refuse(4, true), host("refuse(7, true)"), refuse(4, true)].join()') = 'memory',
      'this engine''s row goes on after another''s');
    Check(Rounds(B, 'refuse(7, true)') = '7', 'the other engine after it');
    { refused in a function that the host calls, and caught by the script that called the host }
    Eval(B, 'globalThis.back = () => ask();');
    Own.Act := CallOther;
    Check(Rounds(B, 'let n = 0; for (let i = 0; i < 7; i++) { try { host(""); } catch { n++; Goccia.gc(); } } n;') = '7',
      'seven refusals in a function the host calls');
    Check(Rounds(B, 'let n = 0; for (let i = 0; i < 8; i++) { try { host(""); } catch { n++; Goccia.gc(); } } n;') = 'memory',
      'eight refusals in a function the host calls');
    { and in one that the host calls with no script running }
    F := B.Values.GetProperty(B.Values.GlobalObject, 'refuse');
    R := B.Call(F, B.Values.Undefined, [B.Values.NewNumber(7), B.Values.NewBoolean(True)]);
    Check(R.Ok, 'seven refusals in the host''s call: ' + string(R.ErrorMessage));
    R := B.Call(F, B.Values.Undefined, [B.Values.NewNumber(8), B.Values.NewBoolean(True)]);
    Check(R.Aborted = gaMemoryLimit, 'eight refusals in the host''s call: ' + string(R.ErrorMessage));
    Check(Rounds(B, 'held.length = 0; refuse(8, true)') = '0', 'what was refused fits once the script lets go');
    { a charge for one engine that another engine's callback makes and that is refused: no refusal of the other one's }
    Eval(B, FULL);
    InA.Act := ChargeOther;
    Check(Rounds(A, 'let n = 0; for (let i = 0; i < 40; i++) { try { host(""); } catch { n++; } } n;') = '40',
      'charges for the other engine that it refuses');
    { and one for this engine, made while the other one runs: this engine's, when its callback counts it }
    Own.Other := A;
    Own.Act := KeepRefusal;
    Eval(B, 'globalThis.back = () => host("");');
    InA.Act := CountKept;
    Check(Rounds(A, 'let n = 0; for (let i = 0; i < 7; i++) { try { host(""); } catch { n++; } } n;') = '7',
      'seven charges for this engine, refused while the other one runs');
    Check(Rounds(A, 'let n = 0; for (let i = 0; i < 8; i++) { try { host(""); } catch { n++; } } n;') = 'memory',
      'eight charges for this engine, refused while the other one runs');
  finally
    B.Free;
    A.Free;
    InA.Free;
    Own.Free;
  end;
end;

{ ---- what is refused ---- }

procedure DoFree(AEngine: TGocciaEngine);
begin
  AEngine.Free;
end;

procedure DoMakeCurrent(AEngine: TGocciaEngine);
begin
  AEngine.MakeCurrent;
end;

procedure DoRun(AEngine: TGocciaEngine);
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/again.js', '1');
  if not R.Ok then raise Exception.Create(string(R.ErrorMessage));
end;

procedure DoStep(AEngine: TGocciaEngine);
var
  R: TGocciaRunResult;
begin
  R := AEngine.RunPending(0);
  if not R.Ok then raise Exception.Create(string(R.ErrorMessage));
end;

procedure DoToRaw(AEngine: TGocciaEngine);
begin
  AEngine.Values.ToRaw(AEngine.Values.NewNumber(1));
end;

procedure DoFromRaw(AEngine: TGocciaEngine);
begin
  AEngine.Values.FromRaw(VTrue);
end;

procedure DoRawEngine(AEngine: TGocciaEngine);
begin
  EngineInit;
end;

procedure DoSandbox(AEngine: TGocciaEngine);
var
  Context: TGocciaSandboxContext;
begin
  Context := TGocciaSandboxContext.Create;
  try
    SetSandbox(Context);
  finally
    Context.Free;
  end;
end;

procedure DoNoSandbox(AEngine: TGocciaEngine);
begin
  SetSandbox(nil);
end;

procedure DoLateSandbox(AEngine: TGocciaEngine);
var
  Context: TGocciaSandboxContext;
begin
  Context := TGocciaSandboxContext.Create;
  try
    AEngine.Sandbox := Context;
  finally
    Context.Free;
  end;
end;

{ in B's function, called from A's: A is up the stack }
function TryAll(AVisit: TVisit; const AText: string): string;
begin
  Refused('freeing an engine further up the stack', 'cannot be freed', DoFree, AVisit.Other);
  Refused('freeing the engine that calls', 'cannot be freed', DoFree, AVisit.Engine);
  Refused('another current engine inside a call', 'inside a call', DoMakeCurrent, AVisit.Other);
  Refused('a run of an engine further up the stack', 'Run cannot be called', DoRun, AVisit.Other);
  Refused('a turn of an engine further up the stack', 'RunPending cannot be called', DoStep, AVisit.Other);
  Refused('a raw value of an engine further up the stack', 'MakeCurrent', DoToRaw, AVisit.Other);
  Refused('a raw value for an engine further up the stack', 'MakeCurrent', DoFromRaw, AVisit.Other);
  Result := 'refused';
end;

type
  TForeign = class(TThread)
  protected
    procedure Execute; override;
  public
    Engine, Beside: TGocciaEngine;
    Failure: string;
  end;

procedure TForeign.Execute;
var
  Own: TGocciaEngine;
begin
  try
    Own := NewEngine;
    try
      Refused('a run on another thread', 'thread', DoRun, Engine);
      Refused('a swapped-out engine''s run on another thread', 'thread', DoRun, Beside);
      Refused('freeing on another thread', 'thread', DoFree, Beside);
      Refused('MakeCurrent on another thread', 'thread', DoMakeCurrent, Beside);
      Expect(Own, '6 * 7', '42', 'the thread''s own engine');
    finally
      Own.Free;
    end;
  except
    on E: Exception do Failure := E.Message;
  end;
  RunThreadvarCleanups;
end;

{ frees AEngine, which is in use }
function FreeInUse(AEngine: TGocciaEngine): string;
begin
  Refused('Free of an engine in use', 'cannot be freed', DoFree, AEngine);
  Result := 'refused';
end;

function FreeOther(AVisit: TVisit; const AText: string): string;
begin
  Result := FreeInUse(AVisit.Other);
end;

function FreeOwn(AVisit: TVisit; const AText: string): string;
begin
  Result := FreeInUse(AVisit.Engine);
end;

procedure CheckRefusals;
var
  A, B: TGocciaEngine;
  InA, InB: TVisit;
  Foreign: TForeign;
begin
  A := NewEngine;
  B := NewEngine;
  InA := TVisit.Create(A, B);
  InB := TVisit.Create(B, A);
  try
    InA.Act := CallOther;
    InB.Act := TryAll;
    Eval(B, 'globalThis.back = (t) => host(t);');
    Expect(A, 'const mine = { a: 1 }; host("") + mine.a', 'refused1', 'what an engine inside another is refused');
    Expect(B, 'typeof back', 'function', 'the inner engine afterwards');
    B.MakeCurrent;
    Refused('a raw value of the engine that is not current', 'MakeCurrent', DoToRaw, A);
    DoToRaw(B);
    A.MakeCurrent;
    DoToRaw(A);
    DoFromRaw(A);
    Refused('EngineInit beside other engines', 'This thread has an engine', DoRawEngine, nil);
    Refused('SetSandbox beside other engines', 'TGocciaEngine.Sandbox', DoSandbox, nil);
    Refused('a sandbox for an engine whose host is there', 'host', DoLateSandbox, A);
    Foreign := TForeign.Create(True);
    Foreign.Engine := A;
    Foreign.Beside := B;
    Foreign.Start;
    Foreign.WaitFor;
    try
      Check(Foreign.Failure = '', 'another thread: ' + Foreign.Failure);
    finally
      Foreign.Free;
    end;
  finally
    A.Free;
    B.Free;
    InA.Free;
    InB.Free;
  end;
  { the thread's engines are all saved: neither would be seen by the one that is used next }
  InB := nil;
  A := NewEngine;
  B := NewEngine;
  try
    FreeAndNil(B);
    Check((CurrentEngine = nil) and (EnginesOnThread = 1), 'no engine is current');
    Refused('EngineInit beside a saved engine', 'This thread has an engine', DoRawEngine, nil);
    Refused('SetSandbox beside a saved engine', 'TGocciaEngine.Sandbox', DoSandbox, nil);
    Refused('SetSandbox of none beside a saved engine', 'TGocciaEngine.Sandbox', DoNoSandbox, nil);
    Expect(A, 'typeof fs', 'undefined', 'the saved engine');
    { an engine whose own code has the thread, by its raw values alone }
    B := NewEngine;
    InB := TVisit.Create(B, A);
    InB.Act := FreeOther;
    A.MakeCurrent;
    PushRoot(VUndefined);
    try
      Expect(B, 'host("")', 'refused', 'an engine whose raw values are in use, freed from another');
    finally
      PopRoots(1);
    end;
    Expect(A, '1 + 1', '2', 'the engine whose raw values were in use');
  finally
    A.Free;
    B.Free;
    InB.Free;
  end;
  { EngineInit's engine keeps the thread for itself }
  EngineInit;
  try
    try
      TGocciaEngine.Create.Free;
      raise EHostsOwn.Create('an engine beside EngineInit''s was not refused');
    except
      on E: EHostsOwn do raise;
      on E: Exception do Check(Pos('made without a TGocciaEngine', E.Message) > 0, 'beside EngineInit''s: ' + E.Message);
    end;
  finally
    EngineDone;
  end;
end;

{ ---- limits and stop requests ---- }

type
  { asks for a stop once a script says it is there }
  TStopper = class(TThread)
  protected
    procedure Execute; override;
  public
    Handle: IGocciaAbortHandle;
    There, Asked: LongInt;
  end;

procedure TStopper.Execute;
var
  Started: QWord;
begin
  Started := GetTickCount64;
  while (InterlockedCompareExchange(There, 0, 0) = 0) and (GetTickCount64 - Started < MEET_MS) do Sleep(1);
  Handle.Request;
  InterlockedExchange(Asked, 1);
end;

var
  Stopper: TStopper;

{ the visit's script is there: the stop may be asked for }
function SayThere(AVisit: TVisit; const AText: string): string;
begin
  InterlockedExchange(Stopper.There, 1);
end;

{ a deadline that passes while its engine is being saved, and one while it is being loaded: the copy has the interrupt and
  the frame limit from before }
function StopHalfCopied(AVisit: TVisit; const AText: string): string;
var
  Interrupt, FrameLimit: PLongInt;
  Copied, CopiedLimit, Limit: LongInt;
begin
  StopWords(Interrupt, FrameLimit);
  Limit := FrameLimit^;
  Check((Interrupt^ = 0) and (Limit > 0), 'the run has no stop yet');
  Interrupt^ := 1;
  Copied := 1;
  CopiedLimit := Limit;
  StopsLeaveThread(@Copied, @CopiedLimit);
  Result := Format('%d,%d', [Copied, CopiedLimit]);
  Interrupt^ := 0;
  Copied := 1;
  StopsTakeThread(@Copied);
  Result := Result + Format('|%d,%d', [Interrupt^, FrameLimit^]);
  Interrupt^ := 0;
  FrameLimit^ := Limit;
end;

var
  { the outer engine's deadline }
  OuterMs: Integer;
  { how the engine that followed the outer one's stop ended (Follow); "handle" is "values" with a handle captured }
  Followed: string;

{ the inner engine works until the outer one's deadline is past, or its stop was asked for on another thread }
function Outlast(AVisit: TVisit; const AText: string): string;
const
  SPIN: UnicodeString = 'let n = 0; for (let i = 0; i < 1000; i++) n += i; n;';
var
  Started: QWord;
begin
  Started := GetTickCount64;
  if Stopper <> nil then
  begin
    InterlockedExchange(Stopper.There, 1);
    while (InterlockedCompareExchange(Stopper.Asked, 0, 0) = 0) and (GetTickCount64 - Started < MEET_MS) do
      Eval(AVisit.Other, SPIN);
    Check(Stopper.Asked <> 0, 'the other thread asked');
  end
  else
    while GetTickCount64 - Started < QWord(OuterMs) * 3 do Eval(AVisit.Other, SPIN);
  { whole runs of the inner engine after the outer one's stop is due }
  Result := Eval(AVisit.Other, SPIN);
end;

{ the inner engine runs into its own limit; the outer one is told }
function SpendOwn(AVisit: TVisit; const AText: string): string;
const
  NAMES: array[TGocciaAbort] of string = ('none', 'timeout', 'instructions', 'memory', 'stopped');
var
  R: TGocciaRunResult;
begin
  R := AVisit.Other.Run('/spend.js', UnicodeString(AText));
  Result := NAMES[R.Aborted];
end;

{ the inner engine follows the outer one's stop while it runs a script ("run"), or while the host calls one of its
  functions through its Values }
function Follow(AVisit: TVisit; const AText: string): string;
var
  V: IGocciaValues;
  Spin: TGocciaHandle;
begin
  Result := 'went on';
  AVisit.Other.FollowStop(RunAbortSignal);
  try
    if AText = 'handle' then AVisit.Other.CaptureAbortHandle;
    if AText = 'run' then
    begin
      if AVisit.Other.Run('/spin.js', 'spin()').Aborted = gaHostAbort then Result := 'stopped';
      Exit;
    end;
    V := AVisit.Other.Values;
    Spin := V.GetProperty(V.GlobalObject, 'spin');
    try
      V.Call(Spin, V.Undefined, []);
    except
      on E: EGocciaValueError do
        if E.Status = gvsStopped then Result := 'stopped' else Result := E.Message;
    end;
    V.Release(Spin);
  finally
    AVisit.Other.FollowStop(nil);
    Followed := Result;
  end;
end;

{ the inner engine gets a global, and then a data file with more names than its instructions allow }
function SetUpOther(AVisit: TVisit; const AText: string): string;
const
  NAMES_GIVEN = 1000;
var
  Err: UnicodeString;
  Many: string;
  I: Integer;
begin
  Many := '"n0": 0';
  for I := 1 to NAMES_GIVEN - 1 do Many := Many + Format(', "n%d": %d', [I, I]);
  Check(AVisit.Other.InjectInlineGlobal('given', UnicodeString(AText), Err), 'a global: ' + string(Err));
  Check(not AVisit.Other.InjectDataGlobals(UnicodeString('{' + Many + '}'), '.json', '/many.json', Err),
    'a data file within the limit');
  Check(AVisit.Other.SetupAborted = gaInstructionLimit, 'the data file''s limit: ' + string(Err));
  Result := 'set up';
end;

procedure CheckLimits(ATemplate: TGocciaEngineTemplate);
const
  NAMES_ALLOWED = 100;
var
  A, B: TGocciaEngine;
  InA, InB: TVisit;
  R: TGocciaRunResult;
  Count: QWord;
  How: string;
begin
  A := NewEngine(ATemplate);
  B := NewEngine(ATemplate);
  InA := TVisit.Create(A, B);
  InB := TVisit.Create(B, A);
  try
    if ATemplate <> nil then
      Check((A.Cloned = ATemplate.Available) and (B.Cloned = ATemplate.Available), 'the template''s engines are its clones');
    Furnish(A, 1);
    Furnish(B, 2);
    A.TimeoutMs := FAR_MS;
    InA.Act := StopHalfCopied;
    Expect(A, 'host("")', '1,0|1,0', 'a deadline during a change');
    { the outer one's deadline passes inside the inner one }
    InA.Act := Outlast;
    InA.Calls := 0;
    OuterMs := SHORT_MS;
    repeat
      A.TimeoutMs := OuterMs;
      R := A.Run('/outer.js', 'globalThis.told = host(""); while (true) {}');
      Check(R.Aborted = gaTimeout, 'the outer engine''s deadline: ' + string(R.ErrorMessage));
      { a busy machine can take all of a short deadline before the script gets to its call }
      OuterMs := OuterMs * 4;
    until (InA.Calls > 0) or (OuterMs > MEET_MS);
    Check(InA.Calls = 1, 'the outer engine''s call');
    A.TimeoutMs := 0;
    ExpectFurnished(A, 1, 1, 'the outer one after its deadline');
    ExpectFurnished(B, 2, 1, 'the inner one after the outer one''s deadline');
    { the inner one's own deadline, instruction and memory limit, inside the outer one's far deadline }
    InA.Act := SpendOwn;
    A.TimeoutMs := FAR_MS;
    B.TimeoutMs := SHORT_MS;
    Expect(A, 'const r = host("while (true) {}"); let n = 0; for (let i = 0; i < 200000; i++) n++; r + n', 'timeout200000',
      'the inner engine''s deadline');
    B.TimeoutMs := 0;
    B.MaxInstructions := 100000;
    A.MaxInstructions := 5000000;
    Expect(A, 'const r = host("while (true) {}") + host("while (true) {}"); r', 'instructionsinstructions',
      'the inner engine''s instruction limit');
    { a set-up step has limits of its own too }
    InA.Act := SetUpOther;
    B.MaxInstructions := NAMES_ALLOWED;
    Expect(A, 'const r = host(`"there"`); let n = 0; for (let i = 0; i < 200000; i++) n++; [r, n, typeof given].join()',
      'set up,200000,undefined', 'the inner engine''s set-up');
    InA.Act := SpendOwn;
    B.MaxInstructions := 0;
    A.MaxInstructions := 0;
    Expect(B, 'given', 'there', 'the inner engine''s global');
    B.MaxMemory := 24 * 1024 * 1024;
    Expect(A, 'const mine = kept.map((o) => o.text); const r = host("const a = []; while (true) try { a.push(new Array(1000).fill(a.length)); } catch {}"); ' +
      'Goccia.gc(); r + (mine.join() === kept.map((o) => o.text).join())', 'memorytrue', 'the inner engine''s memory limit');
    B.MaxMemory := 0;
    { the outer one's count leaves the inner one's out }
    A.MeasureInstructions := True;
    InA.Act := RunOther;
    R := A.Run('/count.js', 'host("1");');
    Count := R.InstructionCount;
    R := A.Run('/count.js', 'host("let n = 0; for (let i = 0; i < 100000; i++) n += i; n");');
    Check(R.HasInstructionCount and (R.InstructionCount < Count + 1000), 'the outer engine''s count: ' +
      IntToStr(R.InstructionCount) + ' after ' + IntToStr(Count));
    A.MeasureInstructions := False;
    { a stop from the inner one's own function, and from another thread, for the outer one }
    Stopper := TStopper.Create(True);
    Stopper.Handle := A.CaptureAbortHandle;
    Stopper.Start;
    InA.Act := Outlast;
    R := A.Run('/stopped.js', 'globalThis.told = host(""); while (true) {}');
    Stopper.WaitFor;
    FreeAndNil(Stopper);
    Check(R.Aborted = gaHostAbort, 'the outer engine''s stop from another thread: ' + string(R.ErrorMessage));
    { for the inner one }
    Stopper := TStopper.Create(True);
    Stopper.Handle := B.CaptureAbortHandle;
    Stopper.Start;
    InA.Act := SpendOwn;
    InB.Act := SayThere;
    Expect(A, 'host("host(``); while (true) {}") + [].owner', 'stoppede1', 'the inner engine''s stop from another thread');
    Stopper.WaitFor;
    FreeAndNil(Stopper);
    { for the outer one, which the inner one follows }
    Eval(B, 'globalThis.spin = () => { host(""); while (true) {} };');
    InA.Act := Follow;
    for How in TArray<string>.Create('run', 'values', 'handle') do
    begin
      Stopper := TStopper.Create(True);
      Stopper.Handle := A.CaptureAbortHandle;
      Stopper.Start;
      R := A.Run('/followed.js', UnicodeString('globalThis.heard = host("' + How + '"); heard = "went on";'));
      Stopper.WaitFor;
      FreeAndNil(Stopper);
      Check((R.Aborted = gaHostAbort) and (Followed = 'stopped'), 'the engine that follows a stop, ' + How + ': ' + Followed +
        ', ' + string(R.ErrorMessage));
      { also the entry that the handle captured during the use was for, which nobody asked to stop }
      Expect(B, '[].owner', 'e2', 'the engine that followed, ' + How);
      Expect(A, 'typeof heard', 'undefined', 'the stopped engine, ' + How);
    end;
    { a stop that comes while neither runs }
    Stopper := TStopper.Create(True);
    Stopper.Handle := A.CaptureAbortHandle;
    Stopper.There := 1;
    B.MakeCurrent;
    Stopper.Start;
    Stopper.WaitFor;
    FreeAndNil(Stopper);
    Expect(B, '[].owner', 'e2', 'the engine that was not stopped');
    R := A.Run('/stopped.js', '1');
    Check(R.Aborted = gaHostAbort, 'the engine that was stopped as it was swapped out');
    ExpectFurnished(A, 1, 2, 'the outer one after its stops');
    ExpectFurnished(B, 2, 2, 'the inner one after its limits');
  finally
    B.Free;
    A.Free;
    InA.Free;
    InB.Free;
  end;
end;

{ ---- what waits, and what other threads and native code hold ---- }

type
  TReleaser = class(TThread)
  protected
    procedure Execute; override;
  public
    Values: IGocciaValues;
    Handles: array of TGocciaHandle;
    Failure: string;
  end;

procedure TReleaser.Execute;
var
  H: TGocciaHandle;
begin
  try
    for H in Handles do Values.Release(H);
  except
    on E: Exception do Failure := E.Message;
  end;
end;

procedure Start(AEngine: TGocciaEngine; const ASource: UnicodeString);
var
  R: TGocciaRunResult;
begin
  R := AEngine.Start('/start.js', ASource);
  Check(R.Ok, string(ASource) + ': ' + string(R.ErrorMessage));
end;

{ the turns until no work is left }
procedure Finish(AEngine: TGocciaEngine);
var
  R: TGocciaRunResult;
begin
  repeat
    R := AEngine.RunPending(-1);
    Check(R.Ok, 'a turn: ' + string(R.ErrorMessage));
  until not R.HasPending;
end;

procedure CheckWaiting;
const
  WAITS: UnicodeString = 'globalThis.view = new Int32Array(new SharedArrayBuffer(8)); globalThis.woken = []; ' +
    'for (const i of [0, 1]) Atomics.waitAsync(view, i, 0).value.then((r) => woken.push(i + r)); ' +
    'globalThis.walk = (function* () { for (const o of kept) yield o.text; })(); walk.next(); ' +
    'globalThis.steps = []; (async () => { for (const i of [1, 2, 3]) { await new Promise((f) => setTimeout(f, i)); steps.push(i); } })();';
  HELD = 2000;
var
  A, B, C: TGocciaEngine;
  Releaser: TReleaser;
  R: TGocciaRunResult;
  I: Integer;
  V: IGocciaValues;
  Started: QWord;
begin
  A := NewEngine;
  B := NewEngine;
  C := nil;
  Releaser := TReleaser.Create(True);
  try
    Furnish(A, 1);
    Furnish(B, 2);
    Start(A, WAITS);
    Start(B, WAITS);
    C := NewEngine;
    Furnish(C, 3);
    Start(C, WAITS);
    { an engine with waiters and suspended work goes; the others' stay }
    FreeAndNil(B);
    Start(A, 'Atomics.notify(view, 0);');
    Started := GetTickCount64;
    repeat
      R := A.RunPending(10);
      Check(R.Ok, 'a turn: ' + string(R.ErrorMessage));
      C.RunPending(0);
    until (Eval(C, '1') = '1') and (GetTickCount64 - Started > 100);
    { the other index's wait is still there, and so is the other engine's }
    Start(A, 'Atomics.notify(view, 1);');
    Finish(A);
    Expect(A, '[woken.join(), walk.next().value, steps.join()].join("|")', '0ok,1ok|e1:1|1,2,3', 'the first engine''s waits');
    Start(C, 'Atomics.notify(view, 1); Atomics.notify(view, 0);');
    Finish(C);
    Expect(C, '[woken.sort().join(), walk.next().value, steps.join()].join("|")', '0ok,1ok|e3:1|1,2,3', 'the last engine''s waits');
    { releases from another thread for an engine that is not current }
    V := A.Values;
    SetLength(Releaser.Handles, HELD);
    for I := 0 to HELD - 1 do Releaser.Handles[I] := V.NewString(UnicodeString('held ' + IntToStr(I)));
    Releaser.Values := V;
    Check(V.HeldCount = HELD, 'held');
    C.MakeCurrent;
    Releaser.Start;
    { this engine runs and collects meanwhile }
    for I := 1 to 20 do Eval(C, 'kept.map((o) => ({ ...o })).length; Goccia.gc();');
    Releaser.WaitFor;
    Check(Releaser.Failure = '', 'releases from another thread: ' + Releaser.Failure);
    Check(V.HeldCount = 0, 'what is held after them');
    for I := 1 to 3 do ExpectFurnished(A, 1, I, 'the engine whose handles were released');
  finally
    C.Free;
    B.Free;
    A.Free;
    Releaser.Free;
  end;
end;

type
  { what an engine asks its host for: a module that comes later. Meanwhile the other engine runs a script, or gets the
    module that it waits for }
  TLater = class
  public
    Other: TGocciaEngine;
    Supplies: Boolean;
    Asked, Answered: Integer;
    function Ask(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
  end;

const
  LATE_MODULE: UnicodeString = 'app:/late.js';

function Supply(AEngine: TGocciaEngine; const AText: UnicodeString): Boolean;
var
  Answer: TGocciaModuleProviderAnswer;
begin
  Answer := Default(TGocciaModuleProviderAnswer);
  Answer.Kind := mpaSource;
  Answer.Source := 'export const late = "' + AText + '";';
  Result := AEngine.SupplyModule(LATE_MODULE, Answer);
end;

function TLater.Ask(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
var
  Error: string;
begin
  Inc(Asked);
  if Other <> nil then
    if Supplies then Inc(Answered, Ord(Supply(Other, 'first')))
    else Inc(Answered, Ord(TryEval(Other, '6 * 7', Error) = '42'));
  AAnswer.Kind := mpaLater;
  Result := True;
end;

{ entries of several engines wait for modules of one name, and each gets its own }
procedure CheckLateModules;
const
  ENTRY: UnicodeString = 'import { late } from "app:/late.js"; globalThis.got = late;';
var
  A, B, C: TGocciaEngine;
  InA, InB, InC: TLater;
begin
  A := NewEngine;
  B := NewEngine;
  C := NewEngine;
  InA := TLater.Create;
  InB := TLater.Create;
  InC := TLater.Create;
  try
    InA.Other := B;
    InB.Other := A;
    InB.Supplies := True;
    { none of the first two is current }
    A.ModuleFallback := InA.Ask;
    B.ModuleFallback := InB.Ask;
    C.ModuleFallback := InC.Ask;
    Start(A, ENTRY);
    Check((InA.Asked = 1) and (InA.Answered = 1), 'a script of another engine while a module is asked for');
    Check(A.ImportsWaiting and not B.ImportsWaiting and not Supply(B, 'none'), 'only the first engine waits');
    Start(C, ENTRY);
    { the first engine's module is supplied while the second asks for its own }
    Start(B, ENTRY);
    Check((InB.Asked = 1) and (InB.Answered = 1), 'a module supplied from another engine''s callback');
    Check(not Supply(A, 'again'), 'a module supplied twice');
    { an engine that waits goes; the others' imports stay }
    FreeAndNil(C);
    Finish(A);
    Expect(A, 'got', 'first', 'the first engine''s module');
    Check(B.ImportsWaiting and not A.ImportsWaiting, 'only the second engine waits');
    Check(Supply(B, 'second'), 'the second engine''s module was refused');
    A.MakeCurrent;
    A.ResumeImports;
    Finish(B);
    Expect(B, 'got', 'second', 'the second engine''s module');
    Expect(A, 'got', 'first', 'the first engine''s module after it');
    Check((InA.Asked = 1) and (InB.Asked = 1) and (InC.Asked = 1), 'each engine asks its own host once');
  finally
    C.Free;
    B.Free;
    A.Free;
    InC.Free;
    InB.Free;
    InA.Free;
  end;
end;

{$IF DEFINED(CPUX86_64) OR DEFINED(CPUAARCH64) OR DEFINED(CPUI386)}
type
  TNativeCallback = function(AValue: LongInt): LongInt; cdecl;
  TNativeSignal = procedure(AValue: LongInt); cdecl;

var
  NativeCallback: TNativeCallback;
  NativeSignal: TNativeSignal;

{ native code calls back the first engine from the second's }
function CallNative(AVisit: TVisit; const AText: string): string;
begin
  Result := IntToStr(NativeCallback(StrToInt(AText)));
end;

function SignalNative(AVisit: TVisit; const AText: string): string;
begin
  NativeSignal(StrToInt(AText));
  Result := 'signalled';
end;

type
  { a thread without an engine calls an engine's callback, which only answers with zero }
  TNativeCaller = class(TThread)
  protected
    procedure Execute; override;
  end;

procedure TNativeCaller.Execute;
begin
  NativeCallback(1);
end;

{ B's script calls native code whose callback, a function of the first engine's, meets an exception of the host's: it goes
  on through B, whose script catches nothing, and leaves neither engine anything of it }
procedure ExpectOwnThrough(A, B: TGocciaEngine; const AWhat: string);
var
  Error: string;
begin
  Error := '';
  try
    Eval(B, 'let r = 0; try { r = back("7"); } catch { r = 1; } r;');
  except
    on E: EHostsOwn do Error := E.Message;
  end;
  Check(Error = 'the host''s: ', 'the host''s exception from ' + AWhat + ': ' + Error);
  Expect(A, 'typeof told', 'string', 'the callback''s engine after the host''s exception from ' + AWhat);
  Expect(B, 'typeof back', 'function', 'the calling engine after the host''s exception from ' + AWhat);
end;

procedure CheckNativeCallbacks;
var
  A, B, C: TGocciaEngine;
  {$IF DEFINED(LINUX) AND DEFINED(CPU64)}
  Caller: TNativeCaller;
  {$ENDIF}
  InA, InB, InC: TVisit;
  Error: UnicodeString;
begin
  A := NewEngine;
  B := NewEngine;
  C := NewEngine;
  InA := nil;
  InB := nil;
  InC := nil;
  try
    C.Capabilities := TGocciaCapabilities.None.Allow(gcFFI);
    A.Capabilities := TGocciaCapabilities.None.Allow(gcFFI);
    Check(A.PrepareHost(Error), 'the host with FFI: ' + string(Error));
    InA := TVisit.Create(A, B);
    InB := TVisit.Create(B, A);
    InA.Act := CallOther;
    InB.Act := CallNative;
    Eval(A, 'globalThis.sum = 0; globalThis.cb = FFI.callback({ args: ["i32"], returns: "i32" }).create((n) => { sum += n; Goccia.gc(); return n * 3; });');
    Eval(B, 'globalThis.back = (t) => { const mine = { t }; return host(mine.t) + ":" + mine.t; };');
    NativeCallback := TNativeCallback(Pointer(PtrUInt(StrToInt64(Eval(A, 'String(cb.address)')))));
    { the first one is current }
    Check(NativeCallback(1) = 3, 'a callback of the engine that is current');
    B.MakeCurrent;
    Check(NativeCallback(2) = 6, 'a callback of the engine that is not');
    Expect(B, 'back("4")', '12:4', 'a callback from inside the other engine''s call');
    Expect(A, 'host("5") + ":" + sum', '15:5:12', 'a callback from inside its own engine''s call');
    { the callback's engine cannot be freed while it runs, though no entry of its own is under way }
    InA.Act := FreeOwn;
    Eval(A, 'globalThis.told = "";');
    NativeCallback := TNativeCallback(Pointer(PtrUInt(StrToInt64(Eval(A,
      'globalThis.freeing = FFI.callback({ args: ["i32"], returns: "i32" }).create((n) => { told = host(""); return n + 1; }); String(freeing.address)')))));
    Expect(B, 'back("6")', '7:6', 'a callback that frees its engine');
    Expect(A, 'told', 'refused', 'the callback''s engine after it');
    { an exception of the host's in the callback goes on through the engine that called it }
    InA.Act := RaiseOwn;
    ExpectOwnThrough(A, B, 'a callback');
    { also when the callback answers with a promise, whose failure native code is not told of }
    NativeSignal := TNativeSignal(Pointer(PtrUInt(StrToInt64(Eval(A,
      'globalThis.later = FFI.callback({ args: ["i32"], returns: "void" }).create(async () => { host(""); }); String(later.address)')))));
    InB.Act := SignalNative;
    ExpectOwnThrough(A, B, 'an async callback');
    {$IF DEFINED(LINUX) AND DEFINED(CPU64)}
    { a script's error in the callback is an error of the native call that the other engine made }
    Eval(A, 'globalThis.order = FFI.callback({ args: ["pointer", "pointer"], returns: "i32" }).create(() => { throw new RangeError("from " + tagged); }); ' +
      'globalThis.tagged = "the first";');
    Expect(C, 'const sort = FFI.open("libc.so.6").bind("qsort", { args: ["pointer", "u64", "u64", "u64"], returns: "void" }); ' +
      'const list = new Int32Array([2, 1]); let met = "none"; try { sort(list, 2, 4, ' + UnicodeString(Eval(A, 'String(order.address)')) +
      '); } catch (e) { met = [e instanceof Error, e.name, e.message].join(); } globalThis.sorts = () => sort(list, 1, 4, 0); met', 'true,Error,RangeError: from the first',
      'a script''s error from a callback');
    { a callback that another thread called fails the next native call of its own engine, and no other's }
    Caller := TNativeCaller.Create(False);
    Caller.WaitFor;
    Caller.Free;
    Expect(C, 'sorts(); "sorted"', 'sorted', 'a native call after another engine''s callback was called wrongly');
    Expect(A, 'const abs = FFI.open("libc.so.6").bind("abs", { args: ["i32"], returns: "i32" }); let why = ""; ' +
      'try { abs(-1); } catch (e) { why = e.name; } why + abs(-2)', 'TypeError2', 'the callback''s engine told of it');
    { native code writes to the caller's bytes after a callback of the other engine's had the caller collect: they stay
      where the call found them }
    InC := TVisit.Create(A, C);
    InC.Act := CallOther;
    Eval(A, 'globalThis.turn = FFI.callback({ args: ["pointer", "pointer"], returns: "i32" }).create(() => { host(""); return 1; });');
    Eval(C, 'globalThis.runs = 0; globalThis.back = () => { runs++; Goccia.gc(); return ""; };');
    Expect(C, 'const sort = FFI.open("libc.so.6").bind("qsort", { args: ["pointer", "u64", "u64", "u64"], returns: "void" }); ' +
      'const list = new Int32Array([1, 2]); sort(list, 2, 4, ' + UnicodeString(Eval(A, 'String(turn.address)')) + '); ' +
      'list.join() + ":" + runs', '2,1:1', 'bytes that native code has while the caller collects');
    {$ENDIF}
    Expect(A, 'cb.close(); sum', '12', 'the callback''s engine');
  finally
    A.Free;
    B.Free;
    C.Free;
    InA.Free;
    InB.Free;
    InC.Free;
  end;
end;
{$ELSE}
procedure CheckNativeCallbacks;
begin
end;
{$ENDIF}

{ ---- sandboxes and templates ---- }

procedure CheckSandboxes;
var
  Boxes: array[0..1] of TGocciaSandboxContext;
  Engines: array[0..1] of TGocciaEngine;
  Plain: TGocciaEngine;
  I: Integer;
begin
  Boxes[0] := TGocciaSandboxContext.Create;
  Boxes[1] := TGocciaSandboxContext.Create;
  Plain := NewEngine;
  Engines[0] := nil;
  Engines[1] := nil;
  try
    for I := 0 to 1 do
    begin
      Engines[I] := NewEngine;
      Engines[I].Sandbox := Boxes[I];
      Engines[I].SourceKind := gskModule;
      Boxes[I].Fs.WriteAllText('/name.txt', UnicodeString('box ' + IntToStr(I)));
    end;
    for I := 0 to 1 do
      Expect(Engines[I], 'import { readFileSync, writeFileSync } from "fs"; writeFileSync("/out.txt", "by " + readFileSync("/name.txt", "utf8")); ' +
        'readFileSync("/out.txt", "utf8");', 'by box ' + IntToStr(I), 'a sandbox');
    Expect(Plain, 'typeof fs', 'undefined', 'the engine without one');
    Plain.MakeCurrent;
    Check(not SandboxActive, 'an engine without a sandbox has one');
    Engines[1].MakeCurrent;
    Check(CurrentSandbox = Boxes[1], 'the second engine''s sandbox');
    FreeAndNil(Engines[1]);
    Engines[0].MakeCurrent;
    Check(CurrentSandbox = Boxes[0], 'the first engine''s sandbox after the second went');
    Check(Boxes[1].Fs.ReadAllText('/out.txt') = 'by box 1', 'what the second left');
  finally
    Engines[0].Free;
    Engines[1].Free;
    Plain.Free;
    Boxes[0].Free;
    Boxes[1].Free;
  end;
end;

{$IF DEFINED(LINUX) AND DEFINED(CPU64)}
{ ---- an engine that cannot be made ---- }

{ the bytes of address space that the process has }
function AddressSpace: QWord;
var
  Pages: TextFile;
  Size: string;
  I: Integer;
begin
  AssignFile(Pages, '/proc/self/statm');
  Reset(Pages);
  ReadLn(Pages, Size);
  CloseFile(Pages);
  I := Pos(' ', Size);
  Result := QWord(StrToInt64(Copy(Size, 1, I - 1))) * 4096;
end;

{ makes engines with ever more address space left, until one can be made }
function MakeStarved(AVisit: TVisit; const AText: string): string;
const
  STEP = 4 * 1024 * 1024;
  MOST = 64;
var
  Before, Low: TRLimit;
  Mine: TEngineState;
  Made: TGocciaEngine;
  Failures: Integer;
begin
  Failures := 0;
  Made := nil;
  Mine := CurrentEngine;
  Check(FpGetRLimit(RLIMIT_AS, @Before) = 0, 'the limit of the address space');
  while (Made = nil) and (Failures < MOST) do
  begin
    Low := Before;
    Low.rlim_cur := AddressSpace + QWord(Failures) * STEP;
    Check(FpSetRLimit(RLIMIT_AS, @Low) = 0, 'a limit of the address space');
    try
      try
        Made := TGocciaEngine.Create;
      except
        on E: Exception do Inc(Failures);
      end;
    finally
      FpSetRLimit(RLIMIT_AS, @Before);
    end;
    if Made = nil then
    begin
      Check(EnginesOnThread = 2, 'the thread''s engines after one that could not be made');
      Check(CurrentEngine = Mine, 'the calling engine has the thread back from one that could not be made');
      Expect(AVisit.Other, '1 + 1', '2', 'another engine after one that could not be made');
    end;
  end;
  Check(Made <> nil, 'no engine could be made');
  try
    Expect(Made, '2 + 2', '4', 'the one that could be made');
  finally
    Made.Free;
  end;
  Check(CurrentEngine = Mine, 'the calling engine has the thread back from the one that could be made');
  Check(Failures > 1, 'every engine could be made');
  Result := 'made';
end;

procedure CheckStarved;
var
  A, B: TGocciaEngine;
  InA: TVisit;
begin
  A := NewEngine;
  B := NewEngine;
  InA := TVisit.Create(A, B);
  try
    Furnish(A, 1);
    InA.Act := MakeStarved;
    Expect(A, 'const mine = kept[7]; host("") + (mine === kept[7])', 'madetrue', 'the engine whose function makes others');
    ExpectFurnished(A, 1, 1, 'the engine whose function made others');
  finally
    A.Free;
    B.Free;
    InA.Free;
  end;
end;

{ ---- fetch ---- }

{ one engine's requests take all it may run at once: another one's still starts, and is answered after the first engine
  went with its own }
procedure CheckFetches;
const
  AT_ONCE = 16;
  ANSWER: RawByteString = 'HTTP/1.1 200 OK'#13#10'Content-Length: 5'#13#10'Connection: close'#13#10#13#10'there';
var
  A, B: TGocciaEngine;
  Server: LongInt;
  Address: TInetSockAddr;
  Size: TSockLen;
  Connections: array of LongInt;
  Request: array[0..4095] of Byte;
  Url: UnicodeString;
  I: Integer;

  procedure TurnsUntil(AEngine: TGocciaEngine; ACount: Integer; const AWhat: string);
  var
    R: TGocciaRunResult;
    Started: QWord;
    Connection: LongInt;
  begin
    Started := GetTickCount64;
    while Length(Connections) < ACount do
    begin
      Check(GetTickCount64 - Started < MEET_MS, AWhat + ': ' + IntToStr(Length(Connections)) + ' requests');
      R := AEngine.RunPending(5);
      Check(R.Ok, AWhat + ': ' + string(R.ErrorMessage));
      Connection := fpAccept(Server, nil, nil);
      if Connection >= 0 then Connections := Connections + [Connection];
    end;
  end;

begin
  A := NewEngine;
  B := NewEngine;
  Connections := nil;
  Server := fpSocket(AF_INET, SOCK_STREAM, 0);
  try
    Address := Default(TInetSockAddr);
    Address.sin_family := AF_INET;
    Address.sin_addr := StrToNetAddr('127.0.0.1');
    Size := SizeOf(Address);
    Check((fpBind(Server, @Address, Size) = 0) and (fpListen(Server, 64) = 0) and
      (fpGetSockName(Server, @Address, @Size) = 0) and (FpFcntl(Server, F_SETFL, O_NONBLOCK) = 0), 'a server');
    Url := 'http://127.0.0.1:' + UnicodeString(IntToStr(NToHs(Address.sin_port))) + '/';
    A.Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
    B.Capabilities := TGocciaCapabilities.None.Allow(gcNet, '127.0.0.1');
    Start(A, 'for (let i = 0; i <= ' + UnicodeString(IntToStr(AT_ONCE)) + '; i++) fetch("' + Url + '").catch(() => {});');
    TurnsUntil(A, AT_ONCE, 'the first engine');
    for I := 1 to 5 do A.RunPending(5);
    Check(fpAccept(Server, nil, nil) < 0, 'the first engine runs more requests than it may');
    Start(B, 'globalThis.answer = ""; fetch("' + Url + '").then((r) => r.text()).then((t) => { answer = t; });');
    TurnsUntil(B, AT_ONCE + 1, 'the second engine');
    FreeAndNil(A);
    Check(fpRecv(Connections[AT_ONCE], @Request, SizeOf(Request), 0) > 0, 'the second engine''s request');
    fpSend(Connections[AT_ONCE], @ANSWER[1], Length(ANSWER), 0);
    Finish(B);
    Expect(B, 'answer', 'there', 'the second engine''s answer');
  finally
    A.Free;
    B.Free;
    for I := 0 to High(Connections) do CloseSocket(Connections[I]);
    CloseSocket(Server);
  end;
end;
{$ENDIF}

{ ---- the native stack ---- }

{ each engine keeps its own reserve of the thread's stack, for the parser and compiled code as for its calls }
procedure CheckReserves;
var
  A, B: TGocciaEngine;
  Bare, Plain, Kept: NativeUInt;
begin
  Bare := Goccia.NativeStackBounds.NativeStackLimit;
  A := NewEngine;
  B := nil;
  try
    Plain := Goccia.NativeStackBounds.NativeStackLimit;
    A.NativeStackReserve := 1024 * 1024;
    Kept := Goccia.NativeStackBounds.NativeStackLimit;
    if Kept = Plain then Exit;   { a host that does not know its stack, or a stack too small for a reserve }
    B := NewEngine;
    Check(Goccia.NativeStackBounds.NativeStackLimit = Plain, 'a new engine has the reserve of the one before');
    A.MakeCurrent;
    Check(Goccia.NativeStackBounds.NativeStackLimit = Kept, 'another engine took the reserve');
    B.MakeCurrent;
    Check(Goccia.NativeStackBounds.NativeStackLimit = Plain, 'the reserve came along');
    FreeAndNil(B);
    A.MakeCurrent;
    Check(Goccia.NativeStackBounds.NativeStackLimit = Kept, 'the end of another engine took the reserve');
  finally
    A.Free;
    B.Free;
  end;
  Check(Goccia.NativeStackBounds.NativeStackLimit = Bare, 'the reserve outlived its engine');
end;

{ ---- another stack than the thread's ---- }

const
  OTHER_STACK = 1024 * 1024;

type
  { what runs on a coroutine's stack, or on Windows a fiber's }
  TOnOther = record
    Act: TAction;
    Engine: TGocciaEngine;
    Failure: string;
  end;

var
  { the innermost one }
  OnOther: TOnOther;

{ no exception may leave the stack that it was raised on }
procedure ActOnOther;
begin
  try
    OnOther.Act(OnOther.Engine);
  except
    on E: Exception do OnOther.Failure := E.ClassName + ': ' + E.Message;
  end;
end;

{$IFDEF MSWINDOWS}
type
  TFiberStart = procedure(AData: Pointer); stdcall;

function ConvertThreadToFiber(AData: Pointer): Pointer; stdcall; external 'kernel32' name 'ConvertThreadToFiber';
function ConvertFiberToThread: LongBool; stdcall; external 'kernel32' name 'ConvertFiberToThread';
{ CreateFiber's size is what the system commits at once, and the stack is as large as the program's }
function CreateFiberEx(ACommit, AReserve: PtrUInt; AFlags: LongWord; AStart: TFiberStart; AData: Pointer): Pointer; stdcall;
  external 'kernel32' name 'CreateFiberEx';
procedure SwitchToFiber(AFiber: Pointer); stdcall; external 'kernel32' name 'SwitchToFiber';
procedure DeleteFiber(AFiber: Pointer); stdcall; external 'kernel32' name 'DeleteFiber';

procedure StartFiber(AHome: Pointer); stdcall;
begin
  ActOnOther;
  SwitchToFiber(AHome);
end;

var
  { the fiber that runs; nil while the thread is none }
  Running: Pointer;

procedure SwitchToOther(AGuarded: Boolean);
var
  Outer, Home, Fiber: Pointer;
begin
  Outer := Running;
  Home := Outer;
  if Home = nil then Home := ConvertThreadToFiber(nil);
  Check(Home <> nil, 'ConvertThreadToFiber');
  Fiber := CreateFiberEx(0, OTHER_STACK, 0, StartFiber, Home);
  Check(Fiber <> nil, 'CreateFiberEx');
  Running := Fiber;
  SwitchToFiber(Fiber);
  Running := Outer;
  DeleteFiber(Fiber);
  if Outer = nil then ConvertFiberToThread;
end;
{$ELSE}
const
  { ucontext_t: its size at the most, and the words that makecontext reads }
  CONTEXT_BYTES = 16 * 1024;
  {$IFDEF DARWIN}
  CONTEXT_STACK = 8;
  CONTEXT_SIZE = 16;
  CONTEXT_LINK = 32;
  {$ELSE}
  CONTEXT_LINK = 8;
  CONTEXT_STACK = 16;
  CONTEXT_SIZE = 32;
  {$ENDIF}
  GUARD_BYTES = 64 * 1024;

type
  TContextStart = procedure; cdecl;

function getcontext(AContext: PByte): LongInt; cdecl; external 'c' name 'getcontext';
procedure makecontext(AContext: PByte; AStart: TContextStart; ACount: LongInt); cdecl; external 'c' name 'makecontext';
function swapcontext(AFrom, ATo: PByte): LongInt; cdecl; external 'c' name 'swapcontext';
function mprotect(AMemory: Pointer; ASize: PtrUInt; AProtection: LongInt): LongInt; cdecl; external 'c' name 'mprotect';

procedure StartContext; cdecl;
begin
  ActOnOther;
end;

procedure SwitchToOther(AGuarded: Boolean);
var
  Memory: PByte;
  Contexts: array of Byte;
  Home, There: PByte;
begin
  Memory := fpMMap(nil, GUARD_BYTES + OTHER_STACK, PROT_NONE, MAP_PRIVATE or MAP_ANONYMOUS, -1, 0);
  Check(PtrInt(Memory) <> -1, 'mmap');
  Check(mprotect(Memory + GUARD_BYTES, OTHER_STACK, PROT_READ or PROT_WRITE) = 0, 'mprotect');
  if not AGuarded then fpMUnMap(Memory, GUARD_BYTES);
  SetLength(Contexts, 2 * CONTEXT_BYTES + 64);
  Home := PByte((PtrUInt(@Contexts[0]) + 63) and not PtrUInt(63));
  There := Home + CONTEXT_BYTES;
  Check(getcontext(There) = 0, 'getcontext');
  PPointer(There + CONTEXT_STACK)^ := Memory + GUARD_BYTES;
  PPtrUInt(There + CONTEXT_SIZE)^ := OTHER_STACK;
  PPointer(There + CONTEXT_LINK)^ := Home;
  makecontext(There, StartContext, 0);
  Check(swapcontext(Home, There) = 0, 'swapcontext');
  if AGuarded then fpMUnMap(Memory, GUARD_BYTES + OTHER_STACK)
  else fpMUnMap(Memory + GUARD_BYTES, OTHER_STACK);
end;
{$ENDIF}

procedure RunOnOther(AAct: TAction; AEngine: TGocciaEngine; AGuarded: Boolean = True);
var
  Outer: TOnOther;
  Failure: string;
begin
  Outer := OnOther;
  OnOther := Default(TOnOther);
  OnOther.Act := AAct;
  OnOther.Engine := AEngine;
  SwitchToOther(AGuarded);
  Failure := OnOther.Failure;
  OnOther := Outer;
  Check(Failure = '', 'on another stack: ' + Failure);
end;

{ how deep a recursion through a built-in gets }
function DepthOf(AEngine: TGocciaEngine): Integer;
begin
  Result := StrToInt(Eval(AEngine, 'let deepest = 0; const down = (d) => { deepest = d; [1].map(() => down(d + 1)); }; ' +
    'try { down(1); } catch (e) { if (e.name !== "RangeError") throw e; } deepest;'));
end;

procedure ExpectDepth(AEngine: TGocciaEngine; AWant: Integer; const AWhat: string);
var
  Got: Integer;
begin
  Got := DepthOf(AEngine);
  Check((Got > AWant * 0.9) and (Got < AWant * 1.1), Format('a recursion %s: %d calls deep, not %d', [AWhat, Got, AWant]));
end;

const
  RESERVE = 1024 * 1024;

var
  { what an action made there }
  MadeThere: TGocciaEngine;

procedure ReserveThere(AEngine: TGocciaEngine);
begin
  AEngine.NativeStackReserve := RESERVE;
end;

procedure MakeThere(AEngine: TGocciaEngine);
begin
  MadeThere := NewEngine;
end;

{ the shared code's limit is for the stack that this runs on }
procedure ExpectLimitHere(const AWhat: string);
var
  Limit, Here: NativeUInt;
begin
  Limit := Goccia.NativeStackBounds.NativeStackLimit;
  Here := NativeStackPosition;
  Check((Limit < Here) and (Here - Limit < OTHER_STACK), AWhat);
end;

procedure DeepThere(AEngine: TGocciaEngine);
begin
  Check(DepthOf(AEngine) > 5, 'a recursion on a stack further on');
end;

procedure CurrentThere(AEngine: TGocciaEngine);
var
  Before, After: TStackLimits;
begin
  RaiseMaxFrameCount := 16;
  AEngine.MakeCurrent;
  ExpectLimitHere('MakeCurrent set no limit for the stack that it was called on');
  Check(RaiseMaxFrameCount = 0, 'MakeCurrent left Free Pascal''s walk over the frames on');
  DoToRaw(AEngine);
  { raw values are in use }
  PushRoot(VUndefined);
  try
    AEngine.MakeCurrent;
    ExpectLimitHere('the second MakeCurrent changed the limit');
    { a use on a third stack, such as in a callback, gives this one's limits back }
    Before := StackLimitsNow;
    RunOnOther(DeepThere, AEngine);
    After := StackLimitsNow;
    Check((After.Guard.Limit = Before.Guard.Limit) and (After.Guard.Shared.Limit = Before.Guard.Shared.Limit) and
      (After.ReentryFloor = Before.ReentryFloor), 'a use on a third stack left its limits');
  finally
    PopRoots(1);
  end;
  Check(DepthOf(AEngine) > 5, 'a recursion after MakeCurrent');
end;

type
  TThere = class
    Engine: TGocciaEngine;
    procedure Act;
  end;

procedure TThere.Act;
begin
  ExpectLimitHere('Within set no limit for the stack that it was called on');
  DoToRaw(Engine);
end;

procedure WithinThere(AEngine: TGocciaEngine);
var
  There: TThere;
begin
  Refused('MakeCurrent on another stack than the call that is under way', 'Within works there', DoMakeCurrent, AEngine);
  There := TThere.Create;
  try
    There.Engine := AEngine;
    AEngine.Within(There.Act);
  finally
    There.Free;
  end;
end;

function VisitThere(AVisit: TVisit; const AText: string): string;
begin
  RunOnOther(WithinThere, AVisit.Engine);
  Result := 'back';
end;

{$IFNDEF MSWINDOWS}
procedure DoMake(AEngine: TGocciaEngine);
begin
  NewEngine.Free;
end;

procedure WithoutEndThere(AEngine: TGocciaEngine);
const
  WHY = 'PROT_NONE';
begin
  Refused('a run on a stack without a guard', WHY, DoRun, AEngine);
  Refused('a turn on a stack without a guard', WHY, DoStep, AEngine);
  { neither may leave Free Pascal's walk over the frames on: it reads past the end of this stack }
  RaiseMaxFrameCount := 16;
  Refused('MakeCurrent on a stack without a guard', WHY, DoMakeCurrent, AEngine);
  Check(RaiseMaxFrameCount = 0, 'MakeCurrent on a stack without a guard left the walk over the frames on');
  RaiseMaxFrameCount := 16;
  Refused('a new engine on a stack without a guard', WHY, DoMake, nil);
  Check(RaiseMaxFrameCount = 0, 'a new engine on a stack without a guard left the walk over the frames on');
  try
    AEngine.NativeStackReserve := RESERVE;
    raise Exception.Create('a reserve on a stack without a guard was not refused');
  except
    on E: EStackWithoutEnd do;
  end;
end;
{$ENDIF}

procedure CheckOtherStacks;
var
  A: TGocciaEngine;
  InA: TVisit;
  Bare, Kept: NativeUInt;
  Plain, Reserved: Integer;
begin
  { of a thread that never had an engine }
  ForgetNativeStack;
  Bare := Goccia.NativeStackBounds.NativeStackLimit;
  A := NewEngine;
  InA := TVisit.Create(A);
  try
    Plain := DepthOf(A);
    { a reserve that is set there holds here too, with this stack's bounds }
    A.NativeStackReserve := RESERVE;
    Kept := Goccia.NativeStackBounds.NativeStackLimit;
    Reserved := DepthOf(A);
    A.NativeStackReserve := 0;
    ExpectDepth(A, Plain, 'without the reserve');
    RunOnOther(ReserveThere, A);
    Check(Goccia.NativeStackBounds.NativeStackLimit = Kept, 'a reserve that was set on another stack');
    ExpectDepth(A, Reserved, 'with the reserve that was set on another stack');
    A.NativeStackReserve := 0;
    { the current engine there, for raw values }
    RunOnOther(CurrentThere, A);
    ExpectDepth(A, Plain, 'after MakeCurrent on another stack');
    InA.Act := VisitThere;
    Expect(A, 'host("")', 'back', 'a visit to another stack');
    ExpectDepth(A, Plain, 'after a visit to another stack');
    { an engine that was made there leaves no limits of that stack behind }
    MadeThere := nil;
    RunOnOther(MakeThere, nil);
    try
      Check(Goccia.NativeStackBounds.NativeStackLimit = Bare, 'an engine made on another stack left its limits');
      ExpectDepth(MadeThere, Plain, 'of an engine that was made on another stack');
      ExpectDepth(A, Plain, 'beside an engine that was made on another stack');
      RunOnOther(DoFree, MadeThere);
    except
      MadeThere.Free;
      raise;
    end;
    {$IFNDEF MSWINDOWS}
    RunOnOther(WithoutEndThere, A, False);
    ExpectDepth(A, Plain, 'after what a stack without a guard refused');
    RunOnOther(DoFree, A, False);
    A := nil;
    {$ENDIF}
  finally
    A.Free;
    InA.Free;
  end;
end;

{ ---- the program's globals ---- }

{$IF DEFINED(LINUX) AND DEFINED(CPU64)}
const
  { compiled code for calls, properties, instanceof, regular expressions, sorting, dates and JSON }
  WORK: UnicodeString = 'class P {} class Q extends P {} const list = Array.from({ length: 300 }, (_, i) => i % 3 ? new Q() : new P()); ' +
    'const hot = (o, k) => { let n = 0; for (let i = 0; i < k.length; i++) { const v = o[i]; if (v instanceof Q) n++; if (v instanceof P) n++; ' +
    'if (v instanceof Array) n--; } return n; }; let total = 0; for (let i = 0; i < 300; i++) total += hot(list, list); ' +
    'const words = list.map((_, i) => "w" + (i * 7919 % 300)); words.sort((a, b) => a.localeCompare(b)); ' +
    'const found = words.filter((w) => /^w[0-9]*7$/u.test(w)).length; ' +
    'const text = JSON.stringify({ words, at: new Date(0), big: 2n ** 70n + "" }); const back = JSON.parse(text); ' +
    'globalThis.last = [total, found, back.words.length, new Map(words.map((w, i) => [w, i])).size].join();';

type
  { a piece of the program's writable data, and what was in it }
  TGlobals = record
    From: PtrUInt;
    Words: TArray<PtrUInt>;
  end;
  { a program header of a 64-bit ELF file, and what dl_iterate_phdr says of a loaded one }
  TProgramHeader = record
    Kind, Flags: Cardinal;
    Offset, Address, PhysicalAddress, FileSize, MemorySize, Alignment: QWord;
  end;
  PProgramHeader = ^TProgramHeader;
  TLoadedFile = record
    Base: PtrUInt;
    Name: PAnsiChar;
    Headers: PProgramHeader;
    Count: Word;
  end;
  PLoadedFile = ^TLoadedFile;
  TLoadedFileCallback = function(AFile: PLoadedFile; ASize: SizeUInt; AData: Pointer): LongInt; cdecl;

const
  LOADED_PART = 1;
  WRITABLE_PART = 2;

var
  { a pointer that the look at the globals has to find }
  Planted: Pointer;

function dl_iterate_phdr(ACallback: TLoadedFileCallback; AData: Pointer): LongInt; cdecl; external 'c';

{ copies AFile's writable data to the array at AData when AFile holds this code, and ends the walk with 1 }
function CopyOwnData(AFile: PLoadedFile; ASize: SizeUInt; AData: Pointer): LongInt; cdecl;
var
  Globals: ^TArray<TGlobals>;
  Header: PProgramHeader;
  From, Till: PtrUInt;
  I, N: Integer;
begin
  Result := 0;
  Globals := AData;
  for I := 0 to AFile^.Count - 1 do
  begin
    Header := AFile^.Headers + I;
    if Header^.Kind <> LOADED_PART then Continue;
    From := AFile^.Base + Header^.Address;
    Till := From + Header^.MemorySize;
    if (PtrUInt(@CopyOwnData) >= From) and (PtrUInt(@CopyOwnData) < Till) then Result := 1;
    if Header^.Flags and WRITABLE_PART = 0 then Continue;
    From := Align(From, SizeOf(PtrUInt));
    N := Length(Globals^);
    SetLength(Globals^, N + 1);
    Globals^[N].From := From;
    SetLength(Globals^[N].Words, (Till - From) div SizeOf(PtrUInt));
    Move(Pointer(From)^, Globals^[N].Words[0], Length(Globals^[N].Words) * SizeOf(PtrUInt));
  end;
  if Result = 0 then Globals^ := nil;
end;

{ the program's writable data as it is now: that of the file this code came from, which is a library's when the program
  was built as one (scripts/library/program-as-library.sh). Its program headers say where the data ends: another
  library, and then memory of the engines, can lie right behind it }
function CopyGlobals: TArray<TGlobals>;
begin
  Result := nil;
  dl_iterate_phdr(@CopyOwnData, @Result);
  Check(Length(Result) > 0, 'the program''s writable data was not found');
end;

{ the process's mapping that holds AAddress }
procedure FindMapping(AAddress: Pointer; out AFrom, ATill: PtrUInt);
var
  Stream: TFileStream;
  Lines: TStringList;
  Buffer: array[0..65535] of Byte;
  Text: RawByteString;
  Line, Range: string;
  N, Dash: Integer;
begin
  Text := '';
  Stream := TFileStream.Create('/proc/self/maps', fmOpenRead or fmShareDenyNone);
  try
    repeat
      N := Stream.Read(Buffer, SizeOf(Buffer));
      SetLength(Text, Length(Text) + N);
      if N > 0 then Move(Buffer, Text[Length(Text) - N + 1], N);
    until N <= 0;
  finally
    Stream.Free;
  end;
  Lines := TStringList.Create;
  try
    Lines.Text := string(Text);
    for Line in Lines do
    begin
      Range := Copy(Line, 1, Pos(' ', Line) - 1);
      Dash := Pos('-', Range);
      AFrom := PtrUInt(StrToQWord('$' + Copy(Range, 1, Dash - 1)));
      ATill := PtrUInt(StrToQWord('$' + Copy(Range, Dash + 1, MaxInt)));
      if (PtrUInt(AAddress) >= AFrom) and (PtrUInt(AAddress) < ATill) then Exit;
    end;
  finally
    Lines.Free;
  end;
  Check(False, 'the clone''s memory is not mapped');
end;

{ how many words changed since ABefore to an address in the mapping that holds AInside, which is the memory of a clone.
  A word that did not change can look like one by chance }
function GlobalsInto(const ABefore: TArray<TGlobals>; AInside: Pointer; out AFirst: string): Integer;
var
  Globals: TGlobals;
  Lo, Hi, W: PtrUInt;
  I: Integer;
begin
  Result := 0;
  AFirst := '';
  FindMapping(AInside, Lo, Hi);
  for Globals in ABefore do
    for I := 0 to High(Globals.Words) do
    begin
      W := PPtrUInt(Globals.From)[I];
      if (W = Globals.Words[I]) or (W < Lo) or (W >= Hi) then Continue;
      Inc(Result);
      if AFirst = '' then AFirst := HexStr(PPtrUInt(Globals.From) + I);
    end;
end;

procedure CheckGlobals(ATemplate: TGocciaEngineTemplate);
var
  A, B: TGocciaEngine;
  Before: TArray<TGlobals>;
  Inside: PByte;
  Hits: Integer;
  First: string;
begin
  Before := CopyGlobals;
  A := NewEngine(ATemplate);
  B := NewEngine(ATemplate);
  try
    Check(A.Cloned and B.Cloned, 'clones for the look at the globals');
    Expect(A, WORK + ' last', '150000,30,300,300', 'the work');
    A.MakeCurrent;
    Inside := NurseryStart;
    Expect(B, WORK + ' last', '150000,30,300,300', 'the same work in the other engine');
    Expect(A, 'last', '150000,30,300,300', 'the first engine''s');
    B.MakeCurrent;
    Planted := Inside;
    Check(GlobalsInto(Before, Inside, First) >= 1, 'a planted pointer was not found');
    Planted := nil;
    Hits := GlobalsInto(Before, Inside, First);
    Check(Hits = 0, Format('%d words of the program''s globals point into the engine that was left, the first at %s', [Hits, First]));
  finally
    A.Free;
    B.Free;
  end;
end;
{$ELSE}
procedure CheckGlobals(ATemplate: TGocciaEngineTemplate);
begin
end;
{$ENDIF}

{ ---- the threadvars ---- }

{ the bytes of the threadvars marked thread-owned, by their index }
function OwnedBytes: TArray<TBytes>;
var
  List: TArray<TThreadStateVar>;
  I: Integer;
begin
  List := ThreadOwnedVars;
  SetLength(Result, Length(List));
  for I := 0 to High(List) do
  begin
    SetLength(Result[I], List[I].Size);
    Move((ThreadStateBase + List[I].Offset)^, Result[I][0], List[I].Size);
  end;
end;

{ a threadvar that is the thread's does not change with what an engine does that another one did before: one that did
  would be an engine's, and the two would share it }
procedure CheckOwned;
const
  ALIKE: UnicodeString = 'try { (function f() { return f() + 1; })(); } catch {} setTimeout(() => {}, 1); new Date().toString();';
var
  A, B: TGocciaEngine;
  Before, After: TArray<TBytes>;
  I: Integer;
  Names: string;
begin
  A := NewEngine;
  try
    Furnish(A, 1);
    Eval(A, ALIKE);
    ExpectFurnished(A, 1, 1, 'the first engine');
    Before := OwnedBytes;
    B := NewEngine;
    try
      Furnish(B, 2);
      Eval(B, ALIKE);
      ExpectFurnished(A, 1, 2, 'the first engine');
      ExpectFurnished(B, 2, 1, 'the second engine');
    finally
      B.Free;
    end;
    A.MakeCurrent;
    After := OwnedBytes;
    Names := '';
    for I := 0 to High(After) do
      if CompareByte(Before[I][0], After[I][0], Length(After[I])) <> 0 then Names := Names + ' ' + ThreadOwnedVars[I].Name;
    Check(Names = '', 'marked thread-owned, and changed by another engine:' + Names);
  finally
    A.Free;
  end;
end;

{ one line for each registered threadvar and for each part that a change of engine moves, for the comparison with the program's own list of them }
procedure ListState;
var
  V: TThreadStateVar;
  I: Integer;
begin
  for I := 0 to ThreadStateCount - 1 do
  begin
    V := ThreadStateAt(I);
    WriteLn('engine ', V.Offset, ' ', V.Size, ' ', V.Name);
  end;
  for V in ThreadContextVars do WriteLn('pre-engine ', V.Offset, ' ', V.Size, ' ', V.Name);
  for V in ThreadOwnedVars do WriteLn('thread-owned ', V.Offset, ' ', V.Size, ' ', V.Name);
  for V in ThreadScratchVars do WriteLn('thread-scratch ', V.Offset, ' ', V.Size, ' ', V.Name);
  for V in EngineSwitchRanges do WriteLn('moves ', V.Offset, ' ', V.Size, ' ');
end;

{ ---- the model ---- }

const
  { count, caught and settled are the model's; the rest checks itself }
  WALKER: UnicodeString =
    'const own = Symbol("own"); Array.prototype[own] = tag; ' +
    'class Thing { constructor(n) { this.n = n; this.text = tag + n; } get owner() { return tag; } } ' +
    'const things = []; const weak = new WeakMap(); let count = 0, caught = 0, settled = 0, walked = 0; ' +
    'const numbers = (function* () { while (true) yield walked++; })(); ' +
    'const sound = () => { let last = -1; for (const t of things) { if (!(t instanceof Thing) || t.owner !== tag || ' +
    't.text !== tag + t.n || t.n <= last || weak.get(t) !== t.n) throw new Error("unsound " + tag); last = t.n; } ' +
    'if ([][own] !== tag) throw new Error("another engine''s prototype"); }; ' +
    'const state = () => { sound(); return [tag, count, caught, settled].join(); }; ' +
    'globalThis.work = (n) => { for (let i = 0; i < n; i++) { const t = new Thing(count++); weak.set(t, t.n); things.push(t); ' +
    'if (numbers.next().value !== t.n) throw new Error("the generator"); } if (things.length > 400) things.splice(0, 200); return state(); }; ' +
    'globalThis.dive = (n) => { const before = things.at(-1), mine = tag + n; try { step(); } catch (e) { if (!(e instanceof Error)) throw e; caught++; } ' +
    'if (before && before.owner !== tag || mine !== tag + n) throw new Error("lost over a call"); return state(); }; ' +
    'globalThis.later = (n) => { (async () => { await null; for (let i = 0; i < n; i++) await new Promise((f) => setTimeout(f, 0)); settled++; })(); return state(); }; ' +
    'globalThis.state = state; 0;';

type
  TWalk = class;

  TWalker = class
  public
    Walk: TWalk;
    Engine: TGocciaEngine;
    Tag: string;
    Count, Caught, Settled, Later: Integer;
    { the calls of it that are under way, and whether the first is a run: that one ends with all the work done }
    Busy: Integer;
    InRun: Boolean;
    Held: array of TGocciaHandle;
    HeldTexts: array of string;
    function State: string;
  end;

  TWalk = class
  public
    Walkers: TFPList;
    Template: TGocciaEngineTemplate;
    { the engines at once, at most; and whether a step failed, after which nothing is as the model has it }
    Most: Integer;
    Failed: Boolean;
    Depth, Serial, Step, Deepest, Made, Freed, Runs, Thrown: Integer;
    constructor Create;
    destructor Destroy; override;
    function Pick: TWalker;
    procedure Add;
    procedure Remove(AWalker: TWalker);
    procedure Settle(AWalker: TWalker);
    procedure Call(AWalker: TWalker; const AName: UnicodeString; AArgument: Integer);
    procedure Hold(AWalker: TWalker);
    procedure Verify(AWalker: TWalker);
    procedure One;
  end;

function TWalker.State: string;
begin
  Result := Format('%s,%d,%d,%d', [Tag, Count, Caught, Settled]);
end;

{ one to three steps of the walk, inside the engine's call; then the function returns or throws }
procedure WalkStep(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var AResult: TGocciaHandle);
var
  W: TWalker;
  I: Integer;
begin
  W := TWalker(AData);
  for I := 0 to Random(3) do
    try
      W.Walk.One;
    except
      { a host's function may take what the host's own code raised in a call further in, and go on }
      on E: EHostsOwn do if Random(2) = 0 then raise;
    end;
  case Random(12) of
    0, 1:
      begin
        Inc(W.Caught);
        Inc(W.Walk.Thrown);
        AValues.ThrowError('TypeError', 'the walk''s');
      end;
    2:
      begin
        Inc(W.Walk.Thrown);
        raise EHostsOwn.Create('the walk''s own');
      end;
  end;
end;

constructor TWalk.Create;
var
  Settings: TGocciaHostSettings;
begin
  inherited Create;
  Walkers := TFPList.Create;
  Settings := DefaultHostSettings;
  Settings.Profile := TestProfile;
  Template := TGocciaEngineTemplate.Create(Settings);
end;

destructor TWalk.Destroy;
begin
  if not Failed then
    while Walkers.Count > 0 do Remove(TWalker(Walkers[Random(Walkers.Count)]));
  Walkers.Free;
  Template.Free;
  inherited Destroy;
end;

function TWalk.Pick: TWalker;
begin
  Result := TWalker(Walkers[Random(Walkers.Count)]);
end;

procedure TWalk.Add;
var
  W: TWalker;
  F: TGocciaHandle;
  V: IGocciaValues;
begin
  W := TWalker.Create;
  W.Walk := Self;
  Inc(Serial);
  W.Tag := 't' + IntToStr(Serial);
  if Random(2) = 0 then W.Engine := NewEngine(Template) else W.Engine := NewEngine;
  Inc(Made);
  V := W.Engine.Values;
  F := V.NewFunction('step', 0, WalkStep, W);
  V.DefineGlobal('step', F);
  V.Release(F);
  F := V.NewString(UnicodeString(W.Tag));
  V.DefineGlobal('tag', F);
  V.Release(F);
  Eval(W.Engine, WALKER);
  Walkers.Add(W);
end;

procedure TWalk.Remove(AWalker: TWalker);
var
  Refusal: string;
begin
  if AWalker.Busy > 0 then
  begin
    Refusal := '';
    try
      AWalker.Engine.Free;
    except
      on E: Exception do Refusal := E.Message;
    end;
    Check(Refusal <> '', 'an engine in use was freed');
    Exit;
  end;
  Verify(AWalker);
  AWalker.Engine.Free;
  Walkers.Remove(AWalker);
  AWalker.Free;
  Inc(Freed);
end;

{ the work that Later left, all of it }
procedure TWalk.Settle(AWalker: TWalker);
var
  R: TGocciaRunResult;
begin
  if AWalker.Busy > 0 then
  begin
    R := AWalker.Engine.RunPending(0);
    Check(not R.Ok, 'a turn of an engine in use');
    Exit;
  end;
  Finish(AWalker.Engine);
  Inc(AWalker.Settled, AWalker.Later);
  AWalker.Later := 0;
end;

{ a call of one of the engine's functions, through its values or as a run }
procedure TWalk.Call(AWalker: TWalker; const AName: UnicodeString; AArgument: Integer);
var
  V: IGocciaValues;
  S: TGocciaHandleScope;
  Got: string;
begin
  Inc(Runs);
  Inc(AWalker.Busy);
  Inc(Depth);
  if Depth > Deepest then Deepest := Depth;
  try
    { a run would bring the work that is left to its end, so it is for an engine without any }
    if (AWalker.Busy = 1) and (AWalker.Later = 0) and (Random(2) = 0) then
    begin
      AWalker.InRun := True;
      try
        Got := Eval(AWalker.Engine, AName + '(' + UnicodeString(IntToStr(AArgument)) + ')');
      finally
        AWalker.InRun := False;
      end;
    end
    else
    begin
      V := AWalker.Engine.Values;
      S := V.OpenScope;
      try
        Got := string(V.ToText(V.Call(V.GetProperty(V.GlobalObject, AName), V.Undefined, [V.NewNumber(AArgument)])));
      finally
        V.CloseScope(S);
      end;
    end;
  finally
    Dec(AWalker.Busy);
    Dec(Depth);
  end;
  Check(Got = AWalker.State, Format('step %d: %s(%d) gave %s, not %s', [Step, string(AName), AArgument, Got, AWalker.State]));
end;

procedure TWalk.Hold(AWalker: TWalker);
var
  N, I: Integer;
  V: IGocciaValues;
begin
  V := AWalker.Engine.Values;
  N := Length(AWalker.Held);
  if (N > 0) and (Random(3) = 0) then
  begin
    I := Random(N);
    V.Release(AWalker.Held[I]);
    AWalker.Held[I] := AWalker.Held[N - 1];
    AWalker.HeldTexts[I] := AWalker.HeldTexts[N - 1];
    SetLength(AWalker.Held, N - 1);
    SetLength(AWalker.HeldTexts, N - 1);
    Exit;
  end;
  if N >= 40 then Exit;
  SetLength(AWalker.Held, N + 1);
  SetLength(AWalker.HeldTexts, N + 1);
  AWalker.HeldTexts[N] := Format('{"tag":"%s","held":[%d]}', [AWalker.Tag, Random(100000)]);
  AWalker.Held[N] := V.ParseJSON(UnicodeString(AWalker.HeldTexts[N]));
  { past the scope of the function that this may be in }
  if AWalker.Busy > 0 then V.Retain(AWalker.Held[N]);
end;

procedure TWalk.Verify(AWalker: TWalker);
var
  I: Integer;
  V: IGocciaValues;
  S: TGocciaHandleScope;
  Got: string;
begin
  V := AWalker.Engine.Values;
  S := V.OpenScope;
  try
    Got := string(V.ToText(V.Call(V.GetProperty(V.GlobalObject, 'state'), V.Undefined, [])));
  finally
    V.CloseScope(S);
  end;
  Check(Got = AWalker.State, Format('step %d: the engine is at %s, not %s', [Step, Got, AWalker.State]));
  for I := 0 to High(AWalker.Held) do
    Check(string(V.ToJSON(AWalker.Held[I])) = AWalker.HeldTexts[I], Format('step %d: a handle of %s', [Step, AWalker.Tag]));
end;

procedure TWalk.One;
var
  W: TWalker;
  N: Integer;
begin
  Inc(Step);
  if Walkers.Count = 0 then
  begin
    Add;
    Exit;
  end;
  W := Pick;
  case Random(20) of
    0: if Walkers.Count < Most then Add;
    1: Remove(W);
    2..6:
      begin
        N := Random(60);
        Inc(W.Count, N);
        Call(W, 'work', N);
      end;
    7..12: if Depth < WALK_DEPTH then Call(W, 'dive', Random(1000));
    13:
      if not W.InRun then
      begin
        Inc(W.Later);
        { the callbacks that are ready run as the outermost call of an engine returns; the timers wait for Settle }
        Call(W, 'later', 1 + Random(3));
      end;
    14: Settle(W);
    15, 16: Hold(W);
    17:
      if W.Busy = 0 then
      begin
        if Depth > 0 then
        begin
          Refused('MakeCurrent inside a call', 'inside a call', DoMakeCurrent, W.Engine);
          Exit;
        end;
        W.Engine.MakeCurrent;
        CollectMinor;
        { (which has to be right after a minor one) }
        if Random(3) = 0 then CollectMajor;
      end;
    { whichever is current, which a call may be under way in }
    18: if CurrentEngine <> nil then CollectMinor;
    19: Verify(W);
  end;
end;

{ ASteps steps from ASeed, an exception of the host's own caught out here as a host would }
procedure CheckWalk(ASeed, ASteps: Integer; AMost: Integer = WALK_ENGINES);
var
  Walk: TWalk;
  I: Integer;
begin
  RandSeed := ASeed;
  Walk := TWalk.Create;
  Walk.Most := AMost;
  try
    try
      while Walk.Step < ASteps do
      begin
        try
          Walk.One;
        except
          on E: EHostsOwn do ;
        end;
        if (Walk.Depth <> 0) then raise Exception.Create('the walk''s depth');
        for I := 0 to Walk.Walkers.Count - 1 do Check(TWalker(Walk.Walkers[I]).Busy = 0, 'an engine still counts a call');
        Check(EnginesOnThread = Walk.Walkers.Count, 'the thread''s engines in the walk');
        { from another one each time, so that each is current in turn when the next step begins }
        for I := 1 to Walk.Walkers.Count do Walk.Verify(TWalker(Walk.Walkers[(Walk.Step + I) mod Walk.Walkers.Count]));
      end;
    except
      on E: Exception do
      begin
        Walk.Failed := True;
        raise Exception.Create(Format('seed %d, step %d: %s: %s', [ASeed, Walk.Step, E.ClassName, E.Message]));
      end;
    end;
    WriteLn(Format('walk %d: %d steps, %d engines made and %d freed, %d calls, %d deep, %d throws', [ASeed, Walk.Step, Walk.Made,
      Walk.Freed, Walk.Runs, Walk.Deepest, Walk.Thrown]));
    Check((Walk.Made > 5) and (Walk.Deepest > 3) and (Walk.Thrown > 10), 'the walk reached little');
  finally
    Walk.Free;
  end;
  Check(EnginesOnThread = 0, 'the thread''s engines after the walk');
end;

{ ---- memory ---- }

{ what groups of engines took goes back, whatever the order: the program's memory is the same after ten groups as after
  two }
procedure CheckMemory;
var
  Before: PtrUInt;
  Round: Integer;

  procedure Group;
  var
    Engines: array[0..2] of TGocciaEngine;
    InFirst: TVisit;
    I: Integer;
  begin
    for I := 0 to 2 do
    begin
      Engines[I] := NewEngine;
      Furnish(Engines[I], I);
    end;
    InFirst := TVisit.Create(Engines[0], Engines[1]);
    InFirst.Act := RunOther;
    Expect(Engines[0], 'host("next()")', '101', 'the group''s call');
    for I := 0 to 2 do Engines[(Round + I) mod 3].Free;
    InFirst.Free;
  end;

begin
  for Round := 0 to 1 do Group;
  Before := GetFPCHeapStatus.CurrHeapUsed;
  for Round := 2 to 10 do Group;
  Check(GetFPCHeapStatus.CurrHeapUsed <= Before + 64 * 1024, Format('the program''s memory grew by %d bytes in nine groups',
    [Int64(GetFPCHeapStatus.CurrHeapUsed) - Int64(Before)]));
end;

{ ---- costs ---- }

{ how many bytes of the engine's registered threadvars are zero now: what looking for clean ranges could leave out }
function ZeroBytes: Integer;
var
  I, J: Integer;
begin
  Result := 0;
  for I := 0 to ThreadStateCount - 1 do
    for J := 0 to ThreadStateAt(I).Size - 1 do
      if (ThreadStateBase + ThreadStateAt(I).Offset + J)^ = 0 then Inc(Result);
end;

function MovedBytes: Integer;
var
  V: TThreadStateVar;
begin
  Result := 0;
  for V in EngineSwitchRanges do Inc(Result, V.Size);
end;

procedure MeasureChanges;
const
  COUNT = 20000;
  CALLS = 200000;
var
  A, B: TGocciaEngine;
  I: Integer;
  Began: Int64;
  F, G: TGocciaHandle;

  function Take(AEngine: TGocciaEngine): TGocciaHandle;
  begin
    AEngine.ResultForm := grfValue;
    Result := AEngine.Run('/f.js', '(n) => n').Value;
  end;

  procedure CallIt(AEngine: TGocciaEngine; const AFunction: TGocciaHandle);
  var
    V: IGocciaValues;
    N: TGocciaHandle;
  begin
    V := AEngine.Values;
    N := V.NewNumber(1);
    V.Release(V.Call(AFunction, N, [N]));
    V.Release(N);
  end;

begin
  A := NewEngine;
  B := nil;
  try
    F := Take(A);
    Began := GetNanoseconds;
    for I := 1 to CALLS do CallIt(A, F);
    WriteLn('a call, the thread''s only engine       ', (GetNanoseconds - Began) / CALLS:0:1, ' ns');
    B := NewEngine;
    G := Take(B);
    Began := GetNanoseconds;
    for I := 1 to CALLS do CallIt(B, G);
    WriteLn('a call, the current one of two         ', (GetNanoseconds - Began) / CALLS:0:1, ' ns');
    Began := GetNanoseconds;
    for I := 1 to COUNT do
    begin
      A.MakeCurrent;
      B.MakeCurrent;
    end;
    WriteLn('a change of engine                     ', (GetNanoseconds - Began) / COUNT / 2:0:1, ' ns');
    { NewNumber, Call and Release: the first of them changes the engine }
    Began := GetNanoseconds;
    for I := 1 to COUNT do
    begin
      CallIt(A, F);
      CallIt(B, G);
    end;
    WriteLn('a call, two engines in turn            ', (GetNanoseconds - Began) / COUNT / 2:0:1, ' ns');
    WriteLn('bytes that a change saves and loads    ', MovedBytes, ' in ', Length(EngineSwitchRanges), ' parts');
    WriteLn('of them zero for the current engine    ', ZeroBytes);
  finally
    A.Free;
    B.Free;
  end;
end;

{ ---- all of it ---- }

procedure CheckAll(AWhole: Boolean; ASeed: Integer);
var
  Settings: TGocciaHostSettings;
  Template: TGocciaEngineTemplate;
  I: Integer;
begin
  if AWhole then
  begin
    CheckOrders;
    CheckCalls;
    CheckRefusalRows;
    CheckRefusals;
    CheckWaiting;
    CheckLateModules;
    CheckNativeCallbacks;
    CheckSandboxes;
    {$IF DEFINED(LINUX) AND DEFINED(CPU64)}
    CheckStarved;
    CheckFetches;
    {$ENDIF}
    Settings := DefaultHostSettings;
    Settings.Profile := TestProfile;
    Template := TGocciaEngineTemplate.Create(Settings);
    try
      {$IF (DEFINED(LINUX) OR DEFINED(DARWIN)) AND DEFINED(CPU64)}
      Check(Template.Available, 'no image for the template: ' + string(Template.Reason));
      {$ENDIF}
      CheckReserves;
      CheckOtherStacks;
      CheckLimits(nil);
      CheckLimits(Template);
      CheckGlobals(Template);
    finally
      Template.Free;
    end;
    CheckOwned;
    CheckMemory;
    for I := 0 to 2 do CheckWalk(ASeed + I, WALK_STEPS);
  end
  else
    CheckWalk(ASeed, WALK_STEPS div 6, StrToIntDef(ParamStr(3), WALK_ENGINES));
end;

begin
  try
    if GetEnvironmentVariable('GCSTRESS') = '1' then GCStress := True;
    if ParamStr(1) = 'state' then ListState
    else if ParamStr(1) = 'cost' then MeasureChanges
    else if ParamStr(1) = 'walk' then CheckAll(False, StrToIntDef(ParamStr(2), 1))
    else CheckAll(True, StrToIntDef(ParamStr(1), 1));
    if (ParamStr(1) <> 'state') and (ParamStr(1) <> 'cost') then WriteLn('Several engines: passed');
  except
    on E: Exception do
    begin
      WriteLn(StdErr, 'Several engines: FAILED: ', E.ClassName, ': ', E.Message);
      Halt(1);
    end;
  end;
end.
