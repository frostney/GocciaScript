program StartUpChargeTest;

{ What an engine charges against its memory limit before a script runs has a bound (#2751). The charge is old space
  plus the native bytes of the engine's atoms and shapes (HeapChargedExternalBytes), after PrepareHost and one major
  collection. No script runs under a smaller --max-memory, and each engine of a process pays it. Measured: an engine
  with the default settings, one with GocciaRunner's (no timers) and a bare one, each built and cloned from an engine
  image (ADR 0274), and one with nothing deferred, which holds what a script's first use of Temporal, Intl and the
  web platform adds. The bounds are about 5 % above the charge when they were set. Raise one only for something every
  engine needs, and say in the pull request what it is; lower it when a change makes the charge smaller.

  The second part holds the shapes the set-up grows in place (Goccia.Core ShapesOwnBegin). Once the set-up is over,
  each built-in has an ordinary shape: an add, a delete or an attribute change by a script gives it another one, so
  no cache goes on with a property the change hid. The same after a deferred build and in a second realm.
  Prints each charge and "Start-up charge: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.LazySetup,
  Goccia.VM;

const
  {$IFDEF CPU64}
  BOUND_DEFAULT = 770000;
  BOUND_RUNNER = 762000;
  BOUND_BARE = 517000;
  BOUND_EAGER = 1520000;
  {$ELSE}
  BOUND_DEFAULT = 636000;
  BOUND_RUNNER = 629000;
  BOUND_BARE = 418000;
  BOUND_EAGER = 1275000;
  {$ENDIF}

var
  Failed: Boolean;

procedure Fail(const AMessage: UnicodeString);
begin
  WriteLn('FAIL ', AMessage);
  Failed := True;
end;

procedure CheckCharge(const AWhat: UnicodeString; AEngine: TGocciaEngine; ABound: Int64);
var
  Err: UnicodeString;
  Charge: Int64;
begin
  if not AEngine.PrepareHost(Err) then
  begin
    Fail(AWhat + ': ' + Err);
    Exit;
  end;
  CollectMinor;
  CollectMajor;
  Charge := GCOldBytes + HeapChargedExternalBytes;
  WriteLn(AWhat, ': ', Charge, ' bytes (', GCOldBytes, ' of old space, ', HeapChargedExternalBytes,
    ' native), at most ', ABound);
  if Charge > ABound then
    Fail(AWhat + Format(': the start-up charge is %d bytes, over its bound of %d', [Charge, ABound]));
end;

procedure CheckBuilt(const AWhat: UnicodeString; ATimers, ABare: Boolean; ABound: Int64);
var
  E: TGocciaEngine;
begin
  E := TGocciaEngine.Create;
  try
    E.ExposeTimers := ATimers;
    E.Bare := ABare;
    CheckCharge(AWhat + ', built', E, ABound);
  finally
    E.Free;
  end;
end;

procedure CheckCloned(const AWhat: UnicodeString; ATimers, ABare: Boolean; ABound: Int64);
{$IF DEFINED(CPU64) AND (DEFINED(LINUX) OR DEFINED(DARWIN))}
var
  S: TGocciaHostSettings;
  T: TGocciaEngineTemplate;
  E: TGocciaEngine;
begin
  S := DefaultHostSettings;
  S.ExposeTimers := ATimers;
  S.Bare := ABare;
  T := TGocciaEngineTemplate.Create(S);
  try
    if not T.Available then Fail(AWhat + ': no image: ' + T.Reason);
    E := T.NewEngine;
    try
      CheckCharge(AWhat + ', cloned', E, ABound);
      if not E.Cloned then Fail(AWhat + ': the engine was built, not cloned');
    finally
      E.Free;
    end;
  finally
    T.Free;
  end;
end;
{$ELSE}
begin
  { no engine image on this platform: every engine is built }
end;
{$ENDIF}

procedure CheckEager;
var
  E: TGocciaEngine;
begin
  SetLazySetup(False);
  try
    E := TGocciaEngine.Create;
    try
      CheckCharge('default, nothing deferred', E, BOUND_EAGER);
    finally
      E.Free;
    end;
  finally
    SetLazySetup(True);
  end;
end;

procedure CheckOrdinary(const AWhat: UnicodeString; AValue: TValue);
var
  S: PShape;
begin
  if not IsObject(AValue) then
  begin
    Fail(AWhat + ' is no object');
    Exit;
  end;
  S := ObjOf(AValue)^.Shape;
  if S^.Growing or S^.IsDict then Fail(AWhat + ' still has a shape of the set-up');
end;

procedure CheckPrototypes(const AWhere: UnicodeString);
begin
  CheckOrdinary(AWhere + ': Object.prototype', ObjectProto);
  CheckOrdinary(AWhere + ': Function.prototype', FunctionProto);
  CheckOrdinary(AWhere + ': Array.prototype', ArrayProto);
  CheckOrdinary(AWhere + ': String.prototype', StringProto);
  CheckOrdinary(AWhere + ': Map.prototype', MapProto);
  CheckOrdinary(AWhere + ': Set.prototype', SetProtoObj);
  CheckOrdinary(AWhere + ': Generator.prototype', GeneratorProto);
end;

const
  { each call site below is warm (its cache holds a hit or a miss through the built-in) when the built-in changes }
  CHANGES =
    'function check(G, where) {' + LineEnding +
    '  const fail = (what) => { throw new Error(where + ": " + what); };' + LineEnding +
    '  const A = G.Array.prototype, a = new G.Array(3, 4);' + LineEnding +
    '  const extra = (o) => o.extra, at = (o) => o.at, lift = (o) => o.toString;' + LineEnding +
    '  for (let i = 0; i < 50; i++) if (extra(a) !== undefined || at(a) !== A.at) fail("before");' + LineEnding +
    '  const keys = G.Object.getOwnPropertyNames(A), first = A.at, lifted = a.toString;' + LineEnding +
    '  A.extra = 1;' + LineEnding +
    '  if (extra(a) !== 1) fail("an added property is not seen");' + LineEnding +
    '  if (G.Object.getOwnPropertyNames(A).join() !== keys.concat("extra").join()) fail("order after an add");' + LineEnding +
    '  delete A.extra;' + LineEnding +
    '  if (extra(a) !== undefined) fail("a deleted property is seen");' + LineEnding +
    '  delete A.at;' + LineEnding +
    '  if (at(a) !== undefined) fail("a deleted method is seen");' + LineEnding +
    '  if (G.Object.getOwnPropertyNames(A).join() !== keys.filter((k) => k !== "at").join()) fail("order after a delete");' + LineEnding +
    '  G.Object.defineProperty(A, "at", { get() { return 7; }, configurable: true });' + LineEnding +
    '  if (at(a) !== 7) fail("an accessor put in place is not run");' + LineEnding +
    '  G.Object.defineProperty(A, "at", { value: first, writable: true, enumerable: false, configurable: true });' + LineEnding +
    '  if (at(a) !== first) fail("a method put back is not seen");' + LineEnding +
    '  for (let i = 0; i < 50; i++) lift(a);' + LineEnding +
    '  delete A.toString;' + LineEnding +
    '  if (lift(a) === lifted || lift(a) !== G.Object.prototype.toString) fail("the method below is not seen");' + LineEnding +
    '  A.toString = lifted;' + LineEnding +
    '  const M = G.Math, floor = (m) => m.floor;' + LineEnding +
    '  for (let i = 0; i < 50; i++) floor(M);' + LineEnding +
    '  G.Object.defineProperty(M, "floor", { writable: false });' + LineEnding +
    '  try { (() => { "use strict"; M.floor = 1; })(); fail("a read-only method was written"); }' + LineEnding +
    '  catch (e) { if (!(e.name === "TypeError")) throw e; }' + LineEnding +
    '  if (floor(M)(1.5) !== 1) fail("Math.floor");' + LineEnding +
    '  G.Object.freeze(M);' + LineEnding +
    '  try { (() => { "use strict"; M.more = 1; })(); fail("a frozen object was extended"); }' + LineEnding +
    '  catch (e) { if (!(e.name === "TypeError")) throw e; }' + LineEnding +
    '  if (M.more !== undefined) fail("a frozen object has a new property");' + LineEnding +
    '  const names = G.Object.getOwnPropertyNames(G.Map.prototype).join(), get = (m) => m.get;' + LineEnding +
    '  const m = new G.Map([[1, 2]]);' + LineEnding +
    '  for (let i = 0; i < 50; i++) if (m.nothing !== undefined || get(m).call(m, 1) !== 2) fail("Map");' + LineEnding +
    '  G.Object.setPrototypeOf(G.Map.prototype, { nothing: 5 });' + LineEnding +
    '  if (m.nothing !== 5 || get(m).call(m, 1) !== 2) fail("Map.prototype with another prototype");' + LineEnding +
    '  if (G.Object.getOwnPropertyNames(G.Map.prototype).join() !== names) fail("order under another prototype");' + LineEnding +
    '}' + LineEnding;

  { objects with more than four properties that three deferred builds make, for CheckMade }
  MADE: array[0..5] of UnicodeString = ('Temporal', 'Temporal.PlainDate.prototype', 'Temporal.Duration.prototype',
    'Intl', 'Intl.Locale.prototype', 'Headers.prototype');

  DEFERRED =
    'const d = Temporal.PlainDate.from("2020-01-31"), P = Temporal.PlainDate.prototype;' + LineEnding +
    'const day = (o) => o.day, none = (o) => o.none;' + LineEnding +
    'for (let i = 0; i < 50; i++) if (day(d) !== 31 || none(d) !== undefined) throw new Error("PlainDate");' + LineEnding +
    'P.none = 1;' + LineEnding +
    'if (none(d) !== 1) throw new Error("an added property is not seen");' + LineEnding +
    'delete P.none;' + LineEnding +
    'if (none(d) !== undefined) throw new Error("a deleted property is seen");' + LineEnding +
    'delete P.day;' + LineEnding +
    'if (day(d) !== undefined) throw new Error("a deleted getter is seen");' + LineEnding +
    'if (new Intl.Locale("en-US").region !== "US") throw new Error("Intl");' + LineEnding +
    'if (new Headers({ a: "b" }).get("a") !== "b") throw new Error("Headers");' + LineEnding;

procedure CheckRun(AEngine: TGocciaEngine; const AWhat, ASource: UnicodeString);
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/' + AWhat + '.js', ASource);
  if not R.Ok then Fail(AWhat + ': ' + R.ErrorMessage);
end;

{ the first script of the engine has the deferred builds run and names what they made; nothing changes it yet }
procedure CheckMade(AEngine: TGocciaEngine; const AWhat: UnicodeString);
var
  I: Integer;
  Source: UnicodeString;
  V: TValue;
begin
  Source := '';
  for I := 0 to High(MADE) do
    Source := Source + 'globalThis.made' + UnicodeString(IntToStr(I)) + ' = ' + MADE[I] + ';' + LineEnding;
  CheckRun(AEngine, 'made', Source);
  for I := 0 to High(MADE) do
  begin
    if not GetV(GlobalObj, AtomOf('made' + UnicodeString(IntToStr(I))), V) or not IsObject(V) then
      Fail(AWhat + ': no ' + MADE[I])
    else if ObjOf(V)^.Shape^.Count <= 4 then
      Fail(AWhat + ': ' + MADE[I] + ' has too few properties to check')
    else
      CheckOrdinary(AWhat + ': ' + MADE[I], V);
  end;
end;

procedure CheckShapes(AEngine: TGocciaEngine; const AWhat: UnicodeString);
var
  Err: UnicodeString;
begin
  if not AEngine.PrepareHost(Err) then
  begin
    Fail(AWhat + ': ' + Err);
    Exit;
  end;
  CheckPrototypes(AWhat);
  CheckMade(AEngine, AWhat);
  CheckRun(AEngine, 'deferred', DEFERRED);
  CheckPrototypes(AWhat + ' after deferred builds');
  CheckRun(AEngine, 'realm', CHANGES + 'check(globalThis, "this realm");');
  CheckRun(AEngine, 'second-realm', 'if (new ShadowRealm().evaluate(' + LineEnding +
    '  "Array.prototype.x = 1; delete Array.prototype.at; Object.freeze(Math); " +' + LineEnding +
    '  "[1].x + (typeof [].at) + Object.isFrozen(Math) + Object.getOwnPropertyNames(Map.prototype).length") !==' + LineEnding +
    '  "1undefinedtrue" + Object.getOwnPropertyNames(Map.prototype).length) throw new Error("second realm");');
end;

procedure CheckBuiltShapes;
var
  S: TGocciaHostSettings;
  T: TGocciaEngineTemplate;
  E: TGocciaEngine;
  P: TLangProfile;
begin
  P := RecommendedProfile;
  P.Restricted := False;
  P.ShadowRealm := True;
  E := TGocciaEngine.Create;
  try
    E.Profile := P;
    CheckShapes(E, 'built');
  finally
    E.Free;
  end;
  S := DefaultHostSettings;
  S.Profile := P;
  T := TGocciaEngineTemplate.Create(S);
  try
    E := T.NewEngine;
    try
      CheckShapes(E, 'cloned');
    finally
      E.Free;
    end;
  finally
    T.Free;
  end;
end;

begin
  { whatever GOCCIA_LAZY_SETUP says: CheckEager turns the deferred set-up off itself }
  SetLazySetup(True);
  CheckBuilt('default', True, False, BOUND_DEFAULT);
  CheckCloned('default', True, False, BOUND_DEFAULT);
  CheckBuilt('GocciaRunner', False, False, BOUND_RUNNER);
  CheckCloned('GocciaRunner', False, False, BOUND_RUNNER);
  CheckBuilt('bare', True, True, BOUND_BARE);
  CheckCloned('bare', True, True, BOUND_BARE);
  CheckEager;
  CheckBuiltShapes;
  if Failed then Halt(1);
  WriteLn('Start-up charge: passed');
end.
