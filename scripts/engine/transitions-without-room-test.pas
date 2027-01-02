program TransitionsWithoutRoomTest;

{ A shape that has no room to record one more transition (#4161).

  Many objects that each start with a name of their own fill the list of the transitions that lead out of the shape
  they start with, or the hash that finds one in it. While the memory limit leaves no room for a larger one, an object
  that needs a new transition gets a dictionary, a shape of its own. Shown here, for a full list with plain objects,
  arrays and regular expressions, and for a full hash:
  - the same few names on object after object stay within the limit for as long as the script lets the objects go, and
    leave no shape behind;
  - what the engine keeps of the shapes it makes itself is none of those: a property that an arguments object or a match
    gets is not on the next one, and a regular expression's own exec is called;
  - once there is room, the next object records its transition, and a second one with that name shares its shape.

  Prints "Transitions without room: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

const
  LIMIT = 64 * 1024 * 1024;
  { the list of transitions is full at this many: the larger one takes 16,384 entries of 24 bytes more }
  FULL_LIST = 16382;
  { the hash is full at this many, when the list is not: the larger one takes 49,152 entries of 4 bytes more }
  FULL_HASH = 8192;
  { less than both, and more than what the script's objects need }
  ROOM = 190000;

{ one more transition of the shape of Args[1] makes the list grow, or the hash if Args[2] is true, and only that }
function Full(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: PShape; List, Hash: Boolean;
begin
  S := ObjOf(Args[1])^.Shape;
  List := S^.EdgeCount = Length(S^.Edges);
  Hash := (S^.EdgeCount + 1) * 2 > Length(S^.EdgeHash);
  if Args[2] = VTrue then Res := MkBool((S^.EdgeCount >= FULL_HASH) and Hash and not List)
  else Res := MkBool((S^.EdgeCount >= FULL_LIST) and List and not Hash);
  Result := True;
end;

function Transitions(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkInt(ObjOf(Args[1])^.Shape^.EdgeCount);
  Result := True;
end;

{ whether there is room for ROOM bytes once the heap was collected }
function HasRoom(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  CollectMinor;
  CollectMajor;
  Res := MkBool(HeapCeiling - HeapUsedBytes - HeapChargedExternalBytes >= ROOM);
  Result := True;
end;

function SameShape(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkBool(ObjOf(Args[1])^.Shape = ObjOf(Args[2])^.Shape);
  Result := True;
end;

{ the bytes charged outside the heap's cells, the shapes' among them, once the heap was collected }
function Charged(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  CollectMinor;
  CollectMajor;
  Res := MkInt(HeapChargedExternalBytes);
  Result := True;
end;

const
  SOURCE: UnicodeString =
    'const check = (ok, what) => { if (!ok) throw new Error(what); };' +
    'const base = {};' +
    'const kinds = [' +
    '  { name: "plain object", make: () => ({}) },' +
    '  { name: "array", make: () => [] },' +
    '  { name: "regular expression", make: () => Object.setPrototypeOf({}, RegExp.prototype) },' +
    { the shape an arguments object has before its callee }
    '  { name: "object with a hidden iterator", make: () => Object.defineProperty({}, Symbol.iterator,' +
    '    { value: undefined, writable: true, configurable: true }) },' +
    '  { name: "object whose shape has a full hash", hash: true, make: () => Object.create(base) }];' +
    'let n = 0;' +
    'for (const { make, hash } of kinds) { const first = make(); while (!full(first, hash === true)) make()["k" + n++] = 1; }' +
    'const names = ["a1", "a2", "a3", "a4", "a5"];' +
    { the names exist, and what the loops below compile to, before the room is measured }
    'const held = [];' +
    'while (hasRoom()) for (let i = 0; i < 10; i++) held.push(new Array(400).fill(0));' +
    'for (const { name, make } of kinds) {' +
    '  const first = make(), before = transitions(first);' +
    '  const one = make(), two = make(); one.b1 = 1; two.b1 = 2;' +
    '  check(transitions(first) === before, name + ": a transition was recorded without room");' +
    '  check(!sameShape(one, two), name + ": two objects share a dictionary");' +
    '  one.b2 = 3; check(one.b1 === 1 && two.b1 === 2 && !("b2" in two), name + ": a property is wrong");' +
    '  const charged0 = charged();' +
    '  for (let i = 0; i < 20000; i++) {' +
    '    const o = make(), k = names[i % 5]; o[k] = i; if (o[k] !== i) throw new Error(name + ": lost " + k);' +
    '  }' +
    '  const more = charged() - charged0;' +
    '  check(more < 20000, name + ": " + more + " bytes stay charged for objects that are gone");' +
    '}' +
    'const alone = (what, one, two) => { one.extra = 1; check(!("extra" in two), what + " shares its shape"); };' +
    'function sloppy() { return arguments; }' +
    'function strict() { "use strict"; return arguments; }' +
    'for (const f of [sloppy, strict]) {' +
    '  const one = f(1, 2), two = f(3); alone("an arguments object", one, two);' +
    '  check(one.length === 2 && two.length === 1 && two[0] === 3 && [...one].join() === "1,2", "arguments are wrong");' +
    '}' +
    'const match = () => /(b)c/.exec("abc"); const m1 = match(), m2 = match(); alone("a match", m1, m2);' +
    'check(m2.index === 1 && m2.input === "abc" && m2[1] === "b", "a match is wrong");' +
    'const r1 = new RegExp("a", "g"), r2 = new RegExp("a", "g"); alone("a regular expression", r1, r2);' +
    'r1.test("aa"); check(r1.lastIndex === 1 && r2.lastIndex === 0, "lastIndex is wrong");' +
    'r2.exec = () => null; check(r2.test("a") === false, "a regular expression''s own exec was not called");' +
    'held.length = 0; hasRoom();' +
    'for (const { name, make } of kinds) {' +
    '  const first = make(), before = transitions(first);' +
    '  const one = make(), two = make(); one.c1 = 1; two.c1 = 2;' +
    '  check(transitions(first) === before + 1, name + ": no transition was recorded although there is room");' +
    '  check(sameShape(one, two), name + ": two objects with one name share no shape although there is room");' +
    '}' +
    'const a1 = sloppy(1), a2 = sloppy(2); check(sameShape(a1, a2), "arguments objects share no shape although there is room");' +
    '"passed";';

var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
  ErrorText: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    { (not restricted: for, while, function and arguments) }
    Engine.Profile := Default(TLangProfile);
    Engine.SourceKind := gskScript;
    Engine.ResultForm := grfString;
    Engine.MaxMemory := LIMIT;
    if not Engine.PrepareHost(ErrorText) then
    begin
      WriteLn(ErrOutput, 'no host: ', ErrorText);
      Halt(1);
    end;
    DefineNative(GlobalObj, 'full', @Full, 2);
    DefineNative(GlobalObj, 'transitions', @Transitions, 1);
    DefineNative(GlobalObj, 'hasRoom', @HasRoom, 0);
    DefineNative(GlobalObj, 'sameShape', @SameShape, 2);
    DefineNative(GlobalObj, 'charged', @Charged, 0);
    R := Engine.Run('/transitions-without-room.js', SOURCE);
    if not R.Ok or (R.ResultText <> 'passed') then
    begin
      WriteLn(ErrOutput, 'FAIL ', R.ResultText, R.ErrorMessage);
      Halt(1);
    end;
  finally
    Engine.Free;
  end;
  WriteLn('Transitions without room: passed');
end.
