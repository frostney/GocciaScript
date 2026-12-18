program LazyHoldTest;

{ An embedder's hold on a global as the engine's set-up left it (Goccia.LazySetup's LazyHold and LazyHeld, ADR 0273).
  Before any script runs, the host holds Blob and DOMException, which the web platform defines on their first use
  (ADR 0269), Uint8Array, which the engine defines at its set-up, and a name no global has. With deferred set-up the
  holds build nothing: Blob's and DOMException's placeholders are still there after them, and after a script that
  uses neither. A script then assigns its own Blob, deletes DOMException and defines its own in its place, and
  redefines Uint8Array; the held values are still the realm's own (a Blob of the held constructor has its size and
  survives structuredClone, a DOMException its code), and the script's own values and descriptors stay as it made
  them, after the hold built the groups too. With the engine set up eagerly (SetLazySetup(False)) the held values are
  the globals the host read before the script. A collection between the hold and its value changes nothing, nor does a
  minor collection at every allocation (GCStress); a deferred property held twice is one hold, and a script's own
  first use of a held global gives the hold the same value. A native that takes a held value at its first need, in the
  middle of a counted run, gets the realm's own value and charges the run nothing for the build: the run counts the
  instructions a run whose hold was taken before it counts. An earlier engine's hold is refused by the next engine on
  the thread, whether that engine has holds of its own or not. Prints "Lazy holds: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.LazySetup,
  Goccia.VM;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function NewEngine: TGocciaEngine;
var
  Err: UnicodeString;
begin
  Result := TGocciaEngine.Create;
  Result.SourceKind := gskScript;
  Result.ExposeTimers := False;
  Check(Result.PrepareHost(Err), 'prepare: ' + Err);
end;

{ whether the global object's Name still holds a deferred placeholder (its build has not run) }
function Waiting(const Name: UnicodeString): Boolean;
var
  P: PObj;
  S: Integer;
begin
  P := ObjOf(GlobalObj);
  S := ShapeLookup(P^.Shape, AtomOf(Name));
  Result := (S >= 0) and LazySlot(P, S);
end;

function Hold(const Name: UnicodeString): TLazyHold;
begin
  Result := Default(TLazyHold);
  Check(LazyHold(GlobalObj, AtomOf(Name), Result), 'hold ' + Name);
end;

{ the held value, made the global binding Name for the next script }
procedure Expose(const H: TLazyHold; const Name: UnicodeString);
var
  V: TValue;
begin
  V := VUndefined;
  Check(LazyHeld(H, V), 'the value of the hold for ' + Name);
  PushRoot(V);
  try
    Check(InjectGlobalBinding(Name, RootAt(TempTop - 1)), 'inject ' + Name);
  finally
    PopRoots(1);
  end;
end;

function RunOk(E: TGocciaEngine; const What, Source: UnicodeString): TGocciaRunResult;
begin
  Result := E.Run('/main.js', Source);
  Check(Result.Ok, What + ': ' + Result.ErrorMessage);
end;

const
  { the script's own values in place of the globals; with deferred set-up, DOMException is deleted before its first
    use, so its group stays unbuilt until the hold builds it }
  REPLACE_THEM =
    'globalThis.ScriptBlob = class Blob { constructor() { throw new Error("the script\''s Blob"); } };' + LineEnding +
    'globalThis.Blob = ScriptBlob;' + LineEnding +
    'delete globalThis.DOMException;' + LineEnding +
    'Object.defineProperty(globalThis, "DOMException", { value: 42, enumerable: true, writable: false, configurable: false });' + LineEnding +
    'Object.defineProperty(globalThis, "Uint8Array", { value: 1 });';
  { the held values (heldBlob, heldDOMException, heldUint8Array and heldMissing) against the script's own }
  HELD_ARE_THE_REALMS =
    'if (typeof heldBlob !== "function" || heldBlob === ScriptBlob) throw new Error("heldBlob is the script''s");' + LineEnding +
    'if (globalThis.Blob !== ScriptBlob) throw new Error("the script\''s Blob is gone");' + LineEnding +
    'const b = new heldBlob(["ab", "c"], { type: "text/plain" });' + LineEnding +
    'if (b.size !== 3 || b.type !== "text/plain" || !(b instanceof heldBlob)) throw new Error("not a Blob");' + LineEnding +
    'if (structuredClone(b).size !== 3) throw new Error("a held Blob\''s instance is not cloned as a Blob");' + LineEnding +
    'if (typeof heldDOMException !== "function") throw new Error("heldDOMException is not a constructor");' + LineEnding +
    'const d = new heldDOMException("m", "SyntaxError");' + LineEnding +
    'if (d.code !== 12 || d.name !== "SyntaxError" || !(d instanceof Error)) throw new Error("not a DOMException");' + LineEnding +
    'const dd = Object.getOwnPropertyDescriptor(globalThis, "DOMException");' + LineEnding +
    'if (dd.value !== 42 || !dd.enumerable || dd.writable || dd.configurable) throw new Error("the script\''s DOMException changed");' + LineEnding +
    'if (new heldUint8Array(2).length !== 2 || globalThis.Uint8Array !== 1) throw new Error("Uint8Array");' + LineEnding +
    'if (heldMissing !== undefined) throw new Error("a missing global held a value");';

procedure HeldAgainstAScript(Lazy: Boolean);
var
  E: TGocciaEngine;
  HBlob, HDom, HU8, HMissing, Again: TLazyHold;
  V: TValue;
  Mode: UnicodeString;
begin
  SetLazySetup(Lazy);
  if Lazy then Mode := 'deferred: ' else Mode := 'eager: ';
  E := NewEngine;
  try
    if Lazy then
      Check(Waiting('Blob') and Waiting('DOMException'), Mode + 'Blob and DOMException are deferred at the start');
    HBlob := Hold('Blob');
    HDom := Hold('DOMException');
    HU8 := Hold('Uint8Array');
    HMissing := Hold('NoSuchGlobal');
    if Lazy then
    begin
      Again := Hold('Blob');
      Check((Again.Engine = HBlob.Engine) and (Again.Index = HBlob.Index), Mode + 'a second hold on Blob is another hold');
      Check(Waiting('Blob') and Waiting('DOMException'), Mode + 'a hold ran a build');
    end;
    RunOk(E, Mode + 'a script that uses neither', 'const x = [1, 2, 3].map((n) => n * 2);');
    if Lazy then
      Check(Waiting('Blob') and Waiting('DOMException'), Mode + 'a script that never used them built them');
    CollectMinor;
    CollectMajor;
    RunOk(E, Mode + 'the script replaces them', REPLACE_THEM);
    CollectMinor;
    CollectMajor;
    Expose(HBlob, 'heldBlob');
    Expose(HDom, 'heldDOMException');
    Expose(HU8, 'heldUint8Array');
    Expose(HMissing, 'heldMissing');
    RunOk(E, Mode + 'the held values', HELD_ARE_THE_REALMS);
    V := VUndefined;
    Check(LazyHeld(HU8, V) and IsCallable(V), Mode + 'Uint8Array held');
  finally
    E.Free;
  end;
  SetLazySetup(True);
end;

{ in eager mode the held values are the globals the host read before any script }
procedure EagerHeldAreTheGlobals;
var
  E: TGocciaEngine;
  H: TLazyHold;
  G, V: TValue;
begin
  SetLazySetup(False);
  E := NewEngine;
  try
    G := VUndefined;
    Check(GetV(GlobalObj, AtomOf('Blob'), G), 'read Blob');
    PushRoot(G);
    H := Hold('Blob');
    RunOk(E, 'eager: replace Blob', 'globalThis.Blob = 1;');
    V := VUndefined;
    Check(LazyHeld(H, V), 'eager: the held Blob');
    Check(V = RootAt(TempTop - 1), 'eager: the held Blob is not the global read before the script');
    PopRoots(1);
  finally
    E.Free;
  end;
  SetLazySetup(True);
end;

{ a script's own first use builds the group: the hold has the value the script read }
procedure ScriptFirstUseIsTheHeld;
var
  E: TGocciaEngine;
  H: TLazyHold;
begin
  E := NewEngine;
  try
    H := Hold('DOMException');
    RunOk(E, 'the script reads DOMException', 'globalThis.seen = DOMException;');
    Check(not Waiting('DOMException'), 'the script''s read did not build DOMException');
    Expose(H, 'heldDOMException');
    RunOk(E, 'the hold and the script', 'if (heldDOMException !== seen) throw new Error("another DOMException");');
  finally
    E.Free;
  end;
end;

{ a script that deletes Blob before any use: the hold builds it, and the global stays deleted }
procedure DeletedFirst;
var
  E: TGocciaEngine;
  H: TLazyHold;
begin
  E := NewEngine;
  try
    H := Hold('Blob');
    RunOk(E, 'the script deletes Blob', 'delete globalThis.Blob;');
    Expose(H, 'heldBlob');
    RunOk(E, 'after the hold built Blob',
      'if ("Blob" in globalThis) throw new Error("the hold brought Blob back");' + LineEnding +
      'if (new heldBlob(["xy"]).size !== 2) throw new Error("not a Blob");' + LineEnding +
      'if (typeof File !== "function" || !(new File(["a"], "f") instanceof heldBlob)) throw new Error("File");');
  finally
    E.Free;
  end;
end;

threadvar
  { the hold the native below takes its value from }
  NativeHold: TLazyHold;

{ makeBlob(text): a Blob of the held constructor, its value taken at this call }
function NativeMakeBlob(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Base: Integer;
  Ctor: TValue;
  A: array[0..0] of TValue;
begin
  Ctor := VUndefined;
  if not LazyHeld(NativeHold, Ctor) then Exit(False);
  Base := TempTop;
  PushRoot(Ctor);
  PushRoot(MkPtr(NewArray(0, 1)));
  if Argc >= 1 then ArrayPush(ObjOf(RootAt(Base + 1)), Args[1]);
  A[0] := RootAt(Base + 1);
  Result := Construct(RootAt(Base), @A[0], 1, RootAt(Base), Res);
  PopRoots(TempTop - Base);
end;

const
  NATIVE_SCRIPT =
    'const b = makeBlob("abc");' + LineEnding +
    'if (b.size !== 3 || globalThis.Blob !== ScriptBlob || b instanceof ScriptBlob) throw new Error("not the realm\''s Blob");';

{ a counted run whose native takes the held Blob: with the hold waiting (Pending: the native's first need builds the
  group) or taken before the run; the run's instruction count }
function NativeRun(Pending: Boolean): QWord;
var
  E: TGocciaEngine;
  R: TGocciaRunResult;
  V: TValue;
  F: TValue;
begin
  E := NewEngine;
  try
    NativeHold := Hold('Blob');
    F := NewNativeFunction(NativeMakeBlob, 'makeBlob', 1);
    PushRoot(F);
    try
      Check(InjectGlobalBinding('makeBlob', RootAt(TempTop - 1)), 'inject makeBlob');
    finally
      PopRoots(1);
    end;
    RunOk(E, 'the script names its Blob', 'globalThis.ScriptBlob = class Blob {};');
    Check(Waiting('Blob'), 'a script that never used Blob built it');
    if not Pending then
    begin
      V := VUndefined;
      Check(LazyHeld(NativeHold, V), 'the held Blob before the run');
    end;
    { the script's own Blob in place of the placeholder, deleted first so that nothing builds the group before the
      native needs it }
    RunOk(E, 'the script replaces Blob', 'delete globalThis.Blob; globalThis.Blob = ScriptBlob;');
    { File shares Blob's group and keeps its placeholder until the build: still waiting, the replacement built nothing }
    if Pending then
      Check(Waiting('File'), 'replacing Blob built its group');
    E.MeasureInstructions := True;
    R := RunOk(E, 'the native takes the held Blob', NATIVE_SCRIPT);
    Result := R.InstructionCount;
  finally
    E.Free;
  end;
end;

procedure NativeTakesTheHeldUncharged;
var
  Pending, Taken: QWord;
begin
  Pending := NativeRun(True);
  Taken := NativeRun(False);
  Check(Pending > 0, 'the run counted no instructions');
  Check(Pending = Taken, 'the native''s first need for the held Blob charged the run: ' + IntToStr(Pending) +
    ' instructions against ' + IntToStr(Taken));
end;

{ LazyHeld refused H }
function Refused(const H: TLazyHold): Boolean;
var
  V: TValue;
begin
  Result := False;
  try
    V := VUndefined;
    LazyHeld(H, V);
  except
    on EArgumentOutOfRangeException do Result := True;
  end;
end;

{ LazyHold refused a receiver that is not an object }
function NotAnObjectRefused: Boolean;
var
  H: TLazyHold;
begin
  Result := False;
  try
    LazyHold(StrFromUnicode('text'), AtomOf('length'), H);
  except
    on EArgumentException do Result := True;
  end;
end;

{ the next engine on the thread refuses an earlier engine's hold, with no holds of its own and with its own hold at
  the same place }
procedure HoldsBelongToTheirEngine;
var
  E: TGocciaEngine;
  H, Own: TLazyHold;
  V: TValue;
begin
  E := NewEngine;
  try
    H := Hold('Blob');
  finally
    E.Free;
  end;
  E := NewEngine;
  try
    Check(Refused(H), 'an engine with no holds gave a value for an earlier engine''s hold');
    Check(Waiting('Blob'), 'the next engine starts with Blob deferred');
    Own := Hold('DOMException');
    Check(Own.Index = H.Index, 'the next engine''s first hold is at another place');
    Check(Refused(H), 'an engine gave its own DOMException for an earlier engine''s hold on Blob');
    Check(Refused(Default(TLazyHold)), 'an engine gave a value for no engine''s hold');
    V := VUndefined;
    Check(LazyHeld(Own, V) and IsCallable(V), 'the engine''s own hold');
    Check(NotAnObjectRefused, 'a hold on a property of a string was taken');
  finally
    E.Free;
  end;
end;

begin
  try
    HeldAgainstAScript(True);
    { a minor collection at every allocation: the holds and their values move with the heap }
    GCStress := True;
    try
      HeldAgainstAScript(True);
      DeletedFirst;
    finally
      GCStress := False;
    end;
    HeldAgainstAScript(False);
    EagerHeldAreTheGlobals;
    ScriptFirstUseIsTheHeld;
    DeletedFirst;
    NativeTakesTheHeldUncharged;
    HoldsBelongToTheirEngine;
    WriteLn('Lazy holds: passed');
  except
    on Ex: Exception do
    begin
      WriteLn('Lazy holds: FAILED: ', Ex.Message);
      Halt(1);
    end;
  end;
end.
