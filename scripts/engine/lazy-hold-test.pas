program LazyHoldTest;

{ An embedder's hold on a global as the engine's set-up left it (Goccia.LazySetup's LazyHold and LazyHeld, ADR 0273).
  Before any script runs, the host holds Blob and DOMException, which the web platform defines on their first use
  (ADR 0269), Uint8Array, which the engine defines at its set-up, and a name no global has. With deferred set-up the
  holds build nothing: Blob's and DOMException's placeholders are still there after them, and after a script that
  uses neither. A script then replaces, deletes or redefines each global; the held values are still the realm's own
  (a Blob of the held constructor has its size and survives structuredClone, a DOMException its code), the script's
  changes stay as it made them, and with the engine set up eagerly (SetLazySetup(False)) the held values are the
  globals the host read before the script. A collection between the hold and its value changes nothing, nor does a
  minor collection at every allocation (GCStress); a deferred property held twice is one hold, a script's own first
  use of a held global gives the hold the same value, and the next engine on the thread refuses an earlier engine's
  hold. Prints "Lazy holds: passed". }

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

function Hold(const Name: UnicodeString): Integer;
begin
  Result := -1;
  Check(LazyHold(GlobalObj, AtomOf(Name), Result), 'hold ' + Name);
end;

{ the held value, made the global binding Name for the next script }
procedure Expose(H: Integer; const Name: UnicodeString);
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

procedure RunOk(E: TGocciaEngine; const What, Source: UnicodeString);
var
  R: TGocciaRunResult;
begin
  R := E.Run('/main.js', Source);
  Check(R.Ok, What + ': ' + R.ErrorMessage);
end;

const
  { the held values against the script's replacements: heldBlob, heldDOMException, heldUint8Array and heldMissing }
  HELD_ARE_THE_REALMS =
    'if (typeof heldBlob !== "function" || heldBlob === globalThis.Blob) throw new Error("heldBlob is the script''s");' + LineEnding +
    'const b = new heldBlob(["ab", "c"], { type: "text/plain" });' + LineEnding +
    'if (b.size !== 3 || b.type !== "text/plain" || !(b instanceof heldBlob)) throw new Error("not a Blob");' + LineEnding +
    'if (structuredClone(b).size !== 3) throw new Error("a held Blob\''s instance is not cloned as a Blob");' + LineEnding +
    'if (typeof heldDOMException !== "function" || "DOMException" in globalThis) throw new Error("DOMException");' + LineEnding +
    'const d = new heldDOMException("m", "SyntaxError");' + LineEnding +
    'if (d.code !== 12 || d.name !== "SyntaxError" || !(d instanceof Error)) throw new Error("not a DOMException");' + LineEnding +
    'if (new heldUint8Array(2).length !== 2 || globalThis.Uint8Array !== 1) throw new Error("Uint8Array");' + LineEnding +
    'if (heldMissing !== undefined) throw new Error("a missing global held a value");';
  REPLACE_THEM =
    'globalThis.Blob = class Blob { constructor() { throw new Error("the script\''s Blob"); } };' + LineEnding +
    'delete globalThis.DOMException;' + LineEnding +
    'Object.defineProperty(globalThis, "Uint8Array", { value: 1 });';

procedure HeldAgainstAScript(Lazy: Boolean);
var
  E: TGocciaEngine;
  HBlob, HDom, HU8, HMissing: Integer;
  Before: TValue;
  Mode: UnicodeString;
begin
  SetLazySetup(Lazy);
  if Lazy then Mode := 'deferred: ' else Mode := 'eager: ';
  E := NewEngine;
  try
    if Lazy then
      Check(Waiting('Blob') and Waiting('DOMException'), Mode + 'Blob and DOMException are deferred at the start');
    Before := VUndefined;
    Check(GetV(GlobalObj, AtomOf('Uint8Array'), Before), 'read Uint8Array');
    HBlob := Hold('Blob');
    HDom := Hold('DOMException');
    HU8 := Hold('Uint8Array');
    HMissing := Hold('NoSuchGlobal');
    if Lazy then
    begin
      Check(Hold('Blob') = HBlob, Mode + 'a second hold on Blob is another hold');
      Check(Waiting('Blob') and Waiting('DOMException'), Mode + 'a hold ran a build');
    end;
    RunOk(E, Mode + 'a script that uses neither', 'const x = [1, 2, 3].map((n) => n * 2);');
    if Lazy then
      Check(Waiting('Blob') and Waiting('DOMException'), Mode + 'a script that never used them built them');
    CollectMajor;
    RunOk(E, Mode + 'the script replaces them', REPLACE_THEM);
    CollectMajor;
    Expose(HBlob, 'heldBlob');
    Expose(HDom, 'heldDOMException');
    Expose(HU8, 'heldUint8Array');
    Expose(HMissing, 'heldMissing');
    RunOk(E, Mode + 'the held values', HELD_ARE_THE_REALMS);
    Check(LazyHeld(HU8, Before) and IsCallable(Before), Mode + 'Uint8Array held');
  finally
    E.Free;
  end;
  SetLazySetup(True);
end;

{ in eager mode the held values are the globals the host read before any script }
procedure EagerHeldAreTheGlobals;
var
  E: TGocciaEngine;
  H: Integer;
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
  H: Integer;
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
  H: Integer;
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

{ the next engine on the thread has no holds }
procedure HoldsBelongToTheirEngine;
var
  E: TGocciaEngine;
  H: Integer;
  V: TValue;
  Refused: Boolean;
begin
  E := NewEngine;
  try
    H := Hold('Blob');
  finally
    E.Free;
  end;
  E := NewEngine;
  try
    Refused := False;
    try
      V := VUndefined;
      LazyHeld(H, V);
    except
      on EArgumentOutOfRangeException do Refused := True;
    end;
    Check(Refused, 'the next engine gave a value for an earlier engine''s hold');
    Check(Waiting('Blob'), 'the next engine starts with Blob deferred');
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
