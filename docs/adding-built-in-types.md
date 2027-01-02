# Adding a New Built-in Type

*For contributors adding a new built-in type to the engine — a step-by-step recipe.*

## Executive Summary

- **Two ways to write it** — Native Pascal in a `source/engine` unit, or JavaScript in a prelude under `source/engine/prelude`. Use a prelude when the spec's steps matter more than speed; keep hot paths native.
- **Registration** — A language built-in is created by an Init procedure that `InitIntrinsics` (`Goccia.Engine`) calls for every realm. A host API (console, URL, `goccia:` modules) is a host prelude that `InstallHostGlobals` (`Goccia.HostAPI`) runs.
- **A new prelude file** — Add a row to `GOCCIA_PRELUDES` in `Goccia.PreludeIncludes`, include the generated `.inc` in the unit that installs it, and compile it with `CompilePrelude` or `CallPrelude`.
- **Tests** — JavaScript tests under `tests/built-ins/<Type>/`, run with `GocciaTestRunner`; a GC stress run for native code that allocates; test262 for spec built-ins.
- **Checklist included** — Complete checklist at the end of the document for verification

This guide walks through adding a built-in type such as `Map`, `Date` or `WeakRef` to the engine under `source/engine`. Read [Value System](value-system.md) first: it describes `TValue`, objects, shapes and the rooting rules the code below follows.

## Overview

### Native or prelude

| | Native (`Goccia.<Unit>`) | Prelude (`source/engine/prelude/*.js`) |
|---|---|---|
| Written in | Pascal against `Goccia.Core` and `Goccia.VM` | JavaScript, by the spec's steps |
| Internal slots | the object's `OKind`, `Aux1`, `Aux2`, `Pad` | private fields of a class (`#slot`) |
| Brand check | `OKind` test | `#slot in o` |
| Speed | as fast as the engine | as fast as compiled JavaScript |
| Examples | `Goccia.Date`, `Goccia.Promise`, `Goccia.TypedArrays`, `Goccia.JSON` | `builtins5.js` (WeakMap, WeakRef, FinalizationRegistry), `temporal.js`, `intl.js`, `iterhelpers.js` |

The two mix: a prelude can receive natives for what JavaScript cannot do (`Goccia.Weak`'s ephemeron tables for WeakMap, `Goccia.Temporal`'s time zone reader, `Goccia.Intl`'s `intlOp`), and a native fast path can stand in for a prelude while the objects involved are unmodified (RegExp, `String.prototype.replace`; see [Engine design § Built-ins](engine/design.md#built-ins)).

### Engine built-in or host API

| What | Installed by | Where it is visible |
|------|--------------|---------------------|
| ECMA-262 / ECMA-402 built-ins and the proposals GocciaScript supports | an Init procedure listed in `InitIntrinsics` (`Goccia.Engine`) | every realm, every host, including the test262 host |
| Runtime APIs of the CLI hosts (console, URL, fetch, events, timers, `goccia:*` modules) | a host prelude called from `InstallHostGlobals` (`Goccia.HostAPI`) | the CLI applications' first realm, and for the web globals each realm of `CreateHostRealm` |
| Test and benchmark APIs | `testing.js` and `microbench.js` through `InstallTestingAPI` and `InstallBenchmarkAPI` | GocciaTestRunner, GocciaBenchmarkRunner |

`InstallHostGlobals` has a `Bare` mode (GocciaScriptLoaderBare) that installs only the modules, web and host preludes; a runtime API stays out of it.

### Files a new type touches

| Step | File(s) | Purpose |
|------|---------|---------|
| 1 | `source/engine/Goccia.<Unit>.pas` or `source/engine/prelude/<name>.js` | The type |
| 2 | `source/engine/Goccia.Engine.pas` or `source/engine/Goccia.HostAPI.pas` | Registration |
| 3 | `source/shared/Goccia.PreludeIncludes.pas` (`GOCCIA_PRELUDES`) | A new prelude file only |
| 4 | `source/engine/prelude/web.js`, `source/engine/Goccia.HeapSnapshot.pas` | structuredClone and heap snapshots, if they apply |
| 5 | `tests/built-ins/<Type>/` | JavaScript tests |
| 6 | `benchmarks/<type>.js` | Benchmarks |
| 7 | `docs/built-ins.md`, `README.md`, other `docs/*` as needed | Documentation |

## Step 1a: A Native Type

### Pick an object kind

An instance of a native type is a `TObj` whose `OKind` names its kind. `Goccia.Core` declares the core kinds (`okPlain` to `okModuleNS`); units that own a built-in declare theirs next to it (`okTypedArray` in `Goccia.Typed`, `okPromise` in `Goccia.Promise`, `okDate` in `Goccia.Date`, `okRawJSON` in `Goccia.JSON`, ...). Search for the existing values before taking one (`grep -rn "ok[A-Z][A-Za-z]* *= *[0-9]" source/engine`), and declare the same constant in every unit that tests for it.

Keep the instance's state in the fields the collector traces: `Aux1` and `Aux2` (a number, a string, a value array, another object). `Pad` holds 32 untraced bits. `Native` is an untraced pointer, for memory outside the heap; such memory is released from a collector hook (`GCFinalizeHook`, as `Goccia.Shared` releases SharedArrayBuffer blocks). Bit 8 of `OFlags` means "not extensible" for every object, and bit 64 (`ofElemGuard`) is set on an object with elements, which only arrays and arguments objects have (`ofObjectBits` names both). A kind that keeps a code of its own in `OFlags`, as iterators keep their kind and generators their state, writes it with `SetKindFlags` and reads it with `KindFlags`, which keep and mask those two bits; check the other bits' uses before taking one for your kind.

For native storage owned by one engine, give its owner a zero-initialized `THeapExternalCharge` from `Goccia.Core`. Call `TryGrow(bytes)` before allocating. A failed reservation should return a memory-limit `RangeError`. Release the charge when the storage is freed, including when initialization fails. When a resize may hold both allocations during the copy, reserve the new size and release the old size. Root heap values before a reservation that can collect. A native holding a raw pointer into the moving heap can pass `False` for `ACanCollect` and refuse without running the collector. Its caller can then root its values, collect with `HeapReserve` and try again, as a RegExp match does. See [Memory Ceiling](garbage-collector.md#memory-ceiling).

### Write the natives

A native has the `TNativeFn` signature. `Args[0]` is `this`, `Args[1..Argc]` the arguments. It writes the result to `Res` and returns `True`, or returns `False` with the exception in `Pending` (`ThrowTypeError`, `ThrowError`). Under `new`, `CurNewTarget` holds new.target.

```pascal
unit Goccia.Foo;
{ Foo objects: a counter in Aux1. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

procedure InitFoo;

implementation

uses
  SysUtils, Goccia.Core, Goccia.VM;

const
  okFoo = 99;   { an object kind no other unit uses }

threadvar
  FooProtoV: TValue;   { %Foo.prototype% of the running realm }

function Foo_Ctor(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var D: Double; P: TValue; O: PObj;
begin
  if CurNewTarget = VUndefined then Exit(ThrowTypeError('Constructor Foo requires ''new'''));
  PushRoot(CurNewTarget);
  D := 0;
  if (Argc >= 1) and not ToNumberV(Args[1], D) then begin PopRoots(1); Exit(False); end;
  { the conversion may have run JavaScript: new.target back from its root }
  CurNewTarget := RootAt(TempTop - 1);
  PopRoots(1);
  { OrdinaryCreateFromConstructor (ES2026 §10.1.13) after the argument conversions }
  if not ProtoFromNewTarget(FooProtoV, P) then Exit(False);
  O := NewObject(RootShapeFor(P), 0, okFoo);
  O^.Aux1 := MkNumber(D);   { a number: no write barrier needed }
  Res := MkPtr(O);
  Result := True;
end;

function ThisFoo(Args: PValue; var O: PObj): Boolean;
begin
  if not IsObject(Args[0]) or (ObjOf(Args[0])^.OKind <> okFoo) then
    Exit(ThrowTypeError('Foo.prototype method called on an incompatible receiver'));
  O := ObjOf(Args[0]);
  Result := True;
end;

function FooProto_Increment(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj;
begin
  if not ThisFoo(Args, O) then Exit(False);
  O^.Aux1 := MkNumber(NumOf(O^.Aux1) + 1);
  Res := O^.Aux1;
  Result := True;
end;

function FooProto_GetCount(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var O: PObj;
begin
  if not ThisFoo(Args, O) then Exit(False);
  Res := O^.Aux1;
  Result := True;
end;
```

Rules the natives follow:

- **Brand-check `this`** through `OKind`, never assume it. A method can be called on any value with `call`.
- **Root across allocation and calls.** Anything that allocates or runs JavaScript (`GetV`, `CallValue`, `ToNumberV`, `ToStringV`, `NewObject`, `DefineOwn`, ...) can move young cells. `Args` is on the value stack and stays valid; read `Args[0]` again after such a call. Keep other values on the temporary root stack (`PushRoot`, `RootAt`, `PopRoots`) and pop what you push on every exit.
- **Write barrier.** A pointer stored straight into `Aux1` or `Aux2` of an object that may be old needs `WriteBarrier(@O^.Hdr, V)`. `SetSlot`, `AddProperty` and `DefineOwn` do it themselves.
- **Spec operations through the routines.** Use `GetV`, `SetVT`, `GetIteratorRec`, `IteratorStepRec`, `IteratorCloseV`, `ToPropKey`, `ToObjectV`, `DefinePropertyOrThrow` and the like, so proxies, accessors and user-defined `valueOf` behave as the spec says.
- **One native, several methods.** `NewNativeFunctionData` stores a small integer in the function, which the native reads from `NativeData`.
- **Loops the script sizes.** A loop that runs as often as a script-controlled length says, without calls or back edges, polls `PollInterrupt` each step so timeouts and the memory limit still apply.

### Arguments and bytes

```pascal
{ repeat(text, times) }
function Foo_Repeat(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Text: UnicodeString; Times: Int64;
begin
  if not StrArg(Args, Argc, 1, Text) then Exit(False);
  if not IntArg(Args, Argc, 2, 1, Times) then Exit(False);
  ...
```

A native does not declare readers of its own. `Goccia.NativeArguments` has them, and they come in two kinds.

The first kind reads what a script passed. It converts as ECMA-262 does, so it can run the script's `valueOf`, collect and throw:

| Reader | Left out | `undefined` | `NaN` | An object with `valueOf` |
|--------|----------|-------------|-------|--------------------------|
| `Arg`, the value as it is | `undefined` | `undefined` | `NaN` | the object |
| `NumArg` | `NaN` | `NaN` | `NaN` | what `valueOf` returns, as a number |
| `IntArg`, without a fraction | the default the caller gives | that default | 0 | the same, truncated |
| `StrArg` | `'undefined'` | `'undefined'` | `'NaN'` | its `toString`'s text |

The second kind, `ArgNum`, `ArgInt`, `ArgStr` and `ArgFlag`, reads what a prelude passed. It converts nothing and never fails: a value of another type is 0, `''` or `False`.

Bytes go in and out through two pairs of functions:

| To | Call | |
|----|------|---|
| make a typed array or an `ArrayBuffer` from bytes | `NewTypedArrayOf` (`NewUint8Array` for the common one), `NewArrayBufferOf` (`Goccia.TypedArrays`) | They reserve the memory first and answer with a `RangeError` when it does not fit the limit |
| read the bytes of an `ArrayBuffer`, a typed array or a `DataView` | `ReadBytesOf`, `CopyBytesOf` (`Goccia.Typed`) | `ReadBytesOf`'s pointer is right until the next allocation. `CopyBytesOf` gives a copy that stays |

### Write the Init procedure

The Init procedure builds the prototype and constructor on the running realm's global object:

```pascal
procedure InitFoo;
var C: TValue;
begin
  AddRoot(@FooProtoV);
  RealmVals([@FooProtoV]);
  FooProtoV := MkPtr(NewPlainObject(ObjectProto, 8));
  C := NewNativeFunction(Foo_Ctor, 'Foo', 1);
  PushRoot(C);
  DefineOwn(RootAt(TempTop - 1), AtomPrototype, FooProtoV, 0);
  DefineOwn(FooProtoV, AtomConstructor, RootAt(TempTop - 1), pfHidden);
  DefineOwn(GlobalObj, AtomOf('Foo'), RootAt(TempTop - 1), pfHidden);
  PopRoots(1);
  DefineNative(FooProtoV, 'increment', FooProto_Increment, 0);
  DefineNativeGetterKey(FooProtoV, AtomOf('count'), 'get count', FooProto_GetCount);
  DefineOwn(FooProtoV, SymKey(SymToStringTagW), MkPtr(AtomOf('Foo')), pfConfigurable);
end;
```

- **Realm state.** Every threadvar that holds a value is a root (`AddRoot`) and, when it belongs to the realm (a prototype, a cached intrinsic), a realm slot (`RealmVals`; `RealmPtrs` and `RealmInts` for other types). `CreateRealm` runs the Init procedures again for each new realm; `AddRoot` and `RealmVals` ignore the repeats. State that must be set up once per engine instead uses `FirstInEngine`.
- **Attributes.** `pfHidden` (writable, configurable, not enumerable) for methods and the constructor's global binding; `0` for the constructor's `prototype`; `pfConfigurable` for `Symbol.toStringTag`.
- **Built-in constructor.** A native given a `prototype` property while the intrinsics are built is marked a built-in constructor, which `new` and `IsConstructorV` rely on.
- **`Symbol.toStringTag`.** `Object.prototype.toString` reads it through the prototype chain; without it the type prints as `[object Object]`.

## Step 1b: A Prelude Type

### Inside an existing prelude

When the type belongs with one that exists, add it to that prelude. `builtins5.js` is the engine's general prelude: one function called with the global object and the natives it needs, and its intrinsics captured at the top so later changes to the globals are not observed. A built-in class there looks like this (from `WeakMap`):

```javascript
class WeakMap {
  #t = tableNew();   // the internal slot: a private field
  static #check(o, name) {
    if (!isObject(o) || !(#t in o)) throw new TypeErr("WeakMap.prototype." + name + " called on an incompatible receiver");
  }
  has(key) { WeakMap.#check(this, "has"); if (!canHoldWeakly(key)) return false; return tableHas(this.#t, key); }
  // ...
}
defineProperty(WeakMap.prototype, Symbol.toStringTag, { value: "WeakMap", writable: false, enumerable: false, configurable: true });
markIntrinsic(WeakMap);
def(G, "WeakMap", WeakMap);
```

- **`markIntrinsic`** marks the class a built-in, so a construction whose new.target has no object `prototype` falls back to the class's own prototype, as a built-in constructor's does. It marks a `function` constructor the same way: when the specification creates the object before any other step (the Intl constructors in `intl.js`), the function uses the `this` its own construction made, which read `new.target.prototype` once, instead of making a second object.
- **A check before the object exists.** A class constructor, like a `function` one, creates its object from new.target before its body runs, which reads `new.target.prototype`. When the specification checks an argument before OrdinaryCreateFromConstructor (`WeakRef`, `FinalizationRegistry`), the public class `extends null`, so its constructor creates nothing: once the check passes it makes the object with `createFrom(new.target, fallback)` and returns it, and a class around the public one, whose `static` block defines it, gives that object the private fields its methods read (`WeakRefSlots` in `builtins5.js`). When the methods read the slots only through a brand check and a reader that the slots class's `static` block exports, the slots class can stand beside the public class instead of around it (`PlainDateSlots` and the other Temporal classes in `temporal.js`). Each evaluation of a prelude's class makes private names of its own, so one factory can make several slots classes, each with its own brand. The same evaluation in another realm shares them (`XPrivateKeyAt` in `Goccia.VM.pas`): the Nth evaluation of a class in each realm takes the same private names, so another realm's methods accept the built-in's objects. Evaluate such classes when the prelude runs, in an order no script decides, so the Nth evaluation is the same built-in in every realm.
- **A function that is not a constructor.** ECMA-262 gives a built-in function that it does not identify as a constructor no [[Construct]] and no `prototype` property, and Web IDL makes every operation such a function. A `function` declaration or expression is a constructor with a `prototype`, so a prelude writes every other function a script can reach as a method, as a class's members already are: in an object literal, taken by its name (`def(RegExpCtor, "escape", { escape(string) { ... } }.escape)`, or `const { reportError, queueMicrotask } = { reportError(e) { ... }, queueMicrotask(callback) { ... } }` for several), a getter's function included (the table `installGetters` takes in `temporal.js`), or as an arrow function when it reads neither `this` nor `arguments` (the executor `newPromiseCapability` hands to a constructor in `builtins5.js`). A method keeps the name, the `length`, its own `this` and `arguments` and the native source a `function` has; it is not hoisted, so the prelude defines it before it uses it. `function` stays for a constructor (the Intl services in `intl.js`) and for helpers no script reaches. `tests/built-ins/built-in-function-objects/not-constructors.js` follows every property and prototype from the global object and from the hidden roots `helpers/walk.js` lists (the intrinsics a script reaches only through a value, and the functions a built-in hands to a script or returns, such as a Promise executor), in the main realm and in a ShadowRealm, and names each function outside its list of the standards' constructors that constructs or has a `prototype`. A new constructor goes in that list. A function that reaches a script only by being handed to it or returned is checked only once a hidden root captures it, so a new one goes in the hidden roots.
- **Global property enumerability.** ECMAScript built-ins, Web IDL interface objects and Web IDL namespaces are defined writable, configurable and not enumerable (`def`, `hidden`, `lazy.property(..., 5)`). Web IDL operations and attributes of the global scope (`atob`, `btoa`, `structuredClone`, `queueMicrotask`, `reportError`, `fetch`, `performance`, `onerror`, `onunhandledrejection`, `onrejectionhandled`, and the timers) are defined enumerable (`shared.webGlobal` for eager data operations, `handlerAttribute` in `events.js` for the event handler accessors, `lazy.property(..., 7)` for deferred operations, or `pfDefault` in Pascal), as [ADR 0293](adr/0293-web-platform-global-operations-and-attributes-are-enumerable.md) records.
- **A web interface's members.** Web IDL makes an interface's attributes and operations, static ones included, enumerable, where a class makes its methods and accessors not enumerable. The host preludes name them once the class exists with `webIDL(C, members, statics)` (`web.js`, which gives it to the others as `shared.webIDL`); this includes the attributes of the event classes (`Event`, `CustomEvent`, `ErrorEvent`, `PromiseRejectionEvent`, `AbortSignal`, `AbortController`), which [ADR 0275](adr/0275-the-event-classes-attributes-are-enumerable-as-web-idl-defines-them.md) makes enumerable. `isTrusted`, the own accessor of each event (`[LegacyUnforgeable]`), is defined enumerable where the event is made, since the rule names prototype and static members only.
- **Captured intrinsics.** Call only what the prelude captured when it ran, never a global or a prototype method a script can replace; see [Captured intrinsics](#captured-intrinsics).
- **Native source.** A prelude's functions keep no source text: `Function.prototype.toString` gives them native-function syntax.
- **UTF-8.** Each prelude is compiled from a committed Pascal string constant that the build writes (`Goccia.PreludeIncludes`), with any non-ASCII character as its UTF-16 code units, so `§` in a comment or `é` in a string is fine. A prelude that is not valid UTF-8 stops the build with `<file>(<line>,<column>) Error: not valid UTF-8` on standard error. In a string literal, write a character that is invisible or easy to mistake, such as a no-break space, as a `\u` escape; between tokens, use an ordinary space, since an escape is not allowed there.
- **The whole language.** Preludes compile under the unrestricted language profile, whatever the host's compatibility flags.

### Captured intrinsics

A prelude runs before any script, so what it captures then is the realm's own. A built-in it defines looks up
nothing a script can replace at call time, except where the specification says the lookup is observable (a
species constructor, a user iterator's `next`, `Get(options, "calendar")`), as an ECMA-262 algorithm calls abstract
operations rather than observable methods.

A prelude made only on first use still captures before any script runs. `testing.js`, which `goccia:test` makes on
its first import outside the test runner, is two functions: the one `InstallHostGlobals` calls captures what the
library calls and returns the one `InstallTestingAPI` calls on that import, which makes the library from those
captures alone. Its CLI test watches the import with the tripwire below and expects no lookup.

A prelude set up on its first use ([ADR 0266](adr/0266-temporal-and-intl-are-set-up-on-their-first-use.md)) keeps
the same rule. `temporal.js` and `intl.js` run their capture prologue with the engine's set-up and hand the rest to
`lazy.group(build)` (`Goccia.LazySetup`), and a build reads only what its prologue captured or the engine passed
it. Each property a build defines on an object a script can reach first (a global, a method on an existing
prototype) is declared in the prologue with `lazy.property(group, object, key, attributes)`, configurable, at its
place in the object's key order, and the build gives its value with `lazy.resolve` or `lazy.resolveAccessor`, which goes
into the property once the build has returned. A build that the system has no memory for runs again from its start at the
next use ([ADR 0438](adr/0438-a-set-up-that-ran-out-of-memory-runs-again.md)), so whatever else it changes outside its own
functions, such as a function it leaves in `shared`, has to be something a second run replaces. A property on an
object another group builds is declared from that group's `whenBuilt` (Intl's `toLocaleString` on Temporal's
prototypes, a group of its own so that Intl's build does not wait for Temporal's,
[ADR 0326](adr/0326-intl-s-set-up-does-not-set-temporal-up.md)), which runs inside that build before anything else can
reach the object. A host
prelude that reads or extends a deferred built-in at its own install registers with
`lazy.whenDefined(object, key, f)` instead of reading it. `lazy-setup-temporal-first.js` and
`lazy-setup-intl-first.js` watch each build with the tripwire and expect no lookup, and
`scripts/engine/lazy-setup-test.pas` compares each first use with the engine set up eagerly. A host prelude that
only backs a module or a data format ([ADR 0267](adr/0267-host-modules-are-set-up-on-their-first-import.md)) needs
no placeholder: its `shared.hostModules` and `shared.dataFormats` functions call `lazy.force(group)` and use what the
build returned (`lazy-setup-host-modules.js`). The web platform's preludes ([ADR 0269](adr/0269-the-web-platform-is-set-up-on-its-first-use.md))
declare their globals with placeholders and reach each other's groups only through `lazy.force`: a group passes on
`shared` as itself (`shared.urlGroup`) or behind a wrapper that always forces it, never as a value read once it is
built, so no call counts different instructions in the two modes. A brand check that runs on values not of the group
(structuredClone's `isDOMException`) reads a private field a prologue class stamps on each instance, so it builds
nothing. structuredClone refuses an instance of a class a deferred build defines as it refuses any other built-in's,
by the private fields the class added ([ADR 0270](adr/0270-structured-clone-recognizes-a-prelude-class-instance-by-its-private-fields.md)),
so it reads no prototype and a build registers nothing for it
(`tests/built-ins/structuredClone/unsupported-built-first.js`). Native code that needs a prelude's function reaches it
through the handle the prelude returned to the engine, never through the global object, where a script can have
replaced it: `Date.prototype.toTemporalInstant` calls the Temporal handle's `instantOfDate`, which forces the build
([ADR 0343](adr/0343-a-built-in-runs-only-the-code-its-specification-names.md)). A native function that needs a
built-in's prototype takes the one captured for its realm (`RealmArrayBufferProto`), not one read from the global
object when it is called.

- **Globals.** Bind each global a function body uses at the top: `const { TypeError, String } = G;`, or a
  renamed local (`var TypeErr = TypeError`). Capture static functions too (`var ObjectKeys = Object.keys`,
  `MathFloor = Math.floor`): `Math.floor(x)` reads `floor` from the live `Math`.
- **Regular expressions.** Match with the host's `n.regexpExec(re, s)` (`intl.js`: its `regexpExec` argument), which
  is `RegExp.prototype.exec` without recording the match in `RegExp.$1`, `lastMatch` and the other legacy statics,
  or loop over code units. A built-in's own match must not replace the script's last match
  ([ADR 0283](adr/0283-built-in-regexp-matches-leave-the-legacy-statics-alone.md)); `regexp.js`, which matches for
  the script, is the exception.
- **Prototype methods.** Capture each one uncurried and call it with the receiver first:
  `var uncurryThis = Function.prototype.bind.bind(Function.prototype.call);`
  `var StringPrototypeSlice = uncurryThis(String.prototype.slice);` then `StringPrototypeSlice(s, 1, 2)`. Getters
  the same way (`uncurryThis(getOwnPropertyDescriptor(Map.prototype, 'size').get)`), including a typed array's
  `length`, `buffer` and `byteOffset`. `ReflectApply(f, this, args)` replaces `f.call` and `f.apply`. The VM and the
  baseline JIT call an uncurried method as fast as a method call ([Bytecode VM](bytecode-vm.md)).
- **Defining a property.** `CreateDataPropertyOrThrow(O, P, V)` defines a writable, enumerable, configurable data
  property as ECMA-262 §7.3.6 does: through O's `[[DefineOwnProperty]]`, never a setter or index accessor on its
  prototypes, and a `TypeError` when O refuses it. It is no binding but a name the compiler knows in a prelude, which
  makes a call of it one instruction (`opDefFieldC`, as a class's computed field): no call, no descriptor object, and
  an index of an array stored straight into its elements. It is as fast as an assignment and several times faster
  than `defineProperty` with a descriptor ([ADR 0213](adr/0213-preludes-define-data-properties-in-one-instruction.md)).
  Use it wherever the specification says CreateDataProperty or CreateDataPropertyOrThrow, and to fill a prelude's
  own records and lists.
- **Lists.** Append with `CreateDataPropertyOrThrow(list, list.length, v)` (an index setter on `Array.prototype` must
  not see the value), or make a list that never reaches a script without a prototype (`setPrototypeOf([], null)`) and
  store by index. Do not call
  `map`, `filter`, `slice`, `concat`, `splice` or `flat` on a list the prelude made: they look up the array's
  `constructor` and `Symbol.species`; write the loop. The same holds for a typed array's `slice` and `subarray`
  and an `ArrayBuffer`'s `slice`.
- **Arrays and records a script receives.** Fill them with `CreateDataPropertyOrThrow`, as the specification
  creates its results: no setter sees their elements or fields, and they keep `Array.prototype` or
  `Object.prototype` throughout (CSV and TSV rows). Filling one without a prototype and giving it its prototype
  once it is full (`setPrototypeOf`) also works, but each `setPrototypeOf` is a native call that rebuilds the
  object's shape, which costs a measurable share on a path that makes one per row or element.
- **Records, options and tables.** A record the prelude builds and reads, an options object it passes to its own
  code and a lookup table read by a key it does not control have no prototype (`{ __proto__: null, ... }`), or
  every record of one kind has every field its readers read: a field a record lacks is read from
  `Object.prototype`, where a script may have put one. Define a field on an object that has a prototype
  (`CreateDataPropertyOrThrow`, an object literal) rather than assigning it: an assignment reaches a setter of that
  name. The bags a script passes in are read with `Get`, as the specifications read them.
- **Strings.** Bound a string index by its length before reading it: past the end, `s[i]` is looked up on
  `String.prototype` and `Object.prototype`.
- **Iteration.** No `for...of`, spread or array destructuring over a list, string, `Map` or `Set` the prelude
  made: each looks up `Symbol.iterator` and `next` on the live prototypes. Index loops, `MapPrototypeForEach`, and
  `ReflectApply(f, undefined, args)` instead of `f(...args)`. Keep the protocol where the specification iterates a
  value the caller passed (Web IDL sequences, `GetIterator`).
- **RegExp.** `RegExpPrototypeExec(re, s)` (RegExpBuiltinExec) for a pattern the prelude made; `test`, `match`,
  `replace` and `split` look up `exec`, `flags` and the `Symbol` methods.
- **Promises.** `await` a promise rather than calling its `then`, as the specification's Await does.

`tests/built-ins/prelude-intrinsics` holds a tripwire test for each prelude: `installTripwire()` turns every
configurable property of the global object, of each intrinsic it reaches and of the hidden iterator prototypes into
an accessor that records its own lookup, and `invoke` / `construct` / `covers` run a built-in and return those
lookups. A test allows only what the specification makes observable for its input, and `uncovered(owner)` requires
a case for each method and getter. `scripts/check-test-structure.ts` fails when a prelude has no tripwire test.
`prototype-additions.js` covers what a script *adds*: `withPrototypeAdditions(fn, names)` puts recording accessors on
`Object.prototype` and `Array.prototype` for the descriptor fields, the first 64 indices and the names a case passes
(the fields, options and table keys of the prelude it covers), and a built-in's own records, lists and tables reach
none of them.

### A new prelude file

1. Create `source/engine/prelude/<name>.js` holding one parenthesized function expression. The file compiles as an expression; its value is the function the installer calls:

   ```javascript
   // Foo: what it implements and which natives it is called with.
   (function (G, n, shared) {
     'use strict';
     // ...
   })
   ```

2. Add a row to `GOCCIA_PRELUDES` in `source/shared/Goccia.PreludeIncludes.pas` and raise the array's upper bound by one: the file name, the include it becomes and the constant it defines.

   ```pascal
   ('foo.js', 'Goccia.FooPrelude.inc', 'FooSrc'),
   ```

   `./scripts/generate-preludes.pas` writes `source/generated/Goccia.FooPrelude.inc`, with the source as the constant `FooSrc`. Every engine build does the same for each prelude that changed. Commit the include with the prelude: CI fails when the two do not match (`./scripts/generate-preludes.pas --check`).

3. Include it in the implementation section of the unit that installs it: `{$I Goccia.FooPrelude.inc}`.

4. Install it.
   - **Engine prelude.** In an Init procedure listed in `InitIntrinsics`: `CompilePrelude` (`Goccia.Snapshot`) compiles the source, `MakeScriptClosure` and `CallValue` evaluate it to the function, and a second `CallValue` calls it with its arguments. Raise an `Exception` on failure: a prelude that does not run is an engine bug. `InitBuiltins5` (`Goccia.Builtins5`) is the full example; the short form:

     ```pascal
     procedure InitFoo;
     var T: PFuncTemplate; Err: UnicodeString; Clo, Fn, R: TValue; A: array[0..1] of TValue; Ok: Boolean;
     begin
       if not CompilePrelude('<foo>', FooSrc, pkBuiltins, T, Err) then
         raise Exception.Create('foo prelude: ' + string(Err));
       if not MakeScriptClosure(T, Clo) or not CallValue(Clo, VUndefined, nil, 0, Fn) then
         raise Exception.Create('foo prelude run');
       PushRoot(Fn);
       PushRoot(NewNativeFunction(MarkIntrinsicClass, 'markIntrinsic', 1));
       A[0] := GlobalObj;
       A[1] := RootAt(TempTop - 1);
       Ok := CallValue(RootAt(TempTop - 2), VUndefined, @A[0], 2, R);
       PopRoots(2);
       if not Ok then raise Exception.Create('foo prelude call');
     end;
     ```

   - **Host prelude.** Add a `CallPrelude('<goccia:foo>', FooSrc, pkBuiltins, Base, 3, R, Err)` to the chain in `InstallHostGlobals` (in `CallWebPreludes` for a web global, which every realm of the host's has), at the point in the install order where what it uses exists. The kind is `pkBuiltins` for a prelude that defines built-in objects of the language, the web platform or the host, and `pkLibrary` for the source of a library module, such as `node:async_hooks` or `goccia:test`, whose classes are ordinary classes (`TPreludeKind` in `Goccia.Instructions`): only a `pkBuiltins` prelude's private fields count as internal slots, which `structuredClone` refuses (Step 3). Host preludes take `(G, n, shared)`: the global object, the host's natives (`HostNatives`, where a new native is one more `DefineNative` line) and the preludes' shared internals. A global it installs is added to `shared.runtimeGlobals`, which the `runtimeGlobals` list on the `Goccia` global reports; a module is registered as `shared.hostModules['goccia:foo'] = () => exports` ([Adding a `goccia:` Module](adding-host-modules.md) does it step by step).

5. Build. The build compiles each program once, runs it to snapshot the preludes it compiles (`Goccia.Snapshot`, `scripts/hooks/prelude-snapshot.pas`) and compiles it again with their bytecode embedded, so start-up does not parse them. `CompilePrelude` takes a snapshot entry only while the prelude's source still matches it, and otherwise parses the source.

## Step 2: Registration

### Engine built-ins: `Goccia.Engine`

Add the unit to `Goccia.Engine`'s implementation `uses` clause and call its Init procedure from `InitIntrinsics`. The order matters: an Init procedure can read only the intrinsics made before it (`InitBuiltins` makes `Object`, `Function`, `Array` and the well-known symbols first; the preludes in `InitBuiltins5` and later capture what exists when they run). `InitIntrinsics` is also the realm initializer (`RealmInitProc`), so the same call covers ShadowRealm and `$262.createRealm`.

On Linux x86-64, `GOCCIA_REALMCHECK=<size of the TLS segment>` makes `CreateRealm` report the thread-local bytes a new realm's Init procedures changed that switching back did not restore: realm state that no `RealmVals` call registered.

### Host APIs: `Goccia.HostAPI`

A host prelude is registered in `InstallHostGlobals` as above. A new realm of a CLI host gets the intrinsics, then `CLIRealmInit`. The host's web preludes run in the host's own realm and in each realm an embedder asks for with [`CreateHostRealm`](raw-values.md#further-realms), so a prelude registers what the engine has one of, such as `fetch.js`'s settle function, only when `shared.furtherRealm` is not set.

## Step 3: structuredClone and Heap Snapshots

- **structuredClone** is `web.js`'s. It refuses an object of a native kind it does not know (`plainCloneable` accepts only `okPlain` and `okArray`), an instance of a class that a `pkBuiltins` prelude defines, and an ordinary object that native code branded, with a `DataCloneError`. Such an instance is recognized by its private fields: a private name that a `pkBuiltins` prelude makes is marked as an internal slot's (`kfBuiltinSlot`, `HasBuiltinSlot` in `Goccia.Core`), so an object holding one is refused whatever its prototype is now, and an object that only inherits from the class's prototype is copied as a plain object. A class must add those fields only to an object it made: a derived class's `super()` calls whatever its [[Prototype]] is now, which a script can replace with a constructor that returns an object of its own, so a built-in that inherits from another extends `null` and stamps an object it made through a slots class, as `CustomEvent` and `AbortSignal` in `events.js` do. A `pkLibrary` prelude's classes are ordinary classes, and their instances clone as a script class's do. A prelude type is covered with no step of its own as long as it keeps its internal slots in private fields, as the checklist below asks; state kept in a `WeakMap` or a closure instead leaves its instances cloning as plain objects ([ADR 0270](adr/0270-structured-clone-recognizes-a-prelude-class-instance-by-its-private-fields.md)). A native type that keeps its state under an internal key on an ordinary object, as `ShadowRealm`, the FFI's objects and module sources do, makes the key that brands it with `kfInternal or kfBuiltinSlot` and reads it only on the object itself, never along the prototype chain, where a `Proxy` would receive it; an internal key on an object that clones, such as `%hostSuggestion` on an error, takes no `kfBuiltinSlot` ([ADR 0297](adr/0297-structured-clone-refuses-a-native-object-by-its-branding-internal-key.md)). A cloneable type needs a branch in `structuredClone`'s `clone` function, brand-checked through an intrinsic captured at the top of the section, before the plain-object case.
- **Heap snapshots** (`Goccia.HeapSnapshot`) refuse every object kind without a codec, which `GocciaTestRunner --heap-snapshots` reports as refused, not failed. Add the kind to `KindName` so the refusal names it.

## Step 4: Tests

Create test files under `tests/built-ins/YourType/`. Follow the file layout conventions from [testing.md](testing.md#file-naming-and-layout-conventions):

- **One method per file** — each prototype method, static method, and constructor variant gets its own test file.
- **Prototype methods in `prototype/`** — instance methods live in `YourType/prototype/methodName.js`.
- **Static methods at the top level** — `YourType/staticMethod.js` (no separate `static/` folder).
- **Edge cases are co-located** — NaN handling, boundary conditions, error cases belong in the same file as the happy-path tests for that method. Do **not** create a separate `edge-cases.js`.

```text
tests/built-ins/YourType/
  constructor.js           # new YourType(...) constructor variants + error cases
  toString-tag.js          # Symbol.toStringTag
  from.js, of.js           # Static methods at top level
  prototype/               # Instance methods — one file per method
    methodA.js             # Happy paths + edge cases for methodA
    methodB.js             # Happy paths + edge cases for methodB
```

Each file uses the built-in test framework:

```javascript
describe("YourType constructor", () => {
  test("creates an instance", () => {
    const obj = new YourType();
    expect(obj instanceof YourType).toBe(true);
  });

  test("throws TypeError without new", () => {
    expect(() => YourType()).toThrow(TypeError);
  });

  test("subclasses get their own prototype", () => {
    class Sub extends YourType {}
    expect(Object.getPrototypeOf(new Sub())).toBe(Sub.prototype);
  });
});
```

Cover what a native type tends to get wrong: methods called on the wrong receiver, subclassing, a constructor's argument conversions that run user code (`valueOf`), and `Object.prototype.toString`. If the type supports structuredClone, add `tests/built-ins/structuredClone/yourtype.js`.

Run them:

```bash
lwpt build testrunner && ./build/GocciaTestRunner -P tests/built-ins/YourType
```

- **GC stress** — For native code that allocates, run the tests with a 16 KB nursery and heap verification after every collection: `lwpt build testrunner && python3 scripts/engine/gcstress-tests.py build/GocciaTestRunner 8 tests/built-ins/YourType`. A file reported `BAD` reads a value an allocation moved or misses a root; one reported `FAIL` does not pass even without stress, so it was not checked.
- **test262** — For an ECMA-262 or ECMA-402 built-in, run its test262 directory ([test262](test262.md)). CI expects both the suite and test262 to pass in full: any failure fails the job.

## Step 5: Benchmarks

Create `benchmarks/yourtype.js`:

```javascript
/*---
description: YourType operation benchmarks
---*/

import { bench, group } from "goccia:microbench";

group("YourType creation", () => {
  bench("create YourType", () => {
    const obj = new YourType();
  });
});

group("YourType methods", () => {
  bench("method call", ({ *setup() {
    const obj = new YourType();
    yield () => {
      obj.method();
    };
  } }).setup);
});
```

Run it with `lwpt build benchmarkrunner && ./build/GocciaBenchmarkRunner benchmarks/yourtype.js` ([Benchmarks](benchmarks.md)).

## Step 6: Documentation

### `docs/built-ins.md`

Add a section with method tables:

```markdown
### YourType

| Method/Property | Description |
|--------|-------------|
| `new YourType(args)` | Create a new instance |
| `yourType.method()` | Description |
| `yourType.property` | Description |
```

### `README.md`

Add `YourType` to the built-in objects list.

### Other documentation

- Update [docs/built-ins.md](built-ins.md) and [README.md](../README.md) as needed.
- If you introduce a new major engine layer or file-level component worth listing, update [docs/architecture.md](architecture.md) (or the doc index in [CONTRIBUTING.md](../CONTRIBUTING.md)) instead of maintaining a separate table elsewhere.

## Checklist

Use this checklist when adding a new built-in type:

- [ ] Native: an object kind no other unit uses, declared in each unit that tests it
- [ ] Native: state in `Aux1` / `Aux2` (traced) or `Pad`; nothing collectible in `Native`
- [ ] Native: budgeted storage is charged before allocation and uncharged when freed, including on failure
- [ ] Native: every method brand-checks `this`; values rooted across allocation and calls; write barrier on direct pointer stores
- [ ] Native: Init procedure with `AddRoot` and `RealmVals` for each threadvar it fills
- [ ] Native: Init procedure called from `InitIntrinsics` in `Goccia.Engine`, after what it reads
- [ ] Native on an ordinary object (`okPlain`): the internal key that brands it made with `kfInternal or kfBuiltinSlot` and read only on the object itself, so structuredClone refuses it
- [ ] Prelude: internal slots as private fields (structuredClone recognizes an instance by them), `markIntrinsic` on the class, intrinsics captured, every function a script can reach that is not a constructor written as a method, or as an arrow function where it reads neither `this` nor `arguments`, UTF-8 text
- [ ] A new constructor added to `CONSTRUCTORS` in `tests/built-ins/built-in-function-objects/helpers/walk.js`, and a function a script is only handed or returned added to its hidden roots
- [ ] New prelude file: `GOCCIA_PRELUDES` row and bound in `source/shared/Goccia.PreludeIncludes.pas`, its include in `source/generated` committed, `{$I}` of that include, installed by an Init procedure or `InstallHostGlobals`
- [ ] `Symbol.toStringTag` on the prototype
- [ ] structuredClone branch in `web.js` (if cloneable); `KindName` entry in `Goccia.HeapSnapshot` (native kinds)
- [ ] JavaScript tests in `tests/built-ins/YourType/`
- [ ] GC stress run over the new tests (native code that allocates)
- [ ] test262 for the feature (spec built-ins)
- [ ] Benchmarks in `benchmarks/yourtype.js`
- [ ] Documentation in `docs/built-ins.md`, `README.md`, and other docs as needed (see [CONTRIBUTING.md](../CONTRIBUTING.md))
- [ ] All existing tests still pass

## Common Pitfalls

1. **A stale `TValue` after an allocation** — A pointer read into a local before `NewObject`, `GetV` or `CallValue` may point at the cell's old place. Root it or re-read it. The GC stress run finds these.
2. **Heap values in untraced fields** — `Native` and `Pad` are not traced: a value kept there is freed or moved under it.
3. **A missing write barrier** — Storing a young object into an old object's `Aux1` without `WriteBarrier` hides it from the next minor collection, which then moves it and leaves `Aux1` pointing at its old place.
4. **Unregistered realm state** — A threadvar the Init procedure fills but does not pass to `RealmVals` is not saved and restored by `SwitchRealm`, so every realm sees the value the newest realm's Init procedure left there. `GOCCIA_REALMCHECK` finds these.
5. **Calling through replaceable globals in a prelude** — `Array.prototype.push`, `Math.floor`, a `for...of` over an array or `re.test(s)` read at call time observe a script's changes. Capture what the prelude calls when it runs ([Captured intrinsics](#captured-intrinsics)); the prelude's tripwire test fails on any lookup it missed.
6. **Forgetting `markIntrinsic`** — Without it, `Reflect.construct(PreludeClass, [], newTargetWithoutPrototype)` gets `Object.prototype` instead of the class's prototype.
7. **Exceptions for JavaScript errors** — A native signals a throw by returning `False` with `Pending` set, never by raising a Pascal exception.
8. **Formatting** — The engine's Pascal is outside `lwpt format`; follow the style of the surrounding unit.
