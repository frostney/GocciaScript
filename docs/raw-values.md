# Raw Engine Values

<!-- search: TValue, engine internals -->
*For Pascal code that works on the engine's own values: where every nanosecond counts, or for a feature that handles do not cover.*

## Executive Summary

- **`TValue`** — The engine's own form of a value: one 64-bit word, which holds a number or points into the heap. The engine's natives work on it, and an embedder may
- **Rooting** — A collection moves and frees what no root holds, and any allocation can start one. A [handle](embedding.md#values) is safe across it; a `TValue` in a Pascal variable is not
- **Getting there** — `Values.ToRaw` gives a handle's `TValue` and `Values.FromRaw` a handle for one, so a host uses raw values only where it needs them
- **What only raw values reach** — Holding a built-in before a script runs, sharing bytes with a script without a copy, reading a closure, and further realms with web globals of their own
- **Work of the host's own** — An `async` host function answers its promises through a work source, `SetHostWork`

Start with [handles](embedding.md#values). They check the thread, the engine and the lifetime of what they name in every build, and their calls run under the engine's limits. The routines on this page check none of that and work on the thread's current engine. Use them on the engine's thread, after `PrepareHost`, and where the thread has [several engines](several-engines.md), after `Engine.MakeCurrent` or inside a call of that engine, and take the habits below with them.

## Rooting

<!-- search: root a value, dangling reference, moved by a collection -->
Pascal code that holds a `TValue` across anything that allocates roots it with `PushRoot` and reads it back with `RootAt`, since a collection may move or free an unrooted value; `PopRoots` releases it. `AddRoot` (one slot) and `AddRootRange` (consecutive slots) root a variable for the life of the engine, so its storage must stay writable until the engine ends: the engine's end sets every slot still registered to `VUndefined`, which keeps the thread's next engine from scanning a value the freed heap held. Storage the host frees before the engine ends is unregistered first with `RemoveRoot`, one call per slot (each call removes every registration of that address).

## A Native Function

`Values.NewFunction` makes [a function that takes handles](embedding.md#injecting-a-native-function). The engine's own functions are natives, and a host can write one with the `Goccia.VM` routines that `Goccia.HostAPI` uses. A native is a `TNativeFn` (`Goccia.Core`): `Args[0]` is `this`, `Args[1..Argc]` the arguments; it writes its result and returns True, or returns False with an exception pending. It never lets a Pascal exception escape, which would leave the engine's own work half done: a function from `NewFunction` may raise one. The function value must stay rooted while anything allocates:

```pascal
{$POINTERMATH ON}

uses
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

{ add(a, b) }
function NativeAdd(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  A, B: Double;
begin
  if Argc < 2 then
    Exit(ThrowTypeError('add expects two arguments'));
  if not ToNumberV(Args[1], A) or not ToNumberV(Args[2], B) then
    Exit(False);
  Res := MkNumber(A + B);
  Result := True;
end;

function DefineHostFunction(const Name: UnicodeString; Fn: TNativeFn; Length: Integer): Boolean;
begin
  PushRoot(NewNativeFunction(Fn, Name, Length));
  try
    Result := InjectGlobalBinding(Name, RootAt(TempTop - 1));
  finally
    PopRoots(1);
  end;
  if not Result then
    Pending := VUndefined;  // the TypeError a refused name leaves pending
end;
```

`DefineHostFunction('add', @NativeAdd, 2)` then makes `add(40, 2)` return 42, and `add(1)` throws the `TypeError`. `ToStringV`, `StrFromUnicode` and `StrToUnicode` convert strings; `NewNativeFunctionData` attaches a value of at most 24 bits (`MAX_NATIVE_DATA`, 16,777,215), which the native reads from `NativeData` before it calls anything else; a larger one is refused with `EArgumentOutOfRangeException`. For more than that, attach an index into a table of the host's own.

A native that receives a function calls it with `CallValue(F, This, Args, Argc, Res)` (`Goccia.VM`). It returns `False` with the exception pending when the function throws, and the native returns `False` to pass that on. `Args` points to the arguments only, without the `this` a native's own `Args[0]` holds. Root what the native keeps across the call. Use it only while an entry is under way: after `Run` has returned, no timeout, instruction limit or abort handle stops the function (in test and benchmark mode, the limits hold until `RunTests` or `RunBenchmarks` has returned), and `Engine.Call` is the way to call it.

## Holding a built-in before a script runs

A native that builds values of the realm's own classes, such as a `Blob` it returns or a `DOMException` it throws,
takes each class before any script runs, so that a script that replaces the global cannot change what the native
makes. Reading a global the engine sets up on its first use is that first use: it builds the global's group in every
engine, whether its script reaches the native or not ([ADR 0269](adr/0269-the-web-platform-is-set-up-on-its-first-use.md)).
Hold such a global instead (`Goccia.LazySetup`, [ADR 0273](adr/0273-an-embedder-holds-a-deferred-global-without-building-it.md)),
after `PrepareHost`, on the engine's thread:

```pascal
uses
  Goccia.Core, Goccia.LazySetup, Goccia.VM;

threadvar
  BlobHold: TLazyHold;

// after PrepareHost, before any script: builds nothing
if not LazyHold(GlobalObj, AtomOf('Blob'), BlobHold) then Exit(False);

// in a native, at its first need: the realm's own Blob, built now if nothing has built it yet
if not LazyHeld(BlobHold, BlobCtor) then Exit(False);  // the exception is pending
```

- `LazyHold(O, K, H)` keeps the place of `O`'s own property `K` when it is a deferred placeholder, without running
  its build; for any other property, the global object's `Uint8Array` or a name it does not have, it reads the value
  now (undefined for a missing one), as a script's read does, so an inherited deferred property is built, and returns
  False with the exception pending when a getter throws. A deferred property held twice gives the same `H`; an `O`
  that is not an object is refused with `EArgumentException`.
- `LazyHeld(H, V)` gives the value the build defined, running the build first when it has not run, uncharged as every
  build. A hold on an own deferred property runs no build: the first use of anything its group defines runs it,
  whether it is the host's `LazyHeld` or the script's own use, such as reading, assigning or defining the global while
  its placeholder is in place (a delete first builds nothing), using `File`, which shares `Blob`'s group, or `Headers`,
  whose group's build builds it, or an `atob` that throws a `DOMException`. A script that assigned, deleted or redefined the property before its first use keeps its change, and `V` is
  still the realm's own value. It returns False with the exception pending only when the build could not start
  (the run's limit or the host has ended it), as a placeholder's own read does.
- The engine roots the held values; `H` is a `TLazyHold`, two integers: the engine that gave it, by a number no other
  engine in the process has, and its place in that engine's holds. Root `V` as any value before anything allocates.
  Holds belong to their engine: the next engine on the thread starts with none, and `LazyHeld` raises
  `EArgumentOutOfRangeException` for a hold its engine did not give, including `Default(TLazyHold)`. A deferred accessor property is refused with
  `EArgumentException`.
- With deferred set-up off (`SetLazySetup(False)`) every hold reads the property at the hold.
  `scripts/engine/lazy-hold-test.pas` exercises the contract.

## Sharing native bytes with a script

<!-- search: zero copy, buffer, binary data -->
A native object that keeps its bytes in a Pascal `TBytes`, such as a pixel surface its native code draws into, can give a script those bytes without a copy. `ExternalArrayBuffer(Bytes, V)` (`Goccia.TypedArrays`, on the engine's thread after `PrepareHost`) sets `V` to an ordinary fixed-length `ArrayBuffer` of the running realm whose bytes are `Bytes`' own memory: a view's write changes `Bytes`, and a native write shows in every view. The bytes never move, unlike an engine-allocated buffer's, whose cell a collection can move.

The buffer holds a reference to `Bytes` (its reference count), so the memory lives as long as either the embedder or the buffer holds it. The engine drops that reference when the buffer is collected, when it is detached, and when the engine ends. Keep the object that owns `Bytes` from replacing them while the buffer exists. `slice` and `structuredClone` copy the bytes, `resize` is refused as for any fixed-length buffer, and `transfer` copies them into an ordinary buffer and detaches this one. The bytes count against the engine's memory limit only as the embedder charged them (`THeapExternalCharge`); wrapping them charges nothing more. An empty `Bytes` gives an ordinary empty buffer. Past 1 GiB (`Goccia.Typed` `MAX_BUFFER_BYTES`, the limit a script's own `ArrayBuffer` allocation has too), it returns `False` with a `RangeError` pending and keeps nothing. While a native call through FFI holds the buffer's address, the bytes stay alive even if a callback detaches the buffer. A pointer field of an FFI struct refuses such a buffer, and a view of it, with a `TypeError`: the field would outlive the call that keeps the bytes alive. Access the bytes from the engine's thread only, or serialise every access across threads yourself: the engine treats the buffer as one no other thread touches, so one- and two-byte `Atomics` on its views update exactly their own bytes with plain loads and stores, not atomically.

```pascal
if not ExternalArrayBuffer(Surface.Pixels, V) then Exit(False);  // a RangeError is pending
PushRoot(V);
try
  Result := InjectGlobalBinding('pixels', RootAt(TempTop - 1));   // False: a TypeError is pending
finally
  PopRoots(1);
end;
```

## Reading a closure

<!-- search: inspect a function, captured variables, serialize a function -->
A host that runs a script function somewhere else, in another engine or on another thread, starts from the function's source and the values of the bindings it captured. `Goccia.VM` answers both for a script function, which is any function, arrow, method or class the engine compiled. They are inspection data for the host's own reconstruction, not all of a function's state: a method that uses `super` also has a home object, which the engine keeps apart from its captures.

- `ScriptFunctionTemplate(F)` is the function's template (`PFuncTemplate`, `Goccia.Instructions`), or `nil` when `F` is not a script function. A native function, a bound function, a proxy, a plain object and a primitive are not.
- `ClosureCaptureCount(F)` is the number of bindings it captured (its upvalues), or -1 when `F` is not a script function.
- `ClosureCaptureName(F, I)` is the name of the binding capture `I` is, such as `counter`. A name that starts with `%` is the engine's own: `%this` is an arrow's `this`, `%modcells` is a module's cell table, an `okModCells` object that gives no path to its cells, and `%modcache <slot>` is the cache of an import's value (the hole until a read of an `export const` fills it).
- `ClosureCaptureValue(F, I)` is capture `I`'s current value, which is what the function would read now. It is `VHole` while the binding is in its temporal dead zone.
- `ScriptFunctionSource(F, Text)` gives the source text `Function.prototype.toString` returns. It returns `False` for a built-in that a prelude wrote, which has no source.

A name or index outside the function's captures gives `''` and `undefined`. An index belongs to the template that compiled the function: pair each value with the name at the same index, and look a capture up by name, never by a position learnt from another compilation. A lazily compiled function keeps its indices and names through its first call. A function run from a bytecode file has its own compilation's, which the file stores ([Binary Format](bytecode-vm.md#binary-format)), and they can be in another order than a lazy function's from the same source. Each value is the binding's at the moment it is read.

These functions only read: they allocate nothing in the engine's heap and change nothing. Call them on the engine's thread while `F` is reachable. A capture's value is the binding's own value, and the collector moves strings as well as objects: root any value you keep before anything that can collect, and read it back from the root afterwards. The captures are upvalues only. A binding the function reaches through global lookup is not a capture: a property of the global object, or a top-level `let` that another Script declared. A top-level `let` of the function's own Script can be one. A host that needs the globals can scan a compiled template's instructions (`Goccia.Instructions`) for the global operations. A lazily compiled function that has not run yet (its template's `Lazy` is set) has no instructions until its first call. `scripts/engine/closure-capture-test.pas` exercises the contract.

```pascal
for I := 0 to ClosureCaptureCount(F) - 1 do
begin
  V := ClosureCaptureValue(F, I);
  if V = VHole then Continue;            // not initialised yet
  KeepCopy(ClosureCaptureName(F, I), V); // the host's own copy, made before anything collects
end;
```

## Further realms

<!-- search: several global objects, iframe, one engine many documents, second realm -->
`CreateHostRealm(R)` (`Goccia.HostAPI`, on the engine's thread after `PrepareHost`) gives the engine another realm for scripts that need a global object of their own beside the first one's, such as the documents of a page and its frames ([ADR 0395](adr/0395-a-further-realm-of-the-host-has-web-globals-of-its-own.md)). `R` is its index; the running realm stays the caller's:

```pascal
if not CreateHostRealm(R) then Exit(False);  // the exception is pending
Caller := CurRealm;
SwitchRealm(R);
try
  // GlobalObj is the new realm's: define its globals, compile and run its scripts
finally
  SwitchRealm(Caller);
end;
```

- **Its globals** are the language's and the host's web globals, each the realm's own: `console`, `URL`, `URLSearchParams`, the encoders, `atob`, `btoa`, `DOMException`, `structuredClone`, `queueMicrotask`, `performance`, events, `AbortController`, `Blob`, `File`, `Headers` and `Response`, and `ShadowRealm` where the first realm has it. It has no timers, no `fetch` and no `Goccia` object: a host that wants them defines them.
- **What stays the engine's.** Rejected promises of every realm go to the first one's `unhandledrejection` and `rejectionhandled`, so a further realm has no `onunhandledrejection`. Each realm gets its own copy of an imported JSON file; without `with { type: 'json' }` its objects have the first realm's prototypes, with it the importing realm's. `import.meta.resolve` is the first realm's function in every module, so a module of a further realm reaches the first one's `Function.prototype` through it.
- **A bare host** (`Engine.Bare`) has no web globals to give, and the call is a `TypeError`.
- **Calls cross realms by themselves.** A function runs in the realm it was made in, whoever calls it, and the caller's realm is back when it returns. Values pass between realms freely, so keep from a script what it must not reach.
- **Limits.** Making a realm charges no instruction to the run, and its set-up no time. One that does not fit under the memory limit is dropped, and the call throws the limit's `RangeError`. From then on the engine makes one only when there is room for it, so a script that keeps asking ends as with any other request the limit refuses.
- **Lifetime.** A realm lives until its engine ends, and an engine holds at most 127 further ones, those of `ShadowRealm` included. One more is a `RangeError`.

`scripts/engine/host-realms-test.pas` exercises the contract.

## Compiling code you do not run

A template lives as long as the engine: `ParseAndCompileModule` and `ParseAndCompile` (`Goccia.Eval`) register every template they make with the thread's list, and `EngineDone` frees the list, since a closure or a running frame can point at any of them. A host that compiles source only to read its bytecode, and never runs it, can give the templates back sooner. It takes `TemplateMark` (`Goccia.Instructions`) before the compile and calls `FreeTemplatesFrom(Mark)` once it has read the result. That frees the templates registered since the mark, as `EngineDone` would, and leaves every earlier one untouched.

The host must keep nothing made from those templates: no function, and no running frame. Between the mark and the release the thread must run no script and compile nothing else. A lazy compile of older code, `eval`, `Function`, an import or a prelude would register templates after the mark that live code then points at, and the release would free them. So take the mark right before the compile and release right after reading its result. Release marks in the reverse order you took them. A mark outside the list raises `EArgumentOutOfRangeException`. A lazy compile's release frees its stubs, but the source a lazy compile records (the whole source text, with its records) stays until the engine ends. So a host that will not run the code compiles eagerly, with `SetEagerCompile(True)` (`Goccia.Eval`) around the compile, and then the release gives back everything the compile made. `scripts/engine/free-templates-test.pas` exercises the contract.

## Asynchronous host work

<!-- search: async native function, return a promise, resolve it later or from another thread -->
Install a `TGocciaEmbedderWork` instance with `Engine.SetHostWork` before running code. Keep the
instance alive until it is removed with `SetHostWork(nil)` or the engine is destroyed. A bare
engine can use this hook as well.

- `HasPending` reports outstanding work such as a native request holding a JavaScript promise. It runs
  no script: the engine also asks when no limit is in force, and refuses such a use of a handle then.
- `Pump(TimeoutMs)` takes ready results and settles their promises on the engine thread. Zero
  means return immediately. A positive value bounds the wait for a wake from the work source.
  Return `False` with an engine exception pending when the pump stops the run.
- `Discard` drops outstanding requests and clears their temporary roots without executing guest
  code. The engine calls it when discarding pending work after failure, replacing the handler or
  ending the engine. It may release handles even then, and cannot start an entry or free the engine.
- `Mark` records the current request boundary. `DiscardFrom(Mark)` drops requests added after
  that boundary when an individual test times out, leaving earlier work in place.

Background producers send native data to the work source. Keep JavaScript values and promise
settlement on the engine thread. Root storage registered with `AddRoot` or `AddRootRange` follows
[the rule above](#rooting), even when the work source is detached
first: keep such slots in the engine owner's storage and clear them to `VUndefined` when releasing
their values.

The event loop checks deadlines and cancellation before and after the pump. Results a pump
delivers after the deadline passed are late: their promises settle, but their reactions do
not run, so a value derived from one never settles. While host work is pending, virtual
timers do not jump ahead: only a timer already due runs. In test mode a pump that returns
`False` fails the current test and the suite goes on, even when the failing request belongs
to work another test started. Idle pumps do not spend the instruction budget, and neither do timers that cannot
fire while host work waits. JavaScript callbacks and native work explicitly charged by the
host still spend it. The [event loop's order](architecture.md#synchronous-microtask-queue) and
[ADR 0195](adr/0195-the-event-loop-pumps-embedder-host-work-in-bounded-turns.md) describe the
scheduling.
