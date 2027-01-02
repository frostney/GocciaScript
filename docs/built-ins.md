# Built-in Objects

<!-- doc-length-limit: 1160 -->

*For contributors adding or modifying built-in objects, and for script authors looking up available APIs.*

## Executive Summary

- **Core vs runtime registration** — every realm gets the core language built-ins (Math, Object, Array, String, Number, RegExp, JSON, Symbol, Set, Map, Promise, Temporal, Intl, ArrayBuffer, SharedArrayBuffer, Atomics, TypedArrays, Proxy, Reflect, Iterator, DisposableStack, etc.) from `InitIntrinsics` in `Goccia.Engine`; the CLI host (`InstallHostGlobals` in `Goccia.HostAPI`) adds the runtime globals (Console, Performance, TextEncoder/TextDecoder, Blob, File, URL, fetch, Headers, Response, AbortController/AbortSignal, EventTarget/Event/CustomEvent) and the import-only `goccia:` runtime modules
- **Runtime opt-ins** — Testing, benchmarking, timers, sandbox modules and FFI are installed only by the hosts that ask for them
- **Goccia runtime modules** — Non-standard data-format APIs and SemVer are named-export-only modules (`goccia:csv`, `goccia:json5`, `goccia:jsonl`, `goccia:toml`, `goccia:tsv`, `goccia:yaml`, `goccia:semver`); use namespace imports for `CSV.parse(...)`-style call sites
- **Node-addressed modules** — `node:async_hooks` provides `AsyncLocalStorage` and `AsyncResource` at Node's own address, with engine-level async-context propagation; see [Async Context](built-ins-async-context.md)
- **Sandbox modules** — `GocciaRunner`'s sandbox mode, and an embedded engine with files in memory, install import-only `"fs"`, `"goccia"` and `"goccia:search"` modules for sandbox filesystem, shell/nested-execution access and file search; they are not globals
- **ECMAScript shims** — Legacy standard names such as global `parseInt`, `parseFloat`, `isNaN`, `isFinite`, `Date`, `__proto__`, and legacy getter/setter helpers are listed in Goccia.shims
- **Adding new built-ins** — See [Adding Built-in Types](adding-built-in-types.md) for the step-by-step recipe, and [Adding a `goccia:` Module](adding-host-modules.md) for a module
- **Always-present globals** — `globalThis` and `Goccia` namespace are registered after all built-ins

GocciaScript provides a set of built-in global objects that mirror JavaScript's standard library. Core language built-ins are implemented in the engine's Pascal units (`source/engine`) and in JavaScript preludes (`source/engine/prelude`) that the build compiles into the engine's prelude snapshot. Runtime globals and runtime modules are installed by the host, so each binary gets only the runtime surface it needs. Test assertions, benchmarks, timers, sandbox modules and FFI are runtime-level opt-ins.

## Registration System

Core language built-ins (Math, Object, Array, Number, JSON, Symbol, Set, Map, WeakSet, WeakMap, Promise, Temporal, Intl, ArrayBuffer, SharedArrayBuffer, Atomics, Proxy, Reflect, etc.) are always registered: `InitIntrinsics` in `Goccia.Engine` runs each built-in unit's initialization (`InitBuiltins`, `InitPromise`, `InitTypedArrays`, `InitTemporal`, `InitIntl`, ...) for every realm the engine creates.

Runtime globals (Console, Performance, TextEncoder/TextDecoder, Blob, File, URL, fetch, Headers, Response, AbortController/AbortSignal, EventTarget/Event/CustomEvent) are installed by the CLI host: `TGocciaEngine.InstallHost` calls `InstallHostGlobals` in `Goccia.HostAPI`, which runs the host preludes in `source/engine/prelude` (`console.js`, `url.js`, `web.js`, `events.js`, `fetch.js`, ...) on the realm. The same host installs the named-export-only Goccia modules for non-standard data-format APIs and SemVer: `goccia:csv`, `goccia:json5`, `goccia:jsonl`, `goccia:toml`, `goccia:tsv`, `goccia:yaml`, and `goccia:semver`. `GocciaRunner`, `GocciaREPL`, `GocciaTestRunner` and `GocciaBenchmarkRunner` all install it. `GocciaTestRunner` additionally calls `InstallTestingAPI`, which defines the global `describe`/`test`/`expect` and the `goccia:test` module, so it is the only binary with either; `GocciaBenchmarkRunner` calls `InstallBenchmarkAPI`, which registers `goccia:microbench`. See [Test Framework API](testing-api.md#availability-per-binary) for the per-binary table. `GocciaScriptLoaderBare` runs the bare host (`TGocciaEngine.Bare`): `print(...args)` and `Goccia`, without the console, web APIs, timers or `goccia:` modules. The dedicated `GocciaTest262Runner` installs its own conformance host instead (`Goccia.Test262`).

The timers (`source/engine/prelude/timers.js`) register the `setTimeout`, `clearTimeout`, `setInterval` and `clearInterval` globals plus the `goccia:timers` control module over a deterministic virtual timer queue: no timer waits on wall time, except in a host that [runs the engine in steps](running-in-steps.md), whose timers fire in real time. `TGocciaEngine.ExposeTimers` decides whether a script sees them; it is on by default. `GocciaBenchmarkRunner` and `GocciaScriptLoaderBare` turn it off, and so does `GocciaRunner` (and its sandbox mode's nested runs) without `--virtual-timers`, which also moves the script's clocks by what the timers wait ([Virtual timers](virtual-timers.md)). So of the CLI tools `GocciaTestRunner` and `GocciaREPL` always have the timer globals: the timers carry no ambient authority, but a scheduling surface is one a script does not otherwise get. Without them the queue still serves the host's own users, such as `AbortSignal.timeout`. See [Fake timers](testing-api.md#fake-timers) and [ADR 0113](adr/0113-deterministic-virtual-timer-queue.md). A timer's arguments convert as Web IDL's: a handler that is not a function converts as a string and is then a `TypeError`, as GocciaScript compiles no code from a string, after the timeout converts. The timeout converts once through `ToNumber`, so a BigInt or a Symbol is a `TypeError`. A negative or `NaN` timeout is 0, a fraction is truncated, and a timeout past 2^31 − 1 is 1 ms, as in Node and Bun, and for a finite timeout in Vitest's fake timers, where HTML's `long` would wrap it modulo 2^32 and then make a negative timeout 0 ([ADR 0384](adr/0384-a-timeout-past-the-long-range-is-1-ms.md)). `clearTimeout` and `clearInterval` convert their id as a `long`, so `"5"` clears timer 5 and a Symbol is a `TypeError`.

In sandbox mode, and in an engine with a [sandbox host's files](sandbox-host.md#an-engine-of-the-hosts-own), the host also runs `source/engine/prelude/sandbox.js` over the natives in `Goccia.Sandbox`. It registers sandbox capabilities as import-only runtime modules named `"fs"`, `"goccia"` and `"goccia:search"`; it does not create global `fs`, `$`, or `runScript` bindings.

FFI is not part of the default runtime. It needs the engine's `ffi` capability: `TGocciaEngine.InstallHost` installs the `FFI` global (`InstallFFI` in `Goccia.FFI`) when the engine's `Capabilities` grant it, which CLI tools do for `--allow-ffi[=<library>,...]` or `"allow-ffi"` in a config file's `permissions` block once the config is trusted, or accepted for one run with `-P` ([Config trust](permissions.md#config-trust)). See [Permissions](permissions.md).

`ShadowRealm` is a core language built-in but, like the Function constructor's dynamic-code capability, is exposed only on demand. Every realm builds `ShadowRealm` (`Goccia.ShadowRealm`), and the CLI host removes `globalThis.ShadowRealm` unless `--unsafe-shadowrealm` is passed or `"unsafe-shadowrealm": true` is set in config, because `ShadowRealm.prototype.evaluate` performs dynamic source evaluation and `ShadowRealm.prototype.importValue` imports modules into the child realm; `importValue` counts as a computed import, so it needs a `read` grant even for files inside the project ([Permissions](permissions.md#the-module-graph-exemption)). See [ADR 0073](adr/0073-opt-in-shadowrealm.md) and the [TC39 proposal table](language-tables.md#tc39-proposals).

The CLI host removes the global `eval` in every case (`prelude/host.js`, and `CLIRealmInit` in `Goccia.HostAPI` for later realms); only the conformance runner's own host leaves it in place. It removes the Annex B globals `escape` and `unescape` the same way unless `--compat-annex-b` is passed or `"compat-annex-b": true` is set in config ([Annex B](language.md#annex-b-web-browser-legacy-features)).

### Web API string arguments

A web API's string argument converts as Web IDL converts a `DOMString` or `USVString`: through ECMAScript's `ToString`, so `null` is `"null"`, a number or BigInt its digits and an object what its `toString` or `Symbol.toPrimitive` gives, while a Symbol, and an object that gives one (`Object(Symbol())`), is a `TypeError`, and the call adds, deletes, encodes or prints nothing. A `USVString` then has each lone surrogate replaced by U+FFFD. This holds for `URL`, its setters, `URL.parse` and `URL.canParse`, `URLSearchParams`, `atob`, `btoa`, `TextEncoder`, `TextDecoder`'s label, `Blob`, `File`, `Headers`, `Response`, `fetch`, `Event`, `EventTarget`'s listener methods, `DOMException` and the console's labels. The host preludes share one conversion (`shared.toDOMString` and `toUSVString`, from `modules.js`), captured before any script runs, so a script that replaces `String`, `String.prototype.toWellFormed` or `Symbol.prototype.toString` does not change it. A `ByteString` (a header's name and value, `Response`'s `statusText` and `fetch`'s method) converts through `fetch.js`'s own `byteString`, which then refuses a code unit above U+00FF.

A call's arguments convert in order, once each, so the first that fails to convert gives the error. An operation that requires arguments checks how many it was given after its receiver and before it converts any, and one that returns a promise (`fetch`) rejects the promise with any of these errors instead of throwing. A dictionary argument converts as Web IDL's dictionary: `undefined` and `null` are an empty one, any other value that is not an object is a `TypeError`, and each member is read once and converted before the next is read, in lexicographic order, with an inherited dictionary's members first. `Response`'s and `Response.json`'s init (`ResponseInit`) and `fetch`'s options (`RequestInit`) convert through one shared conversion (`shared.dictionary`, from `modules.js`); `TextDecoder`'s options, `EventTarget`'s listener options and the event constructors' init dictionaries read their members in the same order.

### Where the built-ins live

| Built-ins | Implementation |
|-----------|----------------|
| Object, Function, Array constructor, String, Number, Boolean, Symbol, Map, Set, error constructors, Math, `Math.pow` (over `Goccia.NumberExponentiation`), JSON object, `globalThis`, `parseInt` and the other global functions | `Goccia.Builtins` |
| Number formatting, Math extras, URI functions, `eval` | `Goccia.Builtins4` |
| BigInt, generators, `__proto__` | `Goccia.Builtins2` |
| `Symbol.for`, WeakMap, WeakSet, property descriptors, Proxy, Reflect | `Goccia.Builtins3`, with the object model in `Goccia.ObjModel` and weak entries in `Goccia.Weak` |
| `Array.prototype` and the Array statics | `Goccia.ArrayProto` |
| RegExp | `Goccia.RegExpV` over `Goccia.Regex`, patterns compiled by `Goccia.RegExp.Compiler`; the spec layer in `source/engine/prelude/regexp.js` |
| Promise and the microtask queue | `Goccia.Promise` |
| JSON | `Goccia.JSON` |
| Date | `Goccia.Date` |
| ArrayBuffer, TypedArrays, DataView | `Goccia.TypedArrays`, `Goccia.Typed` |
| SharedArrayBuffer, Atomics | `Goccia.Atomics`, `Goccia.Shared` |
| ShadowRealm | `Goccia.ShadowRealm` |
| Iterator helpers | `source/engine/prelude/iterhelpers.js` |
| Set methods, WeakRef, FinalizationRegistry, `Array.fromAsync`, groupBy, getOrInsert, Uint8Array base64/hex, legacy accessors | `source/engine/prelude/builtins5.js` |
| DisposableStack, AsyncDisposableStack, SuppressedError | `source/engine/prelude/disposal.js` |
| Temporal | `source/engine/prelude/temporal.js`, `Goccia.Temporal` |
| Intl | `source/engine/prelude/intl.js`, `Goccia.Intl` |
| Runtime globals and `goccia:` modules | the host preludes in `source/engine/prelude` (`console.js`, `web.js`, `url.js`, `events.js`, `fetch.js`, `json5.js`, `jsonl.js`, `delimited.js`, `datatree.js`, `semver.js`, `timers.js`, `asynchooks.js`, `vitest.js`, `sandbox.js`, `host.js`), installed by `Goccia.HostAPI` |
| Test and benchmark APIs | `source/engine/prelude/testing.js`, `source/engine/prelude/microbench.js` |
| FFI | `Goccia.FFI` |

## Adding a New Built-in

See [Adding a New Built-in Type](adding-built-in-types.md) for the complete step-by-step guide with code templates, GC considerations, and a checklist.

## Available Built-ins

### Console

Implements the [WHATWG Console Standard](https://developer.mozilla.org/en-US/docs/Web/API/console). **Not implemented:** `console.dirxml`, `console.profile`, `console.profileEnd`, `console.timeStamp`.

| Method | Description |
|--------|-------------|
| `console.log(...args)` | Output to stdout with space-separated values, after [format specifiers](#format-specifiers) in a first argument that is a string |
| `console.warn(...args)` | Output with "Warning:" prefix ([stderr](#console-streams)) |
| `console.error(...args)` | Output with "Error:" prefix ([stderr](#console-streams)) |
| `console.info(...args)` | Output with "Info:" prefix |
| `console.debug(...args)` | Output with "Debug:" prefix |
| `console.dir(obj)` | Display object properties |
| `console.assert(condition, ...args)` | Print if assertion fails: `Assertion failed:` and a space joined to a first argument that is a string, which is then formatted (`console.assert(false, "%s!", "a")` prints `Assertion failed: a!`), or `Assertion failed` before any other argument ([stderr](#console-streams)) |
| `console.count(label?)` | Increment and print named counter |
| `console.countReset(label?)` | Reset named counter |
| `console.time(label?)` | Start a named timer on `performance.now()`'s clock, which stands still in a [deterministic run](host-environment.md#deterministic-profile) |
| `console.timeEnd(label?)` | Stop timer and print elapsed time, to a thousandth of a millisecond |
| `console.timeLog(label?, ...args)` | Print elapsed time and then `args`, as `console.log` prints them but without format specifiers, without stopping timer |
| `console.clear()` | No-op (placeholder for terminal clearing) |
| `console.group(...label)` | Print `label` as `console.log` does, then increase indentation level |
| `console.groupCollapsed(...label)` | Same as `console.group` |
| `console.groupEnd()` | Decrease indentation level |
| `console.trace(...args)` | Print with "Trace:" prefix ([stderr](#console-streams)) |
| `console.table(data)` | Print data as `console.log` does |

**Value formatting:** Arguments are rendered the way Node's `util.inspect` renders them, and rendering runs none of their code: an accessor prints as `[Getter]`, `[Setter]` or `[Getter/Setter]` without being called, a proxy as its target without a trap, and a revoked one as `<Revoked Proxy>` ([ADR 0331](adr/0331-printing-a-value-runs-none-of-its-code.md)). An object prints after its class's name, as Node 24 names it, and naming it runs none of its code either ([ADR 0342](adr/0342-console-format-specifiers-and-class-names-run-none-of-the-values-code.md)): `A { x: 1 }`, `[Object: null prototype] {}`, a `Symbol.toStringTag` the name does not already hold in brackets after it (`T [Tag] {}`, `Object [Math] {}`, `MyArr(1) [Uint8Array] [ 0 ]`), and `Object <[Object: null prototype] {}> {}` for an object whose prototype has no class. The name is that of the first `constructor` data property up the object's chain holding a function whose `prototype` the object inherits from, read without calling an accessor, a script's own `Symbol.hasInstance` or a Proxy trap; a `Symbol.toStringTag` getter is not called, so the tag it would give is left out where Node prints it. A promise prints its state (`Promise { 1 }`, `Promise { <pending> }`, `Promise { <rejected> 3 }`), a `WeakMap` or `WeakSet` `{ <items unknown> }`, and a Map or Set iterator what is left in it, without stepping it (`[Map Iterator] { 2 }`, `[Map Entries] { [ 1, 'a' ] }`). A `URL` prints its parts, a `URLSearchParams` its pairs and a `Headers` its headers, as Node's own inspectors print them; a `Headers` prints each name lowercased, as it stores them, where Node keeps the case the name was first given in. Strings print as they are at the top level and quoted and escaped inside containers, as Node quotes them (`'a\nb'`, `"it's"`), and so does a key that is not an identifier of ASCII letters, digits and underscores (`{ 'a b': 1 }`, `['__proto__']` for an own `__proto__`). A `Date` prints as its ISO text or `Invalid Date`, a `RegExp` as its pattern, a boxed primitive as `[Number: 1]`, `[String: 'ab']` and the like, each by its internal slot, followed by its own enumerable properties in braces. An array prints a run of holes as `<2 empty items>`. An object met again inside itself prints `[Circular *1]`, and the outer object `<ref *1>`; that check comes before the depth's. Typed arrays print as `Uint8Array(2) [ 1, 2 ]` (and `Uint8Array(0) []` when empty, truncating after 100 items with `... N more items`), `ArrayBuffer` and `SharedArrayBuffer` print their hex bytes and `[byteLength]` (`(detached)` when detached, truncating after 100 bytes), and `DataView` prints `[byteLength]`, `[byteOffset]` and `[buffer]`. A function prints as `[Function: name]`, or `[Function (anonymous)]` when its name is empty, with `AsyncFunction`, `GeneratorFunction` or `AsyncGeneratorFunction` in place of `Function` for those kinds. A class prints as `[class K]` or `[class K extends B]`. An `Error` prints its `stack`, or `[name: message]` when the stack lists no frames; `[cause]` and an `AggregateError`'s `[errors]` follow it. A function, class or error then lists its own enumerable properties in braces: `[Function: f] { a: 1 }`, and an array lists them after its elements, as Node does: `[ 1, x: 2 ]`. Own enumerable symbol keys follow the string keys wherever own properties are printed, as `Symbol(description): value` with a control character, a single quote, a backslash or half of a surrogate pair in the description escaped: `{ a: 2, Symbol(s): 1 }`. A container or error holding a multi-line entry, such as another error's stack, puts each entry on its own line, indented by two spaces. Inside `console.group`, every line of a multi-line value is indented. Depth beyond `inspect-depth` levels (5 by default, at most 64) reads `[Object]`, `[Array]`, `[Set]`, `[Map]`, `[<TypedArray>]`, `[ArrayBuffer]`, `[SharedArrayBuffer]` or `[DataView]`, `[Date]` or `[Number]` for one with own properties, and an object's class and tag in brackets for any other with keys (`[A]`, `[Object: null prototype]`), as Node prints them. Test-assertion messages print a function or class as `[Function name]` ([Functions in failure messages](testing-api.md#functions-in-failure-messages)), and an error as its name and message without its stack ([Errors in failure messages](testing-api.md#errors-in-failure-messages)); they print accessors and proxies as above and keep their other forms.

**Output capture:** An embedder captures console lines through `TGocciaEngine.OnConsole` (see [Embedding — Console Output Capture](embedding.md#console-output-capture)).

Separately, the CLI hosts take `--log=<file>`, which writes every console call to the specified file in `[method] line` format while preserving normal stdout output.

#### Format specifiers

`log`, `info`, `debug`, `warn`, `error`, `trace`, `assert`, `group` and `groupCollapsed` apply the [Console Standard's format specifiers](https://console.spec.whatwg.org/#formatter) as Node 24's `util.format` does: a first argument that is a string and has more arguments after it has each specifier replaced by the next argument, and the arguments left over follow, each after a space. `dir`, `table` and `timeLog` print their arguments without specifiers.

| Specifier | Prints | Example | Output |
|-----------|--------|---------|--------|
| `%s` | a string as it is, a number with `-0` kept, a BigInt with its `n`, a function by its source text, an object as the console prints it one level deep | `console.log("%s:%s", "a", { b: { c: 1 } })` | `a:{ b: [Object] }` |
| `%d` | `Number` of the argument, a BigInt with its `n`, a symbol as `NaN` | `console.log("%d", "42")` | `42` |
| `%i` | `parseInt` of the argument, a BigInt with its `n` | `console.log("%i", "42.5px")` | `42` |
| `%f` | `parseFloat` of the argument | `console.log("%f", "1.5e3x")` | `1500` |
| `%o` | the argument as `util.inspect` prints it with `showHidden`, `showProxy` and depth 4: non-enumerable keys in brackets, a proxy as `Proxy [ target, handler ]` | `console.log("%o", [1])` | `[ 1, [length]: 1 ]` |
| `%O` | the argument as the console prints it | `console.log("%O", { a: 1 })` | `{ a: 1 }` |
| `%c` | nothing: it takes its argument, a CSS text a terminal does not apply | `console.log("%cred", "color: red")` | `red` |
| `%%` | one `%` | `console.log("100%% %s", "done")` | `100% done` |

The Console Standard defines `%s`, `%d`, `%i`, `%f`, `%o`, `%O` and `%c`; `%%` is Node's, and `%d` converts with `Number` as Node does, where the standard uses `parseInt`. A specifier without an argument left, a `%` at the end and a `%` before any other letter print as written: `console.log("%s %x %")` prints `%s %x %`. A first argument that is not a string prints as any other argument does, and its specifiers are not applied: `console.log(5, "%s", 1)` prints `5 %s 1`. Node's `%j` (JSON) is not supported, because `JSON.stringify` calls a value's `toJSON` and getters: `%j` prints as written.

No specifier runs the value's code ([ADR 0342](adr/0342-console-format-specifiers-and-class-names-run-none-of-the-values-code.md)). Where Node calls an object's own `toString` for `%s`, `%s` prints the object as the console prints it one level deep; where Node calls its own `valueOf`, `toString` or `Symbol.toPrimitive` for `%d`, `%i` or `%f`, the specifier prints `NaN`. A built-in conversion that answers from the value's internal slot is applied as Node applies it: `%d` of `new Number(3)` is `3`, `%s` of a typed array joins its elements (`1,2`) and `%s` of a `URL` prints its `href`. A conversion that would throw prints `NaN` or the console form instead of raising.

#### Console streams

When the console writes to the process itself, as `GocciaRunner` does outside sandbox mode, `warn`, `error`, `assert` and `trace` write to standard error, as in Node, and every other method that prints a line writes to standard output. Each line is flushed as it is logged, so a process reading a piped stdout or stderr gets it while the script runs, and with both streams on one pipe the lines keep their order. In a parallel run, such as `--multifile` sections or a directory on several workers, each worker writes its lines whole and one at a time, so none overwrites another's on any destination, a memfd included. A line whose write fails with an error (a closed or read-only descriptor, a full disk, a pipe whose reader has gone) is dropped and the script goes on; a signal the write raises other than SIGPIPE, such as SIGXFSZ past a file-size limit, keeps its default action. Where a host captures console output instead (`TGocciaEngine.OnConsole`, sandbox mode, `--output=json`), it receives every line with its method name and decides where it goes; sandbox mode prints the captured lines to stdout after the run.

### Math

Implements the [ECMAScript Math object](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Math). See [MDN Math reference](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Math) for the full API.

**Full standard compliance** — all standard constants and methods are available.

**The same result on every platform** — the transcendental functions, `cbrt` and `hypot` of two arguments come from `Goccia.FdLibm`, the engine's own port of fdlibm, and never from the platform's C library, so a script computes the same numbers on Linux, macOS, Windows and WebAssembly ([ADR 0323](adr/0323-every-target-computes-math-with-the-engine-s-own-ports.md)). fdlibm is also what V8's `Math` derives from. The results of most functions are V8's too, bit for bit; `cbrt`, `log10`, `hypot`, `**` and rarely `tanh` can differ in the last bit, and `cosh` and `sinh` between 709.78 and their overflow at 710.48.

**`Math.pow` and `**`** — both compute ES2026 §6.1.6.1.3 `Number::exponentiate` through one function, `NumberExponentiation` (`Goccia.NumberExponentiation`). The cases ECMAScript fixes come first: a NaN exponent, and a base of magnitude 1 with an infinite exponent, give `NaN`. For a positive finite base, `x ** 0.5` is `Math.sqrt(x)`, correctly rounded. `x ** -1` is the correctly rounded `1 / x`, which a `pow` within one ULP misses for about one base in a thousand; for a base of magnitude 2^1022 or more, whose reciprocal is subnormal or the smallest normal, it is rounded in integer arithmetic. Every other exponent goes through a port of the `pow` of Arm's optimized-routines (the algorithm of glibc and musl), within 0.54 ULP of the exact value. FPC's i386 builds compute doubles in SSE2, so a product or quotient rounds once there too ([ADR 0191](adr/0191-fpc-i386-builds-compute-doubles-in-sse2.md)).

**Extras:**

| Method | Description |
|--------|-------------|
| `Math.clamp(x, min, max)` | Clamp to range (Stage 2 [proposal-math-clamp](https://github.com/tc39/proposal-math-clamp)) |
| `Math.f16round(x)` | Nearest 16-bit float |
| `Math.sumPrecise(iterable)` | Precise sum via exact finite accumulation and final double rounding. Throws `TypeError` for non-iterable or non-number elements. Empty iterable returns `-0`. Mixed `±Infinity` returns `NaN`. |

### Data Formats (JSON, JSON5, YAML, JSONL, CSV, TSV, TOML)

JSON is the standard ECMAScript global. JSON5, YAML, JSONL, CSV, TSV, and TOML are import-only Goccia runtime modules with named exports and no default export. See [Data Format Built-ins](built-ins-data-formats.md) for the complete JSON and Goccia data-format module API reference.

### Object

Implements the [ECMAScript Object](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Object). See [MDN Object reference](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Object) for the full API.

**Full standard compliance** — all standard static methods and prototype methods are available.

**GocciaScript-specific behavior:** `Object.hasOwn` supports class values and checks static properties (not private fields).

### Array

Implements the [ECMAScript Array](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Array).

**Static methods:**

| Method | Description |
|--------|-------------|
| `Array.isArray(value)` | Check if value is an array |
| `Array.from(iterable, mapFn?)` | Create array from iterable (array or string) with optional map |
| `Array.fromAsync(asyncItems [, mapfn [, thisArg]])` | Returns a Promise that resolves to an Array. Tries `[Symbol.asyncIterator]` first, falls back to `[Symbol.iterator]`, then array-like. Each value is awaited (Promise-aware via synchronous microtask drain). |
| `Array.of(...items)` | Create array from arguments |

**Prototype methods** (`Goccia.ArrayProto`):

| Method | Description |
|--------|-------------|
| `map(callback)` | Transform each element |
| `filter(callback)` | Filter elements by predicate |
| `reduce(callback, initial?)` | Reduce to single value |
| `reduceRight(callback, initial?)` | Reduce to single value from right to left |
| `forEach(callback)` | Execute callback for each element |
| `some(callback)` | Test if any element passes |
| `every(callback)` | Test if all elements pass |
| `flat(depth?)` | Flatten nested arrays |
| `flatMap(callback)` | Map then flatten one level |
| `find(callback)` | Find first matching element |
| `findIndex(callback)` | Find index of first match |
| `findLast(callback)` | Find last matching element |
| `findLastIndex(callback)` | Find index of last match |
| `indexOf(value, fromIndex?)` | Find index of value |
| `lastIndexOf(value, fromIndex?)` | Find last index of value |
| `includes(value, fromIndex?)` | Check if array contains value |
| `join(separator?)` | Join elements into string |
| `toString()` | Returns comma-separated string (delegates to `join()`) |
| `toLocaleString(locales?, options?)` | Join element locale strings |
| `concat(...arrays)` | Concatenate arrays |
| `slice(start?, end?)` | Extract a section |
| `push(...items)` | Add to end (mutating) |
| `pop()` | Remove from end (mutating) |
| `shift()` | Remove from start (mutating) |
| `unshift(...items)` | Add to start (mutating) |
| `sort(compareFn?)` | Sort in place (mutating) |
| `splice(start, deleteCount?, ...items)` | Add/remove elements (mutating) |
| `reverse()` | Reverse in place (mutating) |
| `fill(value, start?, end?)` | Fill with value (mutating) |
| `at(index)` | Access element (supports negative index) |
| `toReversed()` | Non-mutating reverse |
| `toSorted(compareFn?)` | Non-mutating sort |
| `with(index, value)` | Non-mutating element replacement |
| `copyWithin(target, start, end?)` | Copy within array (mutating) |
| `toSpliced(start, deleteCount?, ...items)` | Non-mutating splice |
| `values()` | Returns an iterator over values |
| `keys()` | Returns an iterator over indices |
| `entries()` | Returns an iterator over `[index, value]` pairs |
| `[Symbol.iterator]()` | Returns a values iterator (same as `values()`) |

### Number

Implements the [ECMAScript Number](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Number). See [MDN Number reference](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Number) for the full API.

**Full standard compliance** — all standard static methods, constants, and prototype methods are available.

**Default guidance:** Prefer `Number.parseInt`, `Number.parseFloat`, `Number.isNaN`, and `Number.isFinite` in new code. The legacy global names are listed as shims for ECMAScript compatibility; `Number.parseInt` and `Number.parseFloat` are the same function objects as the global `parseInt` and `parseFloat` (ES2026 §21.1.2.12, §21.1.2.13), while the global `isNaN` and `isFinite` keep the standard global coercion behavior.

### BigInt

Implements [ECMAScript BigInt](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/BigInt). See [MDN BigInt reference](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/BigInt) for the full API.

**Related:** `BigInt64Array` and `BigUint64Array` are implemented — see [Binary Data Built-ins](built-ins-binary-data.md).

### String

Implements the [ECMAScript String](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/String).

String constructor available as `String()`.

**Static methods:**

| Method | Description |
|--------|-------------|
| `String.fromCharCode(...codes)` | Create string from UTF-16 code units |
| `String.fromCodePoint(...codePoints)` | Create string from Unicode code points |
| `String.raw(template, ...substitutions)` | Create string from raw template strings (escape sequences not processed) |

String prototype methods are implemented on string values:

`charAt`, `charCodeAt`, `codePointAt`, `indexOf`, `lastIndexOf`, `includes`, `startsWith`, `endsWith`, `slice`, `substring`, `toLowerCase`, `toUpperCase`, `toLocaleLowerCase`, `toLocaleUpperCase`, `trim`, `trimStart`, `trimEnd`, `repeat`, `replace`, `replaceAll`, `split`, `match`, `matchAll`, `search`, `padStart`, `padEnd`, `concat`, `at`, `localeCompare`, `normalize`, `isWellFormed`, `toWellFormed`, `[Symbol.iterator]`

`replace`, `replaceAll`, `split`, `match`, `matchAll`, and `search` also honor custom objects implementing the corresponding `Symbol.replace`, `Symbol.split`, `Symbol.match`, `Symbol.matchAll`, or `Symbol.search` hooks.

`indexOf`, `lastIndexOf`, `includes`, and `split`, `replace`, and `replaceAll` with a string to search for find their matches in time proportional to the lengths of the text and the search string, also when both repeat the same characters.

`[Symbol.iterator]()` returns an iterator that yields individual characters.

### RegExp

Implements the [ECMAScript RegExp](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/RegExp) including modifiers, duplicate named groups, and `RegExp.escape`.

RegExp is available as both `RegExp()` and `new RegExp()`. Regex literals (`/pattern/flags`) are also supported. Calling `RegExp(existingRegExp)` without `new` and without an explicit `flags` argument returns the original regex object; `new RegExp(existingRegExp)` clones it.

**Supported flags:** `d`, `g`, `i`, `m`, `s`, `u`, `v`, `y`

**Constructor properties:**

| Property | Description |
|----------|-------------|
| `source` | Normalized pattern source |
| `flags` | Canonicalized flags string (sorted: `dgimsuvy`) |
| `lastIndex` | Current match position for `g`/`y` regexes |
| `global` | `true` when the `g` flag is present |
| `ignoreCase` | `true` when the `i` flag is present |
| `multiline` | `true` when the `m` flag is present |
| `dotAll` | `true` when the `s` flag is present |
| `unicode` | `true` when the `u` flag is present |
| `sticky` | `true` when the `y` flag is present |
| `unicodeSets` | `true` when the `v` flag is present |
| `hasIndices` | `true` when the `d` flag is present |

**Static methods:**

| Method | Description |
|--------|-------------|
| `escape(string)` | Returns a string with all regex-significant characters escaped so the result can be safely interpolated into a pattern. Implements `RegExp.escape`. Syntax characters are backslash-escaped; ClassSet-reserved punctuators, whitespace, and line terminators are hex-encoded (`\xHH` / `\uHHHH`). A leading digit or ASCII letter is also hex-encoded to prevent ambiguity with backreferences. |
| `RegExp[Symbol.species]` | Accessor returning the receiver constructor (`this`) for subclass-aware species lookup |

**Prototype methods:**

| Method | Description |
|--------|-------------|
| `exec(string)` | Returns a match array with capture groups, `index`, `input`, and `groups`, or `null` |
| `test(string)` | Returns `true` if the regex matches |
| `toString()` | Returns `/pattern/flags` |
| `[Symbol.match](string)` | Matching hook used by `String.prototype.match()` |
| `[Symbol.matchAll](string)` | Match-all hook used by `String.prototype.matchAll()` |
| `[Symbol.replace](string, replaceValue)` | Replacement hook used by `String.prototype.replace()` and `replaceAll()` |
| `[Symbol.search](string)` | Search hook used by `String.prototype.search()` |
| `[Symbol.split](string, limit?)` | Split hook used by `String.prototype.split()` |

**Behavior notes:**

- **Inline modifier groups** (`(?ims-ims:...)`) are supported per the RegExp Modifiers specification. Only `i` (ignoreCase), `m` (multiline), and `s` (dotAll) are valid modifier flags. The colon form is required — bare `(?ims)` without `:` is a `SyntaxError`. Duplicate flags and flags appearing in both enable and disable sections are rejected. Modifiers are scoped to the group body; outer flags are unaffected.
- **Named capture groups** (`(?<name>...)`) are supported. Group names must use valid identifier-name code points. Match results include a `groups` property (an object with `null` prototype) mapping group names to matched strings. Non-participating named groups are `undefined`. When no named groups exist, `groups` is `undefined`.
- **Duplicate named capture groups:** the same group name may appear in different alternatives of a disjunction (`|`). For example, `/(?<year>\d{4})-\d{2}|\d{2}-(?<year>\d{4})/`. The `groups` property on the match result returns the value from whichever alternative participated; non-participating duplicates are `undefined`. Using the same name in the same alternative (where both groups could participate) is a `SyntaxError`.
- **Named backreferences** (`\k<name>`) reference a previously captured named group within the same pattern. With duplicate named capture groups, `\k<name>` resolves to the group with that name in the same alternative branch.
- **Compile cost:** compiling a pattern takes time linear in its length, also with tens of thousands of alternatives, named groups, loops or empty groups, except as this paragraph says. The passes that then improve the program, such as dropping a loop's check for empty iterations or sorting the literals of an alternation by length, are linear in the program's length. A run of single-character alternatives such as `a|b|c` compiles to one character class, like `[abc]`, in `m log m` time in its number of character ranges `m` (for example, `[a-z0-9]` has two ranges and `\p{L}` has hundreds), and so does a class whose characters are written out of order. `--` and `&&` between sets of `\q{…}` strings take `n log n` comparisons in the number of strings `n`, and comparing two strings of the same length can read both to the end. A class nested in another with `--`, `&&` or `[^…]` around it is gone over once more for each such level, and its strings once more for each class around it, sorted again where there is an operator. The same nesting limit bounds both. A name is looked up in a hash map. Duplicate named groups are checked for sharing an alternative (ES2026 §22.2.1.1 `MightBothParticipate`) by walking the tree of groups and alternatives once per name, not by comparing every pair, so that check also grows with how deeply the groups nest. The compiler copies the body of a quantified group, and of a lookbehind, once for each quantifier or lookbehind around it, so that cost grows with the depth of nesting too. The 1,024-level nesting limit bounds both. The compiled program can still grow faster than the source: a counted quantifier repeats its body, and `\k<name>` to a name that many groups share tries each of them.
- Replacement strings in `replace()` and `replaceAll()` support `$$`, `$&`, the pre-match token `$` followed by a backtick, `$'`, numeric captures such as `$1`, and **named group references** `$<name>` for regex matches with named groups. An unmatched `$<name>` produces an empty string when named groups exist; `$<` without a closing `>` is literal.
- When the replacer is a function and named groups are present, the `groups` object is passed as the last argument after `input`.
- RegExp prototype symbol methods accept RegExp protocol objects with a callable `exec` method, while `exec()` and `test()` still require real RegExp instances.
- `String.prototype.match`, `matchAll`, `replace`, `replaceAll`, `search`, and `split` dispatch through the corresponding well-known symbol hooks, so custom protocol objects work as expected.
- `matchAll()` returns a lazy iterator that advances matches on demand per the specification.
- The `u` flag enables Unicode-aware pattern matching. Unicode property escapes (`\p{Letter}`, `\P{ASCII}`, etc.) are matched against Unicode code point range tables. Unicode code point escapes (`\u{41}`, `\u{1F600}`) match the code point, a surrogate pair in the UTF-16 subject. Supported: General_Category values by long or short name (`Letter`/`L`, `Nonspacing_Mark`/`Mn`), bare or as `General_Category=`/`gc=`; binary properties such as `ASCII`, `Alphabetic`, `Emoji` and `White_Space`; and `Script=`/`sc=` and `Script_Extensions=`/`scx=` values (`\p{sc=Greek}`). Unknown names throw `SyntaxError`. With `i`, Unicode-aware matching uses Unicode simple case folding, including single-code-point folds such as `ſ` to `s`, `K` to `k`, and `ẞ` to `ß`; it does not use full multi-code-point expansions such as `ß` to `ss`. Under the `u` flag `AdvanceStringIndex` steps over a surrogate pair as one code point (ES2026 §22.2.7.3).
- The `v` flag (Unicode sets) is accepted and exposed through `.flags` and `.unicodeSets`. The `u` and `v` flags are mutually exclusive. Under `v`, classes support nesting, difference (`[\p{L}--[a-z]]`), intersection (`&&`), string literals (`\q{abc|d}`), and properties of strings such as `\p{RGI_Emoji}`, which match multi-code-point sequences. A class with strings tries them longest first, then its single characters, then the empty string when it holds one (`[\q{ab|}]` matches `""` where `ab` does not fit). Class syntax follows ECMA-262's `ClassSetExpression` grammar: `&&` and `--` join single operands (a character, a nested class, `\q{…}`, or an escape such as `\p{L}`), so a range or a run of characters goes in a nested class (`[[a-z]--[aeiou]]`), and a class mixing `&&` with `--` or with a union is a `SyntaxError`. In a class and inside `\q{…}`, an unescaped `( ) [ ] { } / - \ |` or a doubled punctuator such as `&&` or `!!` is a `SyntaxError`; escapes inside `\q{…}` mean what they mean elsewhere in the class (`\q{\x41}` is `A`). A negated class whose contents may contain strings (`[^\q{ab}]`, `[^\q{}]`) is a `SyntaxError`, decided from the syntax as the specification's MayContainStrings does. With `v` and `i` together, each operand is simple-case-folded before a union, difference, intersection or complement takes it (MaybeSimpleCaseFolding), and a complement holds only characters that fold to themselves: `[\p{Any}--\q{\u212A}]` does not match `k` (U+212A KELVIN SIGN folds to `k`), and `\P{ASCII}` does not match `ſ`, which folds to `s`. A lone General_Category value such as `\p{Lu}` folds like `\p{gc=Lu}`, as [ecma262 issue #4006](https://github.com/tc39/ecma262/issues/4006) proposes.
- The `d` flag (indices) is accepted and exposed through `.flags` and `.hasIndices`. Match arrays include `indices` entries as UTF-16 code unit `[start, end]` pairs, plus `indices.groups` for named captures.

### Global Constants, Functions, and Error Constructors

These core constants, functions, and error constructors are always registered (not flag-gated), mostly by `Goccia.Builtins` and `Goccia.Builtins4`. The host can add more globals or namespace properties.

**Constants:** `undefined`, `NaN`, `Infinity`, `globalThis`

`globalThis` is the realm's global object, which holds the global bindings as its properties. It includes a self-referential `globalThis` property (`globalThis.globalThis === globalThis`). A global the host adds is a property of that object, so enumeration and property access see it at once. Web platform operations and attributes on the global scope (`atob`, `btoa`, `structuredClone`, `queueMicrotask`, `reportError`, `fetch`, `performance`, `onerror`, `onunhandledrejection`, `onrejectionhandled`, and the four timers where exposed) are enumerable own properties of `globalThis`, while ECMAScript built-ins, Web IDL interface objects, and `console` stay non-enumerable ([ADR 0293](adr/0293-web-platform-global-operations-and-attributes-are-enumerable.md)).

**`Goccia` object:**

A `const` global providing engine metadata and Goccia-owned utility APIs:

| Property | Type | Description |
|----------|------|-------------|
| `version` | `string` | Semver version from the latest git tag (e.g., `"0.2.0"`), or tag + `-dev` suffix if there are commits after the tag (e.g., `"0.2.0-dev"`) |
| `commit` | `string` | Short git commit hash (e.g., `"a1b2c3d"`) |
| `build` | `object` | Compile-time platform information (see below) |
| `spec` | `object` | ES specification features implemented by GocciaScript, keyed by year (e.g., `"2015"`, `"2025"`), plus a `"whatwg"` key. Each key maps to an array of `{ name, link }` entries. |
| `proposal` | `object` | Selected TC39 proposals implemented by GocciaScript, keyed by stage (e.g., `"stage-4"`, `"stage-2.7"`, `"stage-1"` — fractional stage keys occur). Each represented stage maps to an array of `{ name, link }` entries; use the language tables for the complete implemented proposal surface. |
| `runtimeGlobals` | `string[]` | Names of runtime globals the host installed: `Blob`, `File`, `EventTarget`, `Event`, `CustomEvent`, `ErrorEvent`, `PromiseRejectionEvent`, `AbortController`, `AbortSignal` and `reportError`, plus the timer functions when they are exposed and `TestAssertions` in `GocciaTestRunner`. Not a complete list: `console`, `performance`, `fetch`, `URL`, `FFI` and other runtime globals are missing ([#1277](https://github.com/frostney/GocciaScript/issues/1277)). Empty in `GocciaScriptLoaderBare`. Import-only `goccia:` modules are not listed as globals. |
| `shims` | `string[]` | Names of the ECMAScript shims (see below) |
| `gc` | `function` | Trigger a full garbage collection (the nursery, then the old space). Returns `undefined`. Also exposes read-only `gc.bytesAllocated` (approximate GC heap size in bytes), `gc.maxBytes` (active ceiling; defaults to half of the memory available to the process (the smallest memory limit of its Linux cgroup and the cgroups above it, else physical memory, read once per process) capped at 8 GB on 64-bit or 700 MB on 32-bit, overridable via `--max-memory`) and `gc.suggestedMaxBytes`. The ceiling also counts the property keys, symbols and shapes the engine keeps outside the heap, and an allocation whose size the script chose (an `ArrayBuffer`'s bytes, an array's elements, a built string) that does not fit is a catchable `RangeError` before it is made. When a full collection leaves more live than the ceiling, the next loop back edge or call throws a catchable `RangeError`; eight such refusals in a row that free nothing end the run with a fatal error (`MemoryLimitError` in GocciaRunner's JSON report). See [Garbage Collector](garbage-collector.md). |

**Goccia.shims**

Goccia.shims lists the names of the legacy surfaces the engine treats as shims. These shims are active by default and are part of the ECMAScript conformance track, not a recommendation for new userland code. When a legacy ECMAScript global or prototype surface has a newer JavaScript spelling, the older surface should live here as a shim over the newer implementation. A new Annex B surface, such as `escape` and `unescape`, goes behind the off-by-default `--compat-annex-b` flag rather than into this default list, while the Annex B shims that already ship stay on. See [ADR 0177](adr/0177-annex-b-is-part-of-the-test262-conformance-target.md).

Current default shims:

| Shim name | Installed surface | Implementation |
|-----------|-------------------|------------------------|
| `btoa` | `globalThis.btoa` | `source/engine/prelude/web.js`, over `Uint8Array.prototype.toBase64` |
| `atob` | `globalThis.atob` | `source/engine/prelude/web.js`, over `Uint8Array.fromBase64` |
| `parseInt` | `globalThis.parseInt` | `Goccia.Builtins`; the same function as `Number.parseInt` |
| `parseFloat` | `globalThis.parseFloat` | `Goccia.Builtins`; the same function as `Number.parseFloat` |
| `isNaN` | `globalThis.isNaN` | `Goccia.Builtins`: `Number.isNaN(Number(value))` |
| `isFinite` | `globalThis.isFinite` | `Goccia.Builtins`: `Number.isFinite(Number(value))` |
| `Date` | `globalThis.Date` | `Goccia.Date`, ES2026 §21.4 |
| `numberArrayToLocaleString` | `Number.prototype.toLocaleString`, `Array.prototype.toLocaleString` | `Intl.NumberFormat` (`source/engine/prelude/intl.js`); `Array.prototype.toLocaleString` calls each element's `toLocaleString` |
| `hasOwnProperty` | `Object.prototype.hasOwnProperty` | `Goccia.ObjModel`, as `Object.hasOwn` |
| `__proto__` | `Object.prototype.__proto__` | `Goccia.Builtins2`, ES2026 §20.1.3.8 |
| `defineGetter` | `Object.prototype.__defineGetter__` | `source/engine/prelude/builtins5.js`, an `Object.defineProperty` accessor descriptor |
| `defineSetter` | `Object.prototype.__defineSetter__` | `source/engine/prelude/builtins5.js`, an `Object.defineProperty` accessor descriptor |
| `lookupGetter` | `Object.prototype.__lookupGetter__` | `source/engine/prelude/builtins5.js`, a prototype-chain descriptor lookup |
| `lookupSetter` | `Object.prototype.__lookupSetter__` | `source/engine/prelude/builtins5.js`, a prototype-chain descriptor lookup |

**`Goccia.build`**

`Goccia.build` exposes compile-time platform information, mirroring `Deno.build`:

| Property | Type | Description |
|----------|------|-------------|
| `os` | `string` | Operating system: `"darwin"`, `"linux"`, `"windows"`, `"freebsd"`, `"netbsd"`, `"openbsd"`, `"android"`, `"aix"`, `"solaris"`, or `"unknown"` |
| `arch` | `string` | Processor architecture: `"x86_64"`, `"aarch64"`, `"x86"`, `"arm"`, `"powerpc64"`, `"powerpc"`, or `"unknown"` |
| `date` | `string` | Build date in `YYYY-MM-DD` format (e.g., `"2026-04-20"`) |
| `gcStress` | `boolean` | `true` while the engine runs under `--gc-stress`, `--gc-verify` or `GOCCIA_GC_VERIFY`, `false` otherwise ([Tooling](contributing/tooling.md#gc-stress), [ADR 0241](adr/0241-goccia-build-gcstress-follows-the-run-time-switches.md)). Tests read it to shrink or skip cases whose cost grows with the live heap times the number of collections |

**`goccia:semver` module**

The SemVer 2.0.0 API is provided by the CLI host as the named-export-only module `goccia:semver` (`source/engine/prelude/semver.js` over lwpt's `semver` package, which `Goccia.HostSemver` binds). It is not part of the bare host, not a property of `Goccia`, and not installed as a global. Use either named imports or a namespace import:

```javascript
import { valid, SemVer } from "goccia:semver";
import * as semver from "goccia:semver";
```

There is no default export. The module exposes an API modeled after the main `node-semver` export plus its documented module-group aliases:

| Property | Type | Description |
|----------|------|-------------|
| `SEMVER_SPEC_VERSION` | `string` | Always `"2.0.0"` |
| `RELEASE_TYPES` | `string[]` | `["major", "premajor", "minor", "preminor", "patch", "prepatch", "prerelease"]` |
| `SemVer` | `function` | Constructor for parsed semantic versions |
| `Comparator` | `function` | Constructor for comparator objects |
| `Range` | `function` | Constructor for range objects |
| `classes` | `object` | Aliases for `SemVer`, `Comparator`, and `Range` matching the documented `node-semver` class module groups |
| `functions` | `object` | Aliases for the documented function-level exports (`valid`, `clean`, `compare`, `inc`, etc.) |
| `ranges` | `object` | Aliases for the documented range helpers (`gtr`, `ltr`, `maxSatisfying`, `valid`, etc.) |

Results are those of `node-semver` 7.8.6, with these differences: a range with a number too large for `node-semver` is refused where `node-semver` may read only some of its digits, numeric prerelease identifiers compare exactly at any size, and the message for some malformed ranges is worded differently.

Top-level methods follow `node-semver` naming and nullability conventions. The currently exposed main-export surface is:

`valid`, `clean`, `parse`, `inc`, `prerelease`, `major`, `minor`, `patch`, `intersects`, `gt`, `gte`, `lt`, `lte`, `eq`, `neq`, `cmp`, `compare`, `rcompare`, `compareBuild`, `compareLoose`, `diff`, `sort`, `rsort`, `validRange`, `satisfies`, `maxSatisfying`, `minSatisfying`, `minVersion`, `gtr`, `ltr`, `outside`, `simplifyRange`, `subset`, `toComparators`, `coerce`.

The constructor-backed objects mirror the `node-semver` public fields and core instance methods:

| Constructor | Instance fields | Instance methods |
|-------------|-----------------|------------------|
| `new semver.SemVer(version, options?)` | `raw`, `version`, `major`, `minor`, `patch`, `prerelease`, `build`, `options`, `loose`, `includePrerelease` | `format()`, `toString()`, `compare(other)`, `compareMain(other)`, `comparePre(other)`, `compareBuild(other)`, `inc(releaseType, identifier?, identifierBase?)` |
| `new semver.Comparator(comparator, options?)`, `semver.Comparator.ANY` | `operator`, `semver`, `value`, `options`, `loose` | `toString()`, `test(version)`, `intersects(other, options?)` |
| `new semver.Range(range, options?)` | `raw`, `range`, `set`, `options`, `loose`, `includePrerelease` | `format()`, `toString()`, `test(version)`, `intersects(other, options?)` |

**Global functions:**

| Function | Description |
|----------|-------------|
| `queueMicrotask(callback)` | Enqueue a callback to run as a microtask. Throws `TypeError` if the argument is not callable. |
| `structuredClone(value, options?)` | Deep-clone a value using the structured clone algorithm; `options.transfer` lists `ArrayBuffer`s to transfer. Handles objects, arrays, `Map`, `Set`, errors, `DOMException`, `ArrayBuffer`, `SharedArrayBuffer`, typed arrays, `DataView`, `Date`, `RegExp`, primitive wrapper objects, and circular references. An error carries its name, message and stack, and its `cause` when it has an own data property `cause` (cloned, and defined non-enumerable on the clone, as browsers do) — the property walk does not run for errors, so its other own properties are dropped (including `AggregateError.errors`). The name is the value of the error's `name` property, compared without converting it: one of the seven standard names as a string gives that error type, and any other value, such as an object whose `toString` returns one of them, gives a plain `Error`. The message is the error's own `message` data property converted to a string, so a Symbol there throws a `TypeError`; an error with no own `message`, or with an accessor there, clones without one, and the getter is not called. Both follow the HTML algorithm. The stack is the error's own `stack` data property when that holds a string, where the engine writes it, and the empty string otherwise, what `Error.prototype`'s `stack` getter gives an error with no own stack; a getter a script put there is not called, and neither is one on a `DOMException`. Throws `DOMException` with name `"DataCloneError"` (code 25) for non-cloneable values (functions, symbols, `Proxy`, and any other object with internal state, such as `WeakMap`, `Promise`, iterators, generators and `URL`). A `Blob` or `File` clones as a new one with a copy of its bytes and its `type`, and a File its `name` and `lastModified`. |
| `btoa(data)` | Encode a binary string (each character code ≤ U+00FF) to base64. Throws `DOMException` with name `"InvalidCharacterError"` (code 5) if any character code exceeds U+00FF. |
| `atob(data)` | Decode a base64 string to a binary string. Uses WHATWG forgiving-base64-decode: strips ASCII whitespace, tolerates missing `=` padding. Throws `DOMException` with name `"InvalidCharacterError"` (code 5) for invalid base64 input. |
| `encodeURI(uriString)` | Encode a complete URI, preserving reserved characters (`;/?:@&=+$,#`) and unreserved characters. Multi-byte characters are UTF-8 encoded. Throws `URIError` for lone surrogates. |
| `decodeURI(encodedURI)` | Decode a percent-encoded URI. Does **not** decode reserved characters (`%3B`, `%2F`, etc.). Throws `URIError` for malformed percent sequences or invalid UTF-8. |
| `encodeURIComponent(uriComponent)` | Encode a URI component. Only unreserved characters (`A-Z a-z 0-9 - _ . ! ~ * ' ( )`) are preserved. Throws `URIError` for lone surrogates. |
| `decodeURIComponent(encodedURIComponent)` | Decode a percent-encoded URI component. Decodes all percent sequences including reserved characters. Throws `URIError` for malformed percent sequences or invalid UTF-8. |

`queueMicrotask` shares the same microtask queue used by Promise reactions. Callbacks run after the current synchronous code completes but before the engine returns control. If a callback throws, the error is surfaced as an uncaught host callback error.

`structuredClone` creates a deep copy following the HTML spec's structured clone algorithm. Primitives are returned as-is. Objects, arrays, Maps, and Sets are recursively cloned. A cloned object is an ordinary object whose prototype is the current realm's `Object.prototype`, whatever prototype the source had (a class instance or a `null`-prototype object included), so only own data survives. Circular references and shared references within the object graph are preserved (the same cloned object is reused). Each value with an internal slot the algorithm lists is rebuilt as the same kind in the current realm, without its own properties and with the realm's standard prototype rather than the source's:

- a `Date` keeps its time value, and a `RegExp` its source and flags (its `lastIndex` starts at 0);
- a `Number`, `String`, `Boolean` or `BigInt` wrapper object keeps its primitive;
- a typed array or `DataView` keeps its kind, byte offset and length. Its buffer is cloned through the same memory as everything else, so views over one buffer still share one cloned buffer, and a view that tracks a resizable buffer's length keeps tracking the clone's. A resizable `ArrayBuffer` stays resizable with the same maximum length;
- a `DOMException` keeps the name and message it was constructed with, whatever own `name` or `message` property a script defined on it;
- a `Blob` keeps a copy of its bytes and its `type`, and a `File` its `name` and `lastModified` too. It is built through the realm's own interface, so it clones after a script deletes the global `Blob` or `File`, and an instance of a subclass clones as the `Blob` or `File` it extends.

A detached `ArrayBuffer`, or a view over one or out of its bounds, throws `DataCloneError`. So do a `Proxy`, a `Symbol` wrapper object, and every other object that is not an object literal or class instance: a `Promise`, an iterator or generator object the engine makes (an array or string iterator, an iterator helper, a generator object), the segments object `Intl.Segmenter.prototype.segment` returns, a `WeakMap`, `WeakSet`, `WeakRef` or `FinalizationRegistry`, a `DisposableStack`, an `Intl` or `Temporal` object, an `arguments` object, a `ShadowRealm`, a module source, an FFI object (library handle, pointer, type descriptor, aggregate view, callback handle or varargs marker), and a platform object other than a `Blob` or `File`, such as `URL`, `Headers` or `Event` (the HTML algorithm serializes only platform objects marked serializable). Each of these is recognized by the internal slots the engine gave it when it was made, not by its prototype: an instance of a script class that extends one (`class U extends URL {}`) throws, and so does an object whose prototype a script has changed, while an ordinary object that only inherits from such a prototype, such as `Object.create(URL.prototype)`, is copied like any other object, its own enumerable data into a new object whose prototype is `Object.prototype`. `Iterator` makes an ordinary object, so an instance of a script class that extends it is copied too, and so is an instance of a class a module exports, such as `AsyncLocalStorage` from `node:async_hooks`, whose private fields are left behind as a script class's are. An object that throws here and cannot be called is refused before any of its properties is read, so no getter and no `Proxy` trap runs for it. Functions and symbols throw too, and a function, a `Proxy` of one included, is refused without running any of its code: the message names a function only by an own `name` that is a data property holding a string (a `Proxy`'s from its innermost target), and says `function could not be cloned.` otherwise, so no `name` getter, `get` trap or `toString` runs. The `DOMException` has `name: "DataCloneError"` and `code: 25`. `structuredClone(value, { transfer })` transfers each `ArrayBuffer` in `transfer`, as the HTML Standard's `StructuredSerializeWithTransfer` does: wherever the buffer occurs in the value, the clone holds a new buffer with its bytes, its length and, for a resizable one, its maximum length, and the original is detached once the value has cloned. `transfer` converts as a `sequence<object>`; a `SharedArrayBuffer`, a buffer listed twice and any other object (GocciaScript has no transferable platform object, such as a `MessagePort`) throw `DataCloneError` before anything is detached, and a buffer that is detached when its turn to transfer comes throws `DataCloneError`, the ones listed before it already transferred. The bytes are copied once rather than moved.

Properties are enumerated the way `StructuredSerialize` does, with [`EnumerableOwnProperties`](https://tc39.es/ecma262/#sec-enumerableownproperties) (ECMA-262 §7.3.23): own, enumerable, string-keyed, each value taken with `Get`. Non-enumerable own properties are therefore skipped. The list of keys is complete before the first value is read, so a getter that runs during the copy does not change which keys are copied: a later key it makes non-enumerable is still copied, one it makes enumerable or adds is not, and only a key it deletes is skipped. A `Map`'s and a `Set`'s entries are listed the same way before the first of them is copied. Accessor properties (getters/setters) are read via the getter and the resulting value is cloned — the accessor itself is never preserved, so a getter that throws propagates out of `structuredClone` and one that returns an unserializable value raises `DataCloneError`. This applies to array indices exactly as it does to ordinary keys, and non-index own properties of an array are cloned too. Because deserialization installs each property with `CreateDataProperty`, descriptor flags do not survive the round trip: every property on the clone is a writable, enumerable, configurable data property, and a frozen source yields an unfrozen clone. Array holes are preserved, and the length is snapshotted before any getter runs.

`btoa` encodes a string to base64 following the WHATWG HTML spec §8.3. Each character in the input must have a code point ≤ U+00FF (Latin-1 range); characters outside this range throw a `DOMException` with name `"InvalidCharacterError"` and legacy code 5. The input is interpreted as a byte sequence where each code point maps 1:1 to a byte value.

`atob` decodes a base64 string following the WHATWG forgiving-base64-decode algorithm. ASCII whitespace (U+0009, U+000A, U+000C, U+000D, U+0020) is stripped before decoding. Missing `=` padding is tolerated. Invalid characters or an invalid length (length mod 4 = 1 after cleanup) throw a `DOMException` with name `"InvalidCharacterError"` and legacy code 5. The decoded bytes are returned as a string where each byte becomes a character (Latin-1 interpretation).

`encodeURI` / `decodeURI` / `encodeURIComponent` / `decodeURIComponent` follow the ECMA-262 URI handling functions (ES2026 §19.2.6) and are implemented in `Goccia.Builtins4`. Multi-byte Unicode characters are encoded as UTF-8 octets, each percent-encoded individually (e.g., `encodeURIComponent("中")` → `%E4%B8%AD`). Lone surrogates (U+D800–U+DFFF) throw `URIError`. Decoding validates UTF-8 well-formedness: overlong encodings, truncated sequences, and code points above U+10FFFF all throw `URIError`. `decodeURI` leaves escapes of reserved characters exactly as written, hex-digit case included (`%2f` stays `%2f`).

**Error constructors:** `Error`, `EvalError`, `TypeError`, `ReferenceError`, `RangeError`, `SyntaxError`, `URIError`, `AggregateError`, `SuppressedError`, `DOMException`

**Prototype chain:** All error types follow the standard prototype hierarchy. `TypeError.prototype`, `RangeError.prototype`, etc. inherit from `Error.prototype`. Each error prototype has a `constructor` property pointing back to its constructor (e.g., `Error.prototype.constructor === Error`), so `new TypeError("x").constructor.name === "TypeError"`. `instanceof` checks and cross-type checks also work correctly: `new TypeError("msg") instanceof TypeError` is `true`, `new TypeError("msg") instanceof Error` is `true`, and `new TypeError("msg") instanceof RangeError` is `false`.

**Runtime errors:** Errors thrown internally by the engine (e.g., `TypeError` from accessing a property on `null`/`undefined`, or `RangeError` from invalid `ArrayBuffer` length) have the same prototype chain as user-constructed errors. This means `instanceof` checks work correctly in catch blocks:

```javascript
try { null.x; } catch (e) {
  e instanceof TypeError; // true
  e instanceof Error;     // true
}
```

**Static methods:**

| Method | Description |
|--------|-------------|
| `Error.isError(arg)` | Returns `true` if `arg` is an Error instance (has `[[ErrorData]]` internal slot, including `DOMException` instances per Web IDL), `false` otherwise |

**Prototype methods:**

| Method | Description |
|--------|-------------|
| `error.toString()` | Returns `"name: message"`, or just `name` if message is empty, or just `message` if name is empty (ES2026 §20.5.3.4). Inherited by all NativeError subclasses through the prototype chain |

`Error` and the six `NativeError` constructors (`EvalError`, `TypeError`, `ReferenceError`, `RangeError`, `SyntaxError`, `URIError`) take `(message?, options?)`, where `options` accepts a `cause` property. `AggregateError` takes `(errors, message?, options?)`, where `errors` is an iterable of values and `options` accepts `cause`. `SuppressedError` takes `(error, suppressed, message?)` without `options`. `DOMException` takes `(message?, name?)` without `options`, where `message` defaults to `""` and `name` defaults to `"Error"` — both parameters convert as Web IDL `DOMString`s (`message` before `name`, once each, throwing a `TypeError` for a `Symbol`) before `new.target.prototype` is read, instances carry `[[ErrorData]]` (`Error.isError` returns `true`), the constructor's `[[Prototype]]` (`Object.getPrototypeOf(DOMException)`) is `Function.prototype` as for any Web IDL interface that inherits from no other (so `DOMException` has none of `Error`'s static methods: `DOMException.isError` is `undefined`) while `DOMException.prototype` inherits from `Error.prototype`, `DOMException.prototype` exposes enumerable `name`, `message`, and `code` getters with no setter (Web IDL `readonly attribute`s) and an instance has no own property for any of them (so `Object.keys`, `JSON.stringify` and object spread see none, and assigning one throws a `TypeError`), `code` is set from the Web IDL legacy error code mapping (e.g., `"InUseAttributeError"` → 10, `"DataCloneError"` → 25), both `DOMException` and `DOMException.prototype` expose the 25 Web IDL legacy error code constants (`INDEX_SIZE_ERR` = 1 through `DATA_CLONE_ERR` = 25), and `stack` begins with the exception's own name and message.

Each creates an error object with `name`, `message`, and `stack` properties. The `stack` property is a formatted string with the following structure:

```text
ErrorName: message
    at functionName (filePath:line:col)
    at outerFunction (filePath:line:col)
```

### Iterator

Implements the [ECMAScript Iterator Helpers](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Iterator), Iterator Sequencing (`Iterator.concat`), the Stage 4 Joint Iteration proposal (`Iterator.zip`), and the Stage 4 [Iterator Includes](https://github.com/tc39/proposal-iterator-includes) proposal.

All built-in iterators (Array, String, Map, Set) share a common `Iterator.prototype` with helper methods per the ECMAScript Iterator Helpers proposal:

| Method | Description |
|--------|-------------|
| `iter.next()` | Returns `{value, done}` — advances the iterator |
| `iter[Symbol.iterator]()` | Returns `iter` itself (iterators are iterable) |
| `iter.map(callback)` | Returns a new iterator with mapped values |
| `iter.filter(callback)` | Returns a new iterator with filtered values |
| `iter.take(n)` | Returns a new iterator with the first `n` values |
| `iter.drop(n)` | Returns a new iterator skipping the first `n` values |
| `iter.flatMap(callback)` | Map and flatten one level |
| `iter.forEach(callback)` | Execute callback for each value |
| `iter.reduce(callback, initial?)` | Reduce to single value |
| `iter.toArray()` | Collect remaining values into an array |
| `iter.some(callback)` | Test if any value matches |
| `iter.every(callback)` | Test if all values match |
| `iter.find(callback)` | Find first matching value |
| `iter.includes(searchElement, skippedElements?)` | Consume the iterator until a value matches by SameValueZero, optionally ignoring an integral Number from zero through `Number.MAX_SAFE_INTEGER`, or positive `Infinity`, without coercion |

**Lazy helpers:** `map`, `filter`, `take`, `drop`, and `flatMap` return new lazy iterators that advance the source on-demand — they do not eagerly consume the underlying iterator. Consuming methods (`forEach`, `reduce`, `toArray`, `some`, `every`, `find`, `includes`) do consume the iterator. `includes` closes the source when it finds a match, but leaves a normally exhausted source closed by exhaustion alone.

Iterators are consumed once — calling `next()` past the end returns `{value: undefined, done: true}` forever. Spread (`[...iter]`), destructuring, and `Array.from()` all consume iterators via the `[Symbol.iterator]` protocol.

**User-defined iterables:** Objects with a `[Symbol.iterator]()` method that returns a plain `{next()}` object are fully supported. They work with spread, destructuring, `Array.from()`, and `Iterator.from()`.

**Static methods:**

| Method | Description |
|--------|-------------|
| `Iterator.from(value)` | Wrap an iterable, iterator, or `{next()}` object as a proper Iterator with helper methods |
| `Iterator.concat(...items)` | Concatenate multiple iterables into a single lazy iterator (TC39 Iterator Sequencing). All arguments are validated upfront as iterables; iterators are opened lazily as each iterable is consumed. |
| `Iterator.zip(iterables, options?)` | Combine multiple iterables into an iterator of arrays (TC39 Joint Iteration). `iterables` is an iterable of iterables. `options.mode` can be `"shortest"` (default), `"longest"`, or `"strict"`. In `"longest"` mode, `options.padding` (an iterable) provides fill values for exhausted iterables. |
| `Iterator.zipKeyed(iterables, options?)` | Combine keyed iterables into an iterator of objects (TC39 Joint Iteration). `iterables` is an object whose values are iterables. Each yielded object has the same keys as the input. Same `mode`/`padding` options as `zip`, but `padding` is an object with matching keys. |
| `Iterator.prototype` | The shared iterator prototype (accessible for inspection) |

### Symbol

Implements [ECMAScript Symbol](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Symbol). Symbols are unique, immutable primitive values used as property keys. Also includes `Symbol.metadata` (TC39 decorator metadata), `Symbol.dispose`, `Symbol.asyncDispose` (TC39 explicit resource management), and `Symbol.customMatcher` (Stage 1 TC39 pattern matching) beyond the base standard.

| Method/Property | Description |
|--------|-------------|
| `Symbol(description?)` | Create a new unique symbol |
| `Symbol.for(key)` | Get/create a symbol in the global registry |
| `Symbol.keyFor(symbol)` | Get the key for a global registry symbol (throws `TypeError` for non-symbol arguments) |
| `Symbol.iterator` | Well-known symbol for iteration protocol |
| `Symbol.asyncIterator` | Well-known symbol for async iteration protocol. Returns the singleton symbol. Used by `for await...of` and `Array.fromAsync`. Objects with a `[Symbol.asyncIterator]()` method are async iterables. |
| `Symbol.match` | Well-known symbol for `String.prototype.match()` dispatch |
| `Symbol.matchAll` | Well-known symbol for `String.prototype.matchAll()` dispatch |
| `Symbol.replace` | Well-known symbol for `String.prototype.replace()` and `replaceAll()` dispatch |
| `Symbol.search` | Well-known symbol for `String.prototype.search()` dispatch |
| `Symbol.split` | Well-known symbol for `String.prototype.split()` dispatch |
| `Symbol.species` | Well-known symbol for constructor species (behavioral: Array/Map/Promise/RegExp/Set constructors have default `[Symbol.species]` getter returning `this`; Array prototype methods use `ArraySpeciesCreate` for subclass-aware result construction) |
| `Symbol.hasInstance` | Well-known symbol for instanceof behavior |
| `Symbol.toPrimitive` | Well-known symbol for type conversion |
| `Symbol.toStringTag` | Well-known symbol for Object.prototype.toString |
| `Symbol.isConcatSpreadable` | Well-known symbol for Array.prototype.concat |
| `Symbol.metadata` | Well-known symbol for decorator metadata (TC39 proposal-decorator-metadata) |
| `Symbol.customMatcher` | Well-known symbol for Stage 1 pattern matching. Objects can define `[Symbol.customMatcher](subject, hint)` and return a truthy/falsy value for value-pattern matching. |
| `symbol.toString()` | Returns `"Symbol(description)"` |
| `symbol.description` | The description string, or `undefined` |

Symbols can be used as computed property keys:

```javascript
const sym = Symbol("myKey");
const obj = { [sym]: "value" };
obj[sym]; // "value"
```

`Object.defineProperty` and `Object.getOwnPropertySymbols` also support symbol keys. The `in` operator checks for symbol-keyed properties, including global registry symbols created via `Symbol.for()`.

**Prototype:** `Symbol.prototype` is an object containing `toString()`, `valueOf()` and a `description` getter, matching ECMAScript semantics. All symbol instances share this prototype.

**Coercion semantics:** Implicit conversion of a symbol to string or number throws `TypeError`. Use `String(symbol)` or `symbol.toString()` for explicit string conversion. See [value-system.md](value-system.md#symbols) for details.

### Set

Implements the [ECMAScript Set](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Set) including Set methods (`union`, `intersection`, `difference`, `symmetricDifference`, `isSubsetOf`, `isSupersetOf`, `isDisjointFrom`).

A collection of unique values with insertion-order iteration. Set operation methods accept either another `Set` or a set-like object with `size`, `has(value)`, and `keys()`.

| Method/Property | Description |
|--------|-------------|
| `new Set(iterable?)` | Create a new Set, optionally from an array |
| `set.add(value)` | Add a value (returns the Set for chaining) |
| `set.has(value)` | Check if value exists |
| `set.delete(value)` | Remove a value (returns boolean) |
| `set.clear()` | Remove all values |
| `set.size` | Number of values |
| `set.forEach(callback)` | Iterate over values |
| `set.values()` | Returns an iterator over values |
| `set.keys()` | Returns an iterator over values (same as `values()` for Set) |
| `set.entries()` | Returns an iterator of `[value, value]` pairs (matches `Map.entries()` shape) |
| `set[Symbol.iterator]()` | Returns a values iterator (same as `values()`) |
| `set.union(other)` | Returns new Set with elements from both |
| `set.intersection(other)` | Returns new Set with common elements |
| `set.difference(other)` | Returns new Set with elements in this but not other |
| `set.symmetricDifference(other)` | Returns new Set with elements in either but not both |
| `set.isSubsetOf(other)` | Check if all elements are in other |
| `set.isSupersetOf(other)` | Check if contains all elements of other |
| `set.isDisjointFrom(other)` | Check if no common elements |

Sets are iterable: `[...mySet]` spreads the set's values into an array.

### WeakSet

Implements the [ECMAScript WeakSet](https://tc39.es/ecma262/#sec-weakset-objects).

A weak collection of object and non-registered symbol values. Entries do not keep their values alive; they are removed by GC after the value becomes unreachable elsewhere.

| Method/Property | Description |
|--------|-------------|
| `new WeakSet(iterable?)` | Create a new WeakSet, optionally from an iterable of weakly held values |
| `weakSet.add(value)` | Add an object or non-registered symbol value (returns the WeakSet for chaining) |
| `weakSet.has(value)` | Check if value exists; returns `false` for invalid weak values |
| `weakSet.delete(value)` | Remove a value; returns `false` for invalid weak values |

WeakSets intentionally do **not** expose `size`, `clear`, `forEach`, iteration, `keys`, `values`, or `entries`. Values must satisfy ECMAScript `CanBeHeldWeakly`: objects and non-registered symbols are accepted; primitives and `Symbol.for()` registry symbols throw from `add()` and construction.

### Map

Implements the [ECMAScript Map](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Map) including `Map.prototype.getOrInsert`/`getOrInsertComputed`.

A collection of key-value pairs with insertion-order iteration. Any value (including objects) can be a key.

| Method/Property | Description |
|--------|-------------|
| `new Map(entries?)` | Create a new Map, optionally from `[[key, value], ...]` |
| `map.get(key)` | Get value for key |
| `map.set(key, value)` | Set a key-value pair (returns the Map for chaining) |
| `map.has(key)` | Check if key exists |
| `map.delete(key)` | Remove a key (returns boolean) |
| `map.clear()` | Remove all entries |
| `map.size` | Number of entries |
| `map.forEach(callback)` | Iterate over entries |
| `map.keys()` | Returns an iterator over keys |
| `map.values()` | Returns an iterator over values |
| `map.entries()` | Returns an iterator over `[key, value]` pairs |
| `map[Symbol.iterator]()` | Returns an entries iterator (same as `entries()`) |
| `map.getOrInsert(key, default)` | Return value for key if present; otherwise insert default and return it |
| `map.getOrInsertComputed(key, cb)` | Return value for key if present; otherwise call `cb(key)`, insert result, and return it |

**Static methods:**

| Method | Description |
|--------|-------------|
| `Map.groupBy(iterable, callback)` | Group elements into a Map by callback return value |

Maps are iterable: `[...myMap]` spreads the map into an array of `[key, value]` pairs.

### WeakMap

Implements the [ECMAScript WeakMap](https://tc39.es/ecma262/#sec-weakmap-objects) including `WeakMap.prototype.getOrInsert` and `WeakMap.prototype.getOrInsertComputed`.

A weak key-value collection where keys are objects or non-registered symbols. WeakMap entries do not keep keys alive. Values are traced only while their key is reachable from outside the WeakMap.

| Method/Property | Description |
|--------|-------------|
| `new WeakMap(entries?)` | Create a new WeakMap, optionally from an iterable of `[key, value]` pairs |
| `weakMap.get(key)` | Get value for key; returns `undefined` for invalid weak keys |
| `weakMap.set(key, value)` | Set an object or non-registered symbol key (returns the WeakMap for chaining) |
| `weakMap.has(key)` | Check if key exists; returns `false` for invalid weak keys |
| `weakMap.delete(key)` | Remove a key; returns `false` for invalid weak keys |
| `weakMap.getOrInsert(key, default)` | Return value for key if present; otherwise insert default and return it |
| `weakMap.getOrInsertComputed(key, cb)` | Return value for key if present; otherwise call `cb(key)`, insert result, and return it |

WeakMaps intentionally do **not** expose `size`, `clear`, `forEach`, iteration, `keys`, `values`, or `entries`. Keys must satisfy ECMAScript `CanBeHeldWeakly`: objects and non-registered symbols are accepted; primitives and `Symbol.for()` registry symbols throw from `set()`, upsert methods, and construction.

### WeakRef

Implements the [ECMAScript WeakRef](https://tc39.es/ecma262/#sec-weak-ref-objects).

A weak reference to an object or non-registered symbol target. A WeakRef does not keep its target alive, but `new WeakRef(target)` and `weakRef.deref()` add the target to the current job's kept-objects set so it remains stable until the next job checkpoint.

| Method/Property | Description |
|--------|-------------|
| `new WeakRef(target)` | Create a weak reference to an object or non-registered symbol |
| `weakRef.deref()` | Return the target if it is still live, otherwise `undefined` |

Targets must satisfy ECMAScript `CanBeHeldWeakly`: objects and non-registered symbols are accepted; primitives and `Symbol.for()` registry symbols throw from construction. `WeakRef.prototype[Symbol.toStringTag]` is `"WeakRef"`.

### FinalizationRegistry

Implements the [ECMAScript FinalizationRegistry](https://tc39.es/ecma262/#sec-finalization-registry-objects).

A finalization registry associates weakly held targets with held values. When a target becomes unreachable and `Goccia.gc()` runs, GocciaScript enqueues a cleanup job; cleanup callbacks run after the normal microtask queue rather than synchronously inside `Goccia.gc()`. The registration stays in the registry until its cleanup job runs, so `unregister` can still remove it in the meantime, and then its callback never runs.

| Method/Property | Description |
|--------|-------------|
| `new FinalizationRegistry(cleanupCallback)` | Create a registry with a callable cleanup callback |
| `registry.register(target, heldValue, unregisterToken?)` | Register an object or non-registered symbol target with a held value |
| `registry.unregister(unregisterToken)` | Remove matching registrations and return whether anything was removed |

Targets and unregister tokens must satisfy `CanBeHeldWeakly`. A held value may be any value except the exact same value as the target. Cleanup callbacks receive one held value argument. If a cleanup callback throws, the error is surfaced as an uncaught host callback error.

### Promise

Implements the [ECMAScript Promise](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Promise) including `Promise.withResolvers()` and `Promise.try()`. See [MDN Promise reference](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Promise) for the standard API.

An implementation of ECMAScript Promises with a synchronous microtask queue. `.then()` callbacks are always deferred (never synchronous), matching spec behavior.

**Constructor:**

```javascript
const p = new Promise((resolve, reject) => {
  // executor runs synchronously
  resolve(42);
});
```

**Prototype methods:**

| Method | Description |
|--------|-------------|
| `promise.then(onFulfilled?, onRejected?)` | Attach fulfillment/rejection handlers. Returns a new Promise. |
| `promise.catch(onRejected)` | Sugar for `.then(undefined, onRejected)` |
| `promise.finally(onFinally)` | Runs callback regardless of outcome, preserves settlement value |

**Static methods:**

| Method | Description |
|--------|-------------|
| `Promise.resolve(value)` | Create a fulfilled Promise (returns `value` if already a Promise) |
| `Promise.reject(reason)` | Create a rejected Promise |
| `Promise.all(iterable)` | Resolve when all resolve; reject on first rejection |
| `Promise.allSettled(iterable)` | Wait for all to settle; returns `{status, value/reason}` objects |
| `Promise.race(iterable)` | Settle with first settled value |
| `Promise.any(iterable)` | Resolve with first fulfillment; reject with AggregateError if all reject |
| `Promise.withResolvers()` | Returns object with `promise`, `resolve`, `reject` |
| `Promise.try(callback)` | Execute callback, wrap result or error in Promise |
| `Promise[Symbol.species]` | Accessor returning the receiver constructor (`this`) for subclass-aware species lookup |

**Microtask queue:** `.then()` callbacks are enqueued as microtasks and drained automatically after script execution completes — the script is one macrotask, and microtasks drain after it finishes, matching ECMAScript specification behavior. Thenable adoption (resolving a Promise with another Promise) is deferred via a microtask per the spec's PromiseResolveThenableJob, ensuring correct ordering relative to other microtasks. The test framework also drains microtasks after each test callback, so tests can return a Promise and place assertions inside `.then()` handlers. The benchmark runner drains after each measurement round.

**Async test pattern:**

```javascript
test("async test", () => {
  return Promise.resolve(42).then((v) => {
    expect(v).toBe(42);
  });
});
```

If a test returns a rejected Promise, the test framework automatically fails the test with the rejection reason.

**Thenable adoption:** Resolving a Promise with another Promise causes it to adopt the inner Promise's state. Resolving a Promise with itself throws a `TypeError` ("Chaining cycle detected for promise"), matching ECMAScript spec behavior.

**Error validation:** Static combinator methods (`Promise.all`, `Promise.allSettled`, `Promise.race`, `Promise.any`) accept any iterable argument (arrays, strings, Sets, Maps). Non-iterable arguments (numbers, booleans, null, undefined, plain objects) cause the returned Promise to reject with a `TypeError`, matching ECMAScript spec behavior where the rejection is asynchronous rather than a synchronous throw.

**Chaining and error recovery:**

```javascript
Promise.resolve(1)
  .then((v) => v + 1)        // 2
  .then((v) => { throw "err"; })
  .catch((e) => "recovered") // "recovered"
  .then((v) => v);           // "recovered"
```

### Performance

`performance` is exposed as a global `Performance` instance, not as a plain namespace object. The global `Performance` interface object is also exposed, with `Performance.prototype === Object.getPrototypeOf(performance)`. `now()`, `toJSON()`, `timeOrigin`, and `Symbol.toStringTag` live on the shared prototype.

Core High Resolution Time API:

| Member | Description |
|--------|-------------|
| `performance.now()` | Monotonic elapsed time in milliseconds since the engine's time origin |
| `performance.timeOrigin` | Unix epoch timestamp in milliseconds for the engine's time origin |
| `performance.toJSON()` | Returns `{ timeOrigin }` |
| `performance[Symbol.toStringTag]` | `"Performance"` |

`performance.now()` uses `Goccia.TimingUtils.GetNanoseconds`, so wall-clock changes do not affect it. `performance.timeOrigin` is captured once from `Goccia.TimingUtils.GetEpochNanoseconds` when the engine starts (`TimeOriginInit` in `Goccia.Core`), and again when the host installs a clock of its own, as under `--deterministic`.

`Performance` is not constructible: `Performance()` throws `TypeError` (`"Illegal constructor"`) and `new Performance()` throws `TypeError` (`"Performance is not a constructor"`); the web platform uses `"Illegal constructor"` for both ([#1277](https://github.com/frostney/GocciaScript/issues/1277)).

### Temporal

See [Temporal Built-ins](built-ins-temporal.md) for the complete Temporal API reference (PlainDate, PlainTime, PlainDateTime, Duration, Instant, ZonedDateTime, and more).

### Binary Data (ArrayBuffer, SharedArrayBuffer, Atomics, DataView, TypedArrays)

See [Binary Data Built-ins](built-ins-binary-data.md) for the complete ArrayBuffer, SharedArrayBuffer, Atomics, DataView, and TypedArray API reference.

### Sandbox Modules

Only available where scripts run over files in memory: in `GocciaRunner`'s [sandbox mode](permissions.md#sandbox-mode), under an embedder's [sandbox host](sandbox-host.md), and in [the shared library](libgoccia.md#files-in-memory) after `goccia_config_set_memory_files`. Host mode has neither module. Sandbox mode installs capabilities as import-only modules; it does not create global `fs`, `$`, or `runScript` bindings.

```javascript
import fs from "fs";
import { $, runScript } from "goccia";
```

The `"fs"` module provides Node-compatible filesystem operations over the sandbox virtual filesystem. Its documented method set includes synchronous,
callback, and promise forms, `Stats`, and Node-shaped errors while keeping every
path inside the sandbox namespace; it never reads from or writes to the host
filesystem. This covers the listed `fs` surface, not the entire Node.js host or every Node `fs` method.
A relative path starts at the sandbox's working directory: `/`, or the one `GocciaRunner --cwd` names, until a `cd` in `$` moves it for `fs`, `$` and the searches alike. A nested `runScript` sandbox starts at its own `/`.
`fs` resolves a path as Node does on Linux, on every system: each name that something follows, `..` and a last `/` included, has to be a directory that exists, unless the call makes it. So `/file.txt/../a.txt` is `ENOTDIR` and `/missing/../a.txt` is `ENOENT` ([ADR 0443](adr/0443-sandbox-fs-follows-node-on-linux-for-paths.md)). The shell `$` reads `..` from the text alone. As on Windows, `\` separates names too.
A file's name is the string the script gave, whatever the host's locale: names that differ in any character, an unpaired surrogate included, are two files, and `readdirSync` lists them in code point order (an unpaired surrogate after every character up to U+FFFF). A new name is at most 255 UTF-16 code units long, and its path at most 8,192. Write-back writes a name as its UTF-8 bytes in every locale and skips one with an unpaired surrogate, which no host name can hold ([Permissions — Write-back](permissions.md#write-back)).

| Method / Property | Description |
|-------------------|-------------|
| `fs.readFileSync(path, options?)` | Read text when `options` is `"utf8"` / `"utf-8"` or `{ encoding: "utf8" }`; otherwise returns `Uint8Array` |
| `fs.writeFileSync(path, data)` | Write UTF-8 string data, or the bytes a TypedArray or `DataView` views (`byteLength` bytes from `byteOffset`) |
| `fs.appendFileSync(path, data)` | Append UTF-8 string data, or the bytes a TypedArray or `DataView` views |
| `fs.mkdirSync(path, options?)` | Create a directory; `{ recursive: true }` creates parents and returns the start of `path` that names the first directory made, or `undefined` when all were there |
| `fs.readdirSync(path)` | Return child names |
| `fs.statSync(path)` | Return a Stats snapshot with `path`, `name`, `type`, `size`, `atimeMs`, `mtimeMs`, `ctimeMs`, `birthtimeMs`, lazy Date accessors, and type predicates |
| `fs.existsSync(path)` | Return whether a sandbox path exists |
| `fs.rmSync(path, options?)` | Delete a file; `{ recursive: true }` deletes a directory and everything in it |
| `fs.renameSync(from, to)` | Give a file or directory the path `to`. It replaces a file with a file and an empty directory with a directory, and never moves into a directory |
| `fs.copyFileSync(from, to)` | Copy a file to the path `to`, which cannot be a directory |
| `fs.globSync(pattern, options?)` | Paths matching a glob, sorted; see [Sandbox Search Built-ins](built-ins-sandbox-search.md) |
| `fs.readFile`, `fs.writeFile`, `fs.appendFile`, `fs.mkdir`, `fs.readdir`, `fs.stat`, `fs.rm`, `fs.rename`, `fs.copyFile`, `fs.glob` | Node-shaped callback forms, available on the default namespace and as named exports |
| `fs.exists(path, callback)` | Deprecated Node-shaped boolean-only callback form; it never passes an error argument |
| `fs.promises` | Promise-returning versions of the same operations except `exists`; `fs.promises.glob` returns an async iterator, as Node's does |

`readFileSync` returns a `Uint8Array` by default so binary copied files can round-trip without text coercion.

String data is written as UTF-8 the way `TextEncoder` encodes it: each unpaired surrogate becomes U+FFFD (`EF BF BD`), as Node's and Bun's `fs` write it.

Callback methods require a callable trailing callback and return `undefined`.
Filesystem work and callback delivery are deferred through the engine's
microtask job queue. Promise methods use the same deferred operation path and
return a pending Promise. This preserves asynchronous sandbox behavior, but it
does not reproduce Node's libuv event-loop phase ordering.

On success, `readFile`, `readdir`, and `stat` call `(null, value)`;
write/append/remove/rename/copy call `(null)`; recursive `mkdir` calls
`(null, firstCreatedPath)`; and `exists` calls `(boolean)`. Callback methods
other than `exists` pass a filesystem `Error` as their only failure argument;
`exists` converts filesystem failures to `false`. Unsupported Node-only paths
and options such as file descriptors, URLs, AbortSignals, `Dirent`, bigint
Stats, non-default copy modes, and alternate encodings are outside the
supported subset. Callback methods throw a `TypeError` synchronously; Promise
methods return a rejected Promise.

`readFile` supports UTF-8 text options, while `mkdir` and `rm` support the
existing object-shaped `recursive` option.

Stats snapshots expose `atime`, `mtime`, `ctime`, and `birthtime` as lazy Date
accessors on a realm-owned shared prototype. Each access returns a fresh Date;
the corresponding `*Ms` number remains part of the original snapshot.
`isFile()` and `isDirectory()` report the virtual node kind, while
`isSymbolicLink()` always returns `false` because the sandbox VFS does not
support symbolic links.

The VFS tracks the four timestamps independently. Reads advance access time;
writes and truncation advance modification and change time; renames preserve
access, modification, and birth time while advancing change time and affected
directory metadata. Birth time is immutable. Copies receive fresh timestamps,
while VFS forks used for baselines preserve the source timestamps.
Under `--deterministic` every timestamp is the Unix epoch
([Host Environment — Deterministic Profile](host-environment.md#deterministic-profile)).

Filesystem failures are real JavaScript `Error` objects with Node-shaped
`code`, `errno`, `path`, `syscall`, and optional `dest` metadata. Synchronous
methods throw them, callback methods pass them as their only argument, and
promise methods reject with the same shape. See
[Sandbox filesystem errors](errors.md#sandbox-filesystem-errors) for the full
mapping and message format.

`goccia:search` comes with these modules. Its `grep` and `fuzzyFind` search file contents and rank paths by a fuzzy query. [Sandbox Search Built-ins](built-ins-sandbox-search.md) specifies them with `fs.globSync`.

The `"goccia"` module exposes sandbox orchestration helpers.

| Export | Description |
|--------|-------------|
| `$` | Bun-like shell tagged template / command factory. Commands run against the sandbox filesystem and return a lazy command object, which runs once, when it is first awaited or by `.run()`, `.text()`, or `.json()`. `.quiet()`, `.nothrow()`, `.cwd(path)`, and `.env(vars)` set it up |
| `runScript(path, options?)` | Execute another sandbox entry path on an engine of its own. Shared VFS is the default; `{ sandbox: true }` creates a child VFS. Returns `{ ok, exitCode, stdout, stderr, result, error, diff, failureKind }`. The lines of `stdout`, `stderr`, `error` and `diff` end in `\n` on every system |

`$` accepts tagged templates or command strings. Tagged-template substitutions are shell-quoted before command parsing. The sandbox shell supports pipelines (`|`), command chaining (`&&`, `||`, `;`, newlines), globs, redirections (`<`, `>`, `>>`, `2>`, `2>>`, `2>&1`, `1>&2`, `/dev/null`), `$VAR`/`$?` expansion, scoped `VAR=VALUE` assignments, and coreutils (`pwd`, `cd`, `ls`, `mkdir`, `touch`, `cat`, `echo`, `printf`, `rm`, `cp`, `mv`, `stat`, `tree`, `df`, `true`, `false`, `test`/`[`, `export`, `unset`, `env`, `basename`, `dirname`, `tee`, `head`, `tail`, `wc`, `sort`, `uniq`, `cut`, `tr`, `xargs`, `find`, `sed`, `grep`, `help`, plus `goccia <entry>`). `rm` deletes a directory only with `-r`, an empty one included. `mv` and `cp` go into a directory: a second `cp -r` writes into the copy that is there, and `mv` refuses a name that is a directory with something in it. `.cwd(path)` and `.env(vars)` scope a single command without mutating the shell's working directory or environment. Bash control-flow scripting (`if`, `for`, `while`, `eval`, `$(...)`, process substitution, heredocs, background jobs) is rejected with exit code `2`. `await` on a command gives what `.run()` gives: `{ exitCode, stdout, stderr, ok }`, with the output as strings. A command that exits with another code than `0` rejects with a `TypeError` that names the code and the command's standard error; after `.nothrow()` it gives its result instead. `.quiet()` changes nothing: in Bun it stops the echo to the terminal and keeps the output, and the sandbox shell never echoes.

On a native build, a command that goes down a folder tree (`ls -R`, `tree`, `find`, `grep -r`, `**` in a glob) or into a nested expression (`find`, `test`) checks how much of the native stack is left. When too little is, as at the end of a deep recursion, it rejects with a `RangeError`, also after `.nothrow()`.

```javascript
const name = "hello world";
console.log(await $`echo ${name}`.text());
```

A character outside the Basic Multilingual Plane is one character, as `☃` is, wherever a command counts or matches characters. In `grep` and `sed` patterns `.`, a bracket expression (`[😀]`, `[^a]`, `[a-😀]`) and a quantifier (`😀{2}`) take it whole, and neither `grep -o` nor `sed`'s `&` prints half of it. `cut -c 2` of `a😀b` is `😀`, and `tr 😀 x` and `tr -s 😀` change it once. It is one character too in `sed`'s `s` and `y` delimiters and the characters `y` maps (`sed s😀a😀b😀` and `sed y/a😀/bc/` work), `sort -t` and `-t😀`, `cut -d` and `-d😀`, `printf %c`, the count `wc -m` gives, and the `?` and bracket expressions (`[😀]`, `[a-😀]`, `[!a]`) of the shell's globs, of `find -name`, `-iname` and `-path`, and of `grep --include` and `--exclude-dir`. An unpaired surrogate is one character too, and never matches half of a pair. A delimiter of two characters, `😀😀` as `ab`, is refused. Only `printf`'s field width and precision still count UTF-16 code units. `fs.globSync` and `goccia:search` work on code units, as [Sandbox Search Built-ins](built-ins-sandbox-search.md) specifies: `fs.globSync`'s `?` is one code unit, as in Node. A `grep` or `sed` pattern is written as a JavaScript regular expression without the `u` flag and accepts the same escapes (`\-` included). `-i` and `sed`'s `I` fold case as such a RegExp does, applied to whole characters: `ſ` does not match `s`, and `𐐨` matches `𐐀`.

`sed`'s `s` command takes `g` (replace every match), a number *N* (only the *N*th match), both in either order (keep the matches before the *N*th and replace it and every one after it: `echo aaaa | sed s/a/b/2g` prints `abbb`), `p` (print the line when a replacement was made), and `i` or `I` (ignore case). As in GNU `sed`, the number, `g` and `p` come once each, `i` and `I` as often as given, and a blank may stand before any flag, so a command after the flags needs a `;` or a new line before it. The number is read by its value: `02` is `2`, and `0` is refused. So `sed 's/a/b/2 g'` replaces from the second match on, and `sed s/a/b/2p3` stops with `sed: repeated s occurrence count: 3` and exit code 2.

As in GNU `sed` and macOS `sed`, each command of a script ends at a `;`, a line break or the end of the script, and blanks may come before that end. Separators may stand several in a row and at the start or end of a script, and each `-e` script ends its last command. A carriage return ends a command too, alone or before a line feed. After `p`, `d`, `q`, `=` or `y`, GNU `sed` refuses both, and macOS `sed` refuses a lone one before another command.

Anything else after a command stops `sed` with exit code 2 and no output: `sed 3p5p` stops with `sed: extra characters after p command: 5`, where `sed '3p;5p'` prints lines 3 and 5 twice. As in GNU `sed` and macOS `sed`, `q` takes one address at most: `sed 1,2q` stops with `sed: q command only uses one address` and exit code 2, while the other commands take two, and so does `=`, as in GNU `sed` (macOS `sed` refuses `1,2=`). When another part of the script is refused for its own reason, such as an unsupported command, that error is the one `sed` gives.

`failureKind` says **why** a run ended, so an orchestrating script does not have to match on `error` text to tell a buggy child from one that hit a ceiling:

| `failureKind` | Meaning |
|---------------|---------|
| `"none"` | The run completed. `ok` is `true` and `error` is `null` |
| `"script-error"` | The child failed: it threw, left a promise rejected with no handler, failed to parse or link, or named a path the sandbox filesystem does not have — its own entry path, or a `copy` source |
| `"resource-limit"` | A host-set ceiling refused the run: its part of `--max-memory` or `--max-instructions`, the sandbox filesystem quota, or the `runScript` nesting depth |
| `"timeout"` | The child's part of the `--timeout` elapsed |
| `"host-error"` | The host could not carry the run out, or stopped it. Nothing the child does produces this |
| `"child-process-crash"` | Reserved for out-of-process execution; never produced in-process |

`--timeout`, `--max-instructions` and `--max-memory` hold for a script and all of its children together, at every depth. A child gets [what its caller has left](sandbox-host.md#nested-runs); of the time and the instructions, the caller keeps a small part so that it can still report the child. A child's `Goccia.gc.maxBytes` is the memory that it can use, and its caller has that memory again when the child has returned.

A child runs on the native stack that is left. When it has no room for another, as at the end of a deep recursion, `runScript` throws a `RangeError` instead of returning a result.

`result` is a copy of the child's completion value: primitives, arrays, own enumerable properties, `Date`, bytes (as a `Uint8Array`) and an error's name and message. A fulfilled promise gives its value. What has no copy, such as a function, a `Map`, a cycle or what is nested more than 1,000 deep, is `undefined`. A child whose value cannot be read fails: a getter threw, or its copy is larger than the child's memory limit or too deep for the native stack that is left.

```javascript
const child = runScript("/child.js");
if (child.failureKind === "resource-limit") {
  // Give the whole run a higher limit or the child less to do; retrying unchanged will not help.
}
```

A nested run is synchronous and runs only its own jobs. The caller's pending Promise callbacks, `queueMicrotask` callbacks, and `async` continuations do not run during the call, do not appear in the child's `stdout`, and are still pending when it returns, whether the child succeeds or fails. The same holds for `{ sandbox: true }` children and for shell `goccia`. [Architecture — Synchronous Microtask Queue](architecture.md#synchronous-microtask-queue) describes the mechanism.

By default, nested execution shares the current virtual filesystem:

```javascript
const child = runScript("/child.js");
const viaShell = await $`goccia /child.js`.text();
```

Pass `{ sandbox: true }` to run the child in a fresh virtual filesystem. `copy` entries are sourced from the current sandbox VFS, not from the host — the nested analogue of the runner's `--copy`:

```javascript
const child = runScript("/child.js", {
  sandbox: true,
  copy: [
    "/child.js",
    "/fixtures=/data",
    { from: "/lib", to: "/lib" },
    { path: "/input.txt", text: "inline text" },
    { path: "/data.bin", base64: "AQID" },
  ],
  diff: "json",
});

console.log(child.stdout);
console.log(child.diff);
```

`copy` accepts one entry or an array. A string entry `from[=to]` copies a parent-VFS path into the child, at the same path when `=to` is omitted; `{ from, to }` is the object form. When a file's target ends in `/`, the file is copied under that directory with its source name. Inline `{ path, text }` and `{ path, base64 }` entries create child-only files. `diff` is `true` (JSON), `"json"`, or `"unified"`; a JSON diff always carries timestamp changes as a separate metadata dimension, and a unified diff never does. The pre-0.14 option names `seed`, `seeds`, `diffFormat`, and `diffMetadata` throw a `TypeError` naming the replacement, and any other unknown option (`allowNet`, `permissions`, ...) throws a `TypeError` naming it: a child inherits its parent's capabilities and cannot be granted more.

The sandbox shell exposes the same child mode:

```javascript
const out = await $`goccia --sandbox --copy /child.js --copy /lib=/lib --diff /child.js`.text();
```

Shell `goccia` takes `goccia [--sandbox] [--copy <from[=to]>]... [--diff[=json|unified]] <entry>`. Child diffs are appended to command stdout only when a diff is requested. `--seed`, `--diff-format`, and `--diff-metadata` fail with a message naming the replacement; capability flags such as `--allow-net` fail saying the nested shell takes none, and any other option fails as unknown.

### AST — experimental

See [AST Built-ins](built-ins-ast.md) for `goccia:ast`: the statement view,
the expression view, options, node kinds and flags, and how ranges map back
to a `.tsx` file.

### FFI

See [FFI Built-ins](built-ins-ffi.md) for the complete native-library, aggregate
type, native memory, callback, function pointer, lifetime, and safety reference.

### Test Assertions

Only available in `GocciaTestRunner`, which installs the testing API with `InstallTestingAPI` (`Goccia.HostAPI`).

**Test structure:**

```javascript
describe("group name", () => {
  test("test name", () => {
    expect(value).toBe(expected);
  });
});
```

**Functions:** `describe`, `describe.skip`, `describe.skipIf`, `describe.runIf`, `describe.only`, `describe.todo`, `describe.each`, `describe.for`, `test`, `it` (alias for `test`), `test.skip`, `test.skipIf`, `test.runIf`, `test.only`, `it.only`, `test.each`, `test.for`, `test.todo`, `beforeAll`, `beforeEach`, `afterEach`, `afterAll`, `onTestFinished`, `onTestFailed`

**Vitest-style structure helpers:**

- `beforeAll(fn)` / `afterAll(fn)` run once per suite around that suite's tests
- `beforeEach(fn)` / `afterEach(fn)` are suite-scoped and inherited by nested suites
- `test.each(table)(name, fn)` expands one test per table row and spreads the row into the callback's arguments when every row is an array, and otherwise passes each row whole
- `describe.each(table)(name, fn)` expands one suite per table row and passes its row as `test.each` does; both take `.skip`, `.only` and `.todo` (`test.skip.each(…)`)
- `test.for(table)(name, fn)` and `describe.for(table)(name, fn)` read the table through its `forEach` alone and pass each row whole as the one argument (a `null` or `undefined` row fills no title placeholder); a `test.for` test gets the test's context second ([Test Framework API](testing-api.md#focus-placeholders-and-parameterized-tests))
- `test.only(...)`, `it.only(...)`, and `describe.only(...)` focus execution to the selected tests/suites
- `test.todo(name)` and `test.todo(name, fn)` register a placeholder test that is reported as todo, counted with the skipped tests, and never executed; `describe.todo(name, fn)` calls `fn` while the file is collected and reports each test in it as todo, except one with a mode of its own (`test.skip`, `test.only`)

**Matchers:**

| Matcher | Description |
|---------|-------------|
| `.toBe(expected)` | Strict equality (`===`) |
| `.toEqual(expected)` | Deep equality |
| `.toStrictEqual(expected)` | Deep equality alias for Vitest compatibility |
| `.toBeNull()` | Is null |
| `.toBeNaN()` | Is NaN |
| `.toBeUndefined()` | Is undefined |
| `.toBeDefined()` | Is not undefined |
| `.toBeTruthy()` | Truthy value |
| `.toBeFalsy()` | Falsy value |
| `.toBeGreaterThan(n)` | Greater than |
| `.toBeLessThan(n)` | Less than |
| `.toContain(item)` | Array/Set element or string substring |
| `.toContainEqual(item)` | Deep-equal array element |
| `.toMatch(stringOrRegExp)` | String substring or regular expression match |
| `.toMatchObject(obj)` | Partial recursive object/subset match |
| `.toBeInstanceOf(class)` | instanceof check |
| `.toBeTypeOf(type)` | `typeof` check |
| `.toHaveLength(n)` | Length check |
| `.toHaveProperty(name)` | Property exists on an object. Non-object values always fail; negated (`not.toHaveProperty`) on non-objects passes. |
| `.toThrow(ErrorType?)` | Throws an error (optionally checks error constructor) |
| `.toBeCloseTo(n, digits?)` | Approximate equality |

All matchers support `.not` negation: `expect(value).not.toBe(wrong)`. `expect.soft(value)` has the same matchers, and one that fails lets the test go on ([Soft assertions](testing-api.md#soft-assertions)).

`.toMatch()` accepts either a string substring or a `RegExp` object. Regex matches ignore the regex's current `lastIndex`, matching Jest/Vitest-style assertion ergonomics.

### Benchmark

Only available in `GocciaBenchmarkRunner`, which installs the benchmark API with `InstallBenchmarkAPI` (`Goccia.HostAPI`). The benchmark API is import-only from `"goccia:microbench"`; it does not install ambient `suite`, `bench`, or `runBenchmarks` globals. See [benchmarks.md](benchmarks.md) for usage, output formats, and CI integration.

**Benchmark structure:**

```javascript
import { bench, group } from "goccia:microbench";

group("group name", () => {
  bench("benchmark name", () => {
    // Code to benchmark — called many times during measurement
    someOperation();
  });
});
```

**Functions:**

| Function | Description |
|----------|-------------|
| `bench(name, fn)` | Register a benchmark function. Called repeatedly during calibration and measurement. Generator callbacks can provide setup around a yielded measured function, with `finally` cleanup on close. |
| `group(name, fn)` | Group benchmarks. Executes `fn` immediately to register `bench` entries. |
| `run(opts?)` | Execute registered benchmarks from script code. GocciaBenchmarkRunner also auto-runs registered benchmarks after loading a file, unless `run()` already consumed that registry. |
| `summary(fn)` | Accepted registration wrapper for summary-shaped output. Richer summary reporting is tracked separately. |
| `boxplot(fn)` | Accepted registration wrapper for boxplot-shaped output. Richer chart output is tracked separately. |

**Result object** (returned by `run()`):

Each benchmark result includes: `name`, `suite`, `opsPerSec`, `meanMs`, `iterations`, `totalMs`, `variancePercentage`, and optionally `error`.

### Proxy

Implements the [ECMAScript Proxy](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Proxy). See [MDN Proxy reference](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Proxy) for the full API.

**GocciaScript differences:** None -- all 13 handler traps are supported with full invariant enforcement. Both string and symbol property keys work. `Proxy.revocable()` is supported.

### Reflect

Implements the [ECMAScript Reflect](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Reflect). See [MDN Reflect reference](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Reflect) for the full API.

**GocciaScript differences:** None -- all 13 Reflect methods are supported with both string and symbol property keys.

### TextEncoder

Implements the [Encoding Standard TextEncoder](https://developer.mozilla.org/en-US/docs/Web/API/TextEncoder). See [MDN TextEncoder reference](https://developer.mozilla.org/en-US/docs/Web/API/TextEncoder) for the full API.

**GocciaScript differences:** none; full standard compliance (UTF-8 only, with `encode` and `encodeInto`).

`encodeInto` requires both arguments: fewer is a `TypeError` before either converts. Then it converts its source, so `undefined` is `"undefined"`, before it checks its destination. The check reads `arguments.length`, which costs the call nothing: the compiler reads the call's argument count and builds no `arguments` object ([Bytecode VM](bytecode-vm.md#compatibility-scope-helpers), [#3629](https://github.com/frostney/GocciaScript/issues/3629)). The destination converts as Web IDL's `[AllowShared] Uint8Array`: a `Uint8Array` over a fixed-length `ArrayBuffer` or `SharedArrayBuffer`. A view of a resizable `ArrayBuffer` or a growable `SharedArrayBuffer` is a `TypeError`, because the signature has no `[AllowResizable]`.

### TextDecoder

Implements the [Encoding Standard TextDecoder](https://developer.mozilla.org/en-US/docs/Web/API/TextDecoder). See [MDN TextDecoder reference](https://developer.mozilla.org/en-US/docs/Web/API/TextDecoder) for the full API.

**GocciaScript differences:** None in what it decodes: it decodes every encoding of the Encoding Standard but the replacement encoding, under every label the standard gives them. Those are UTF-8, UTF-16LE and UTF-16BE; the 28 legacy single-byte encodings (`ibm866`, `iso-8859-2` to `-8`, `iso-8859-8-i`, `iso-8859-10`, `-13` to `-16`, `koi8-r`, `koi8-u`, `macintosh`, `windows-874`, `windows-1250` to `-1258` and `x-mac-cyrillic`); `x-user-defined`, which decodes bytes 0x80 to 0xFF as U+F780 to U+F7FF; and the seven legacy multi-byte encodings (`gbk`, `gb18030`, `big5`, `euc-jp`, `iso-2022-jp`, `shift_jis`, `euc-kr`). `"latin1"`, `"ascii"` and `"iso-8859-1"` name `windows-1252`, as they do in browsers, `"utf-16"` names `utf-16le`, `"sjis"` names `shift_jis` and `"gb2312"` names `gbk`. The replacement encoding's labels (`"iso-2022-kr"` and the others) are a `RangeError`, as the standard says. The `fatal` and `ignoreBOM` options are accepted. `TextEncoder` encodes UTF-8 only, as the standard defines it.

A label is looked up as the standard's "get an encoding" says: ASCII whitespace is stripped from its ends and ASCII letters are lowercased, nothing else, so `" LATIN1\n"` is `windows-1252` and a label with a non-ASCII character that lowercases to a letter of one (the Kelvin sign, U+212A) is a `RangeError`. Both arguments are converted, as Web IDL converts them, before the label is looked up: a Symbol label is a `TypeError`, and the options' `fatal` and `ignoreBOM` are read before an unknown label's `RangeError`. `encoding` answers the encoding's name, lowercased (`"windows-1252"`). The labels, each single-byte encoding's index (x-user-defined's included) and the indexes the multi-byte decoders read are generated constants, `source/generated/Generated.EncodingData.pas`, made by `scripts/generate-encoding-data.js` from one commit of the standard's repository (whatwg/encoding's `encodings.json` and `indexes.json`).

`decode`'s input converts as Web IDL's `AllowSharedBufferSource`: an `ArrayBuffer`, a `SharedArrayBuffer`, a typed array or a `DataView`. A resizable `ArrayBuffer`, a growable `SharedArrayBuffer` and every view of one are a `TypeError`, because the signature has no `[AllowResizable]`; `buffer.slice()` or `transferToFixedLength()` gives a fixed-length copy that decodes. A detached fixed-length buffer decodes as `""`.

The host decodes the bytes natively (`utf8Decode` in `Goccia.HostAPI`): it counts the text's code units, then writes them into one string of that length, which is charged against the memory limit before it is made. A `fatal` decoder that meets an ill-formed sequence stops there and throws before any text is made. The decoder charges each byte it reads to an instruction limit and checks the run's limits as it goes, so a deadline or an abort ends a long decode. It decodes a copy of a `SharedArrayBuffer`'s bytes (Encoding's `decode()` takes a copy of its input), since another thread can write them meanwhile; the copy is taken after the options are converted, counts against the memory limit until the decode ends, and is charged to an instruction limit and polled as it is made. With `{ stream: true }`, the bytes of a sequence that the input ends in the middle of are kept and decoded at the start of the next call.

UTF-16LE and UTF-16BE decode natively in the same way (`utf16Decode`), as the standard's shared UTF-16 decoder does: a lead surrogate followed by a trail surrogate is one code point; a lead surrogate followed by any other code unit is U+FFFD, and that code unit is decoded next; a lone trail surrogate is U+FFFD; an input that ends in a lead surrogate or in one byte of a code unit ends in one U+FFFD. With `{ stream: true }`, a lead surrogate at the end, and a byte after it, or an odd last byte, are kept for the next call. A leading U+FEFF in the decoder's own byte order is stripped unless `ignoreBOM` is set; the other byte order's mark decodes as U+FFFE.

A single-byte encoding decodes natively too (`singleByteDecode`): a byte below 0x80 is itself, any other the code point the encoding's index gives it, or U+FFFD where the index has none, and a `fatal` decoder throws a `TypeError` there instead. Each byte is one code unit, so the text is one string of the input's length, charged against the memory limit before it is made; a first pass charges the bytes to an instruction limit, and a `fatal` decoder finds a byte with no code point in it, before anything is allocated. A single-byte decoder keeps nothing between streaming calls and strips no byte order mark: TextDecoder strips a leading U+FEFF only for UTF-8 and UTF-16, so `EF BB BF` decodes as `"ï»¿"`. A `SharedArrayBuffer` is decoded from a copy, as for UTF-8.

The legacy multi-byte encodings decode natively too (`multiByteDecode`), each with its decoder in the standard: GBK and gb18030 share gb18030's, which reads index gb18030 for two bytes and index gb18030 ranges for four; Big5 reads index Big5, where four byte pairs decode to two code points each; EUC-JP reads index jis0208, and index jis0212 after 0x8F; Shift_JIS reads index jis0208 and decodes its EUDC range to U+E000-U+E757; EUC-KR reads index EUC-KR; and ISO-2022-JP switches between ASCII, JIS-Roman, half-width katakana and JIS X 0208 at its escape sequences. An error is one U+FFFD, and the bytes the standard restores (an ASCII byte after a lead byte, gb18030's bytes after its first, an unknown escape's) decode again after it; a `fatal` decoder throws a `TypeError` there instead. With `{ stream: true }`, the decoder's state (its lead bytes, and ISO-2022-JP's mode) is kept for the next call; a call without it ends the stream, and an input that ends inside a sequence ends in a U+FFFD, followed by any bytes the decoder restores (ISO-2022-JP's `1B 24` ends as `"\uFFFD$"`). These decoders strip no byte order mark. The text is counted, then written into one string of that length, charged against the memory limit before it is made, with the bytes charged to an instruction limit as for UTF-8; a `SharedArrayBuffer` is decoded from a copy.

### Blob and File

`Blob` and `File`, from the File API, are documented in [File API Built-ins](built-ins-file.md).

### URL

Implements the [WHATWG URL Standard](https://developer.mozilla.org/en-US/docs/Web/API/URL). See [MDN URL reference](https://developer.mozilla.org/en-US/docs/Web/API/URL) for the full API. A path, query, fragment, userinfo, opaque path and non-special host are percent-encoded as UTF-8 (a surrogate pair is one code point, a lone surrogate is U+FFFD); `URLSearchParams` encodes and decodes names and values as UTF-8 too.

A special-scheme host is parsed as the standard's host parser does: percent-decoded, refused when it holds a forbidden domain code point (a C0 control, space, `#`, `%`, `/`, `:`, `<`, `>`, `?`, `@`, `[`, `\`, `]`, `^`, `|` or DEL), and read as an IPv4 address when its last label is a number, so `http://0x7f.1/` is `http://127.0.0.1/`. An IPv6 address, in any scheme, is serialized in its compressed form (`http://[0:0::1]/` is `http://[::1]/`). A domain with a non-ASCII code point goes through UTS #46 ToASCII with the options the standard names, so `http://café/` is `http://xn--caf-dma/` and a domain IDNA refuses is a `TypeError`; the IDNA tables are Unicode 18.0.0's.

`URL.parse` and `URL.canParse` convert both arguments before they parse, so an argument whose `toString` throws throws from them too; only text that does not parse gives `null` or `false`.

The `protocol`, `host`, `hostname`, `port`, `pathname`, `search` and `hash` setters run the standard's parser on the value with the URL given and the setter's state override, as its API section says: tabs and newlines are removed, leading and trailing spaces are kept, and the parse stops where that state ends. So `url.port = "8080stuff"` sets port 8080, `url.pathname = "/a?b"` gives the path `/a%3Fb`, and `url.hostname = "h:1"` leaves the URL as it was. What the parse changed before it failed stays, as in the standard: `url.host = "h:99999"` sets the host and keeps the port.

web-platform-tests' URL parsing, origin, setter and IDNA data run as generated suites in `tests/built-ins/URL/wpt-*.js`, at the WPT revision in `tests/compliance/wpt-url.pin`; [Testing](testing.md) lists what each one checks.

### URLSearchParams

Implements the [WHATWG URLSearchParams](https://developer.mozilla.org/en-US/docs/Web/API/URLSearchParams). See [MDN URLSearchParams reference](https://developer.mozilla.org/en-US/docs/Web/API/URLSearchParams) for the full API.

**GocciaScript differences:** None -- full standard compliance.

The constructor's `init` converts as Web IDL's `(sequence<sequence<USVString>> or record<USVString, USVString> or USVString)`. An object with a `Symbol.iterator` method, read once, is a sequence: every pair is converted before any pair's length is checked, so a `toString` that throws in a later pair wins over an earlier pair of three items, and a `URLSearchParams` is read through its iterator like any other sequence. Any other object is a record of its own enumerable keys, in property order, where a Symbol key is a `TypeError`. Anything else converts as a string, without one leading `?`.

### Fetch runtime APIs

The focused WHATWG `fetch`, `Headers`, `Response`, `AbortController`, `AbortSignal`, `EventTarget`, `Event`, and `CustomEvent` surface is documented in [Fetch Runtime APIs](built-ins-fetch.md). `AbortSignal` inherits from `EventTarget`, so `addEventListener`, `onabort`, and the one-shot `abort` event are available; see [ADR 0104](adr/0104-whatwg-eventtarget-base.md).

### Async context (`node:async_hooks`)

`AsyncLocalStorage` and `AsyncResource` are provided by the CLI host as the import-only module `node:async_hooks` (`source/engine/prelude/asynchooks.js`), at Node's own address and with Node's named plus default exports. The engine propagates the async context, so a store survives `await` and every promise-reaction continuation. See [Async Context](built-ins-async-context.md) for the full surface and [ADR 0112](adr/0112-native-async-local-storage.md) for the mechanism and the scope cuts.

### DisposableStack / AsyncDisposableStack

Implements [Explicit Resource Management](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/DisposableStack). See [MDN DisposableStack reference](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/DisposableStack) for the full API.

**GocciaScript differences:** None -- full proposal compliance. Both `DisposableStack` (sync) and `AsyncDisposableStack` (async) are supported. `SuppressedError` is thrown when both the block body and a disposer throw, with `error` (body error) and `suppressed` (dispose error) properties.
