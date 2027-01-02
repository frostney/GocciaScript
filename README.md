# GocciaScript

<picture><source media="(prefers-color-scheme: dark)" srcset="./logo-dark.svg">![GocciaScript logo](./logo.svg)</picture>

A drop of JavaScript, built for embedding.

GocciaScript is an ECMAScript engine for embedding, with sensible defaults that
are easy to customize. An application embeds it to add scripting: the host
chooses the runtime surface, grants the capabilities a script may use, and
bounds a run by time, instructions and a memory budget. The budget bounds the
collected heap, not resident memory, so a hard ceiling also needs an
operating-system limit
([Garbage Collector](docs/garbage-collector.md#gated-growth-points)). Beyond the files of its own
project's static module graph, a script reaches no filesystem, network or
process unless the host grants it
([permissions](docs/permissions.md), [capability audit events](docs/capability-audit.md)),
and a run can be made deterministic, with a fixed clock and seeded randomness.
The host is a FreePascal application
([Embedding the Engine](docs/embedding.md)), or a program in C or a language that
calls C, through
[the shared library](docs/libgoccia.md).

[![test262 tests passing on main, live from the compatibility dashboard](https://img.shields.io/endpoint?url=https%3A%2F%2Fwww.gocciascript.dev%2Fapi%2Ftest262%2Fbadge)](https://www.gocciascript.dev/compatibility)
[![CI](https://github.com/frostney/GocciaScript/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/frostney/GocciaScript/actions/workflows/ci.yml)
[![Latest release](https://img.shields.io/github/v/release/frostney/GocciaScript?label=release)](https://github.com/frostney/GocciaScript/releases)

- **Conformance you can check.** test262, the official ECMAScript conformance
  suite, runs on every pull request that changes the engine and on main. When the run produces results
  and a cached main baseline graded under the same contract is available, a
  pull request that turns a passing test into a failure other than a timeout,
  compared in the same mode, fails CI. The
  [compatibility dashboard](https://www.gocciascript.dev/compatibility) shows
  the current result by area, rendered from the published reports.
- **Tested beyond the spec.** 40,000+ JavaScript tests run on every pull
  request that changes the engine, and on six targets on main, with
  differential suites checked against Bun and Vitest. The
  [results page](https://www.gocciascript.dev/results) shows how the latest
  runs went.
- **Fuzzed and memory-checked.** Every night the engine and its heap snapshot
  reader are [fuzzed](https://github.com/frostney/GocciaScript/actions/workflows/fuzz.yml),
  and the full test suite runs under FreePascal's heap checker and under
  Valgrind memcheck. A GC-stress sweep runs the test suite and the benchmark
  bundles with a nursery of a few kilobytes, so the collector runs constantly,
  and checks the heap after every collection
  ([GC stress](docs/contributing/tooling.md#gc-stress)).
- **In production.** GocciaScript is the engine behind
  [Shotcup](https://shotcup.dev)'s hosted sandboxes, where every run gets a
  fresh engine with hard limits.
- **Native, with nothing underneath.** Its own compiler, bytecode VM and
  garbage collector, built with FreePascal into native binaries: no Node.js,
  V8 or other runtime to install beside the binary (HTTPS on Linux uses the
  system's OpenSSL). Prebuilt for
  macOS and Linux (x64 and arm64) and Windows (x64 and x86), and embeddable
  in FreePascal applications and, as a shared library, in other languages.
- **Modern JavaScript and TypeScript.** ES modules, classes with private
  fields, async/await, Temporal, Intl, TC39 type annotations run directly, and
  a Vitest-compatible test runner. GocciaScript also tracks TC39 proposals,
  including stage 1 and 2, and `goccia:ast` gives formatters and codemods the
  tree GocciaScript's own parser produces.
- **Status: pre-1.0.** The language follows ECMAScript; the host API and
  command-line flags may change between releases, so pin a version and read
  the [changelog](CHANGELOG.md) before you upgrade.

```bash
curl -fsSL https://www.gocciascript.dev/install | sh
```

On Windows, `irm https://www.gocciascript.dev/install.ps1 | iex`; on macOS,
also `brew install frostney/tap/gocciascript`. Or try it in the
[Playground](https://www.gocciascript.dev/playground). Building from source
needs the FreePascal compiler; see [Getting Started](#getting-started).

GocciaScript provides a Node.js or Web API capability when it fits the vision
and cannot be shimmed in userland, and leaves what userland or npm can shim to
userland; see [Node compatibility](#node-compatibility-to-a-degree). What it
provides is a small runtime around the language, which a host can leave out
altogether with a bare engine (`TGocciaEngine.Bare`), not a Node.js or browser
environment.

## Embed it

Native hosts can embed GocciaScript to run portable JavaScript with
application-specific globals, functions and [values it holds](docs/embedding.md#values), [native modules](docs/embedding.md#native-modules), modules it
[supplies as source or bytecode on first import](docs/embedding.md#provided-modules),
[compiled code it keeps across runs](docs/embedding.md#module-compile-cache),
[bytes it shares with a script without a copy](docs/raw-values.md#sharing-native-bytes-with-a-script),
[built-ins it holds before a script runs without setting them up](docs/raw-values.md#holding-a-built-in-before-a-script-runs), capabilities,
and limits. A host can inspect what a script function closed over, its source and its captured bindings
([Reading a closure](docs/raw-values.md#reading-a-closure)), as input to its own way of running the function elsewhere.
A host can
grant or withhold `fetch`'s network access through the `net` capability
([Fetch Transport](docs/embedding.md#fetch-transport)), mark sandbox paths
read-only, bound a run with a timeout or measure its charged instructions
([Execution Limits](docs/embedding.md#execution-limits)), including one
instruction budget shared by the engines of a job
([Sharing an instruction budget](docs/embedding.md#sharing-an-instruction-budget)), and cancel it from
another thread
([Aborting a Run from Another Thread](docs/embedding.md#aborting-a-run-from-another-thread)). The timeout takes
effect at the engine's next check, so a native call blocked outside the engine
is not interrupted until it returns; give such calls their own deadlines or
isolate the process. A host can also snapshot the object graphs the snapshot
codecs cover and restore them in a fresh engine. A graph it cannot write is
refused, and the host resumes by replay instead; a run paused at a checkpoint
still holds pending promises with no codec, so its snapshot is refused today
([Heap Snapshots](docs/heap-snapshots.md)). See
[Embedding the Engine](docs/embedding.md).

A program in C, Rust, C# or another language that calls C uses `libgoccia`, the
engine as a shared library.
[Your First Program with libgoccia](docs/libgoccia-tutorial.md) goes from the
download to a script that calls a function of the program.

An engine starts with the recommended language profile and without dynamic code
generation. A host changes that with a few knobs, one by one; there are no
presets:

- the switches of `Engine.Profile` (a `TLangProfile`) turn on the ECMAScript
  forms the recommended profile leaves out (`--compat-*` on the command-line
  hosts);
- its `FunctionCtor` switch turns on the `Function()` constructor
  (`--unsafe-function-constructor`);
- its `ShadowRealm` switch keeps the `ShadowRealm` global
  (`--unsafe-shadowrealm`).

The host removes the global `eval()` in every case; no switch keeps it.

[Embedding — Changing the Defaults](docs/embedding.md#changing-the-defaults)
documents each knob.

The runtime a host installs has `fetch` (reaching only the hosts the `net`
capability grants), `URL`, `TextEncoder`/`TextDecoder`, `Blob`,
`AbortController` and `EventTarget` today; sandbox mode adds a virtual
filesystem and Node.js compatibility to a degree. The Web APIs React
server rendering relies on, such as `MessageChannel`, `ReadableStream` and
`crypto`, are planned ([#1562](https://github.com/frostney/GocciaScript/issues/1562));
none of them ships yet.

## Where it is going

These are the goals [VISION.md](VISION.md) sets. The stable C ABI and
`.gcbundle` are planned; neither ships yet.

- **Conformance.** All of test262 in every mode it requires, strict and
  non-strict, Annex B and staging included. Progress is on the
  [compatibility dashboard](https://www.gocciascript.dev/compatibility).
- **Performance.** Excellent performance matters in an engine people embed.
  `.gcbundle` bytecode artifacts, a baseline JIT on every target (today only
  Linux x86-64 has one) and a compiled executable are planned. The
  [Performance page](https://www.gocciascript.dev/performance) shows the
  current measurements, and [Benchmarks](docs/benchmarks.md) explains them.
- **1.0.** A stable C ABI and public API, all of test262, and `.gcbundle`.

## Reference host: a sandbox for AI agents

`GocciaRunner`'s sandbox mode is a reference host and an example of what an
embedder can build on the capability model, the virtual filesystem and the
runtime extensions: a runtime for code that AI agents generate. It copies
explicit host paths into an in-memory
virtual filesystem, runs an entry script with host-owned limits, and reports
sandbox changes as a diff. Copies are snapshots, not live mounts, and scripts
receive no ambient host filesystem access.

```javascript
// agent-workspace/main.js
import fs from "fs";

const input = fs.readFileSync("/task.txt", "utf8");
fs.mkdirSync("/out", { recursive: true });
fs.writeFileSync("/out/result.txt", input.toUpperCase());
```

```bash
GocciaRunner agent-workspace/main.js \
  --copy agent-workspace/task.txt \
  --timeout=5000 \
  --diff
```

(From a source build, the binary is `./build/GocciaRunner` after
`lwpt build runner`.)

The entry file lands at `/main.js` and the copied input at `/task.txt`.
Nothing the script writes reaches the host unless the host asks for it: an
input copied with `--copy-rw` instead of `--copy` has the files a successful
run changed inside it written back to their host paths, and everything else in
the virtual filesystem is discarded. A program that only reports and a program
that fixes are therefore the same program, and the difference is a word on the
host's command line. See
[Permissions — Sandbox mode](docs/permissions.md#sandbox-mode).

The host can also define globals, virtual modules, network grants
(`--allow-net`), instruction and memory limits, deterministic time/randomness, and
application-specific APIs. See [Build System — GocciaRunner sandbox mode](docs/build-system.md#gocciarunner-sandbox-mode)
and [Built-ins — Sandbox Modules](docs/built-ins.md#sandbox-modules).

## ECMAScript implementation and recommended profile

GocciaScript implements core ECMAScript and runs the official test262 corpus on
every PR that changes the engine and on main. The exact current result is rendered from published
main-branch data on the live
[ECMAScript compatibility dashboard](https://www.gocciascript.dev/compatibility);
canonical prose does not freeze a historical percentage.

The recommended language profile is modern by default, so new code stays
explicit, and each core form it disables has a flag a host can turn on. It is
product policy, not the implementation ceiling. Standard core forms disabled by default all have
explicit compatibility paths:

| Form | Default | Enablement / exposure |
|------|---------|-----------------------|
| `var` | Disabled | `--compat-var` |
| traditional `function` syntax | Disabled | `--compat-function` |
| `==` / `!=` | Disabled | `--compat-loose-equality` |
| ASI | Disabled | `--compat-asi` |
| labels | Disabled | `--compat-label` |
| traditional `for(;;)` | Disabled | `--compat-traditional-for-loop` |
| `for...in` | Disabled | `--compat-for-in-loop` |
| `while` / `do...while` | Disabled | `--compat-while-loops` |
| `arguments` | Disabled | `--compat-arguments-object` |
| non-strict Script semantics and `with` | Strict / disabled | `--compat-non-strict-mode` |
| `eval` | Not installed | none: the host removes it |
| `Function()` | Disabled | `--unsafe-function-constructor` |
| `ShadowRealm` | Not installed | `--unsafe-shadowrealm` |
| `escape` / `unescape` | Not installed | `--compat-annex-b` |
| HTML-like comments (`<!--`, `-->`) | Disabled | `--compat-annex-b` (Script code only) |

Annex B's legacy browser features are part of the test262 conformance target.
New ones, such as `escape` and `unescape`, go behind `--compat-annex-b`, which
the test262 runner's profile has on, and the ones that already ship stay as
they are, except HTML-like comments, which moved behind the flag; see
[ADR 0177](docs/adr/0177-annex-b-is-part-of-the-test262-conformance-target.md)
and [ADR 0222](docs/adr/0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md).
See [Language](docs/language.md) and [Language Tables](docs/language-tables.md)
for the detailed semantics and feature matrix.

## TC39 Type Annotations and `--strict-types`

GocciaScript implements the official
[TC39 Type Annotations proposal](https://tc39.es/proposal-type-annotations/) and
its types-as-comments runtime model. Supported annotations have no runtime
effect by default. GocciaScript additionally provides the optional
`--strict-types` extension, which enforces supported annotations and relevant
inferred primitive contracts at runtime.

`--strict-types` is a runtime contract extension, not a replacement for a static
structural type checker such as `tsc`. See
[Type Annotations](docs/type-annotations.md) for the supported syntax and its
parsing rules.

## Node compatibility, to a degree

GocciaScript provides a Node.js capability when it fits the vision and cannot
be shimmed in userland, and leaves what userland can shim to userland. The
same rule covers CommonJS, the general `node:` modules and Web APIs; see
[Module Resolution](docs/module-resolution.md) for how to bring a package in.
What GocciaScript provides: `node:async_hooks`; bare-specifier lookup through
`node_modules` (ESM only, a subset of Node's resolver), which is opt-in with
`--allow-import=node_modules`;
and a Node-compatible `fs` API over a virtual filesystem, which
`GocciaRunner`'s sandbox mode provides:

- synchronous forms such as `readFileSync`, `writeFileSync`, `mkdirSync`,
  `readdirSync`, `statSync`, `rmSync`, `renameSync`, and `copyFileSync`;
- Node-shaped callback forms for the same operation families;
- `fs.promises` forms, `Stats` objects, and Node-shaped filesystem errors;
- `fs.globSync`, `fs.glob` and `fs.promises.glob` for names, with content
  and fuzzy-name search in `goccia:search`
  ([Sandbox Search Built-ins](docs/built-ins-sandbox-search.md)).

The documented method set never reaches the ambient host filesystem. See
[Sandbox Modules](docs/built-ins.md#sandbox-modules)
for supported options, return types, error shapes, and method-level deviations.
An embedder can mark parts of the virtual filesystem read-only; a script's
writes there fail with `EROFS` (see
[Running Programs over Files in Memory](docs/sandbox-host.md#the-files)).

## Runtime and toolchain features

The default profile includes modern ECMAScript forms such as `let`/`const`,
arrow functions, classes with private fields, `for...of`, async/await, ES
modules, decorators, and proposal-compatible type syntax.

### Built-in Objects

Core built-ins include `Math`, `JSON`, `Object`, `Function`, `Array`, `Boolean`,
`Number`, `BigInt`, `String`, `RegExp`, `Symbol`, `Set`, `Map`, `WeakSet`,
`WeakMap`, `WeakRef`, `FinalizationRegistry`, `Promise`, `Temporal`, `Intl`,
`Iterator`, `DisposableStack`, `AsyncDisposableStack`, `Proxy`, `Reflect`,
`ArrayBuffer`, `SharedArrayBuffer`, `DataView`, `Atomics`, and TypedArrays
(`Int8Array`, `Uint8Array`, `Uint8ClampedArray`, `Int16Array`, `Uint16Array`,
`Int32Array`, `Uint32Array`, `Float16Array`, `Float32Array`, `Float64Array`,
`BigInt64Array`, `BigUint64Array`), alongside the global functions `atob` and
`btoa`. The command-line hosts (`GocciaRunner`, `GocciaREPL`,
`GocciaTestRunner`, and `GocciaBenchmarkRunner`) add the global functions
`queueMicrotask` and `structuredClone`, and
`console`, `performance`, `fetch`, `Headers`, `Response` ([WHATWG Fetch](https://fetch.spec.whatwg.org/) — `GET`, `HEAD`, `POST`, `PUT`, `PATCH`, and `DELETE`),
`AbortController`, `AbortSignal`, `EventTarget`, `Event`, `CustomEvent`, `ErrorEvent`, `PromiseRejectionEvent`, `reportError`, `URL`,
`URLSearchParams`, `TextEncoder`, `TextDecoder`, `Blob` and `File` ([File API](https://w3c.github.io/FileAPI/)). The global object is an `EventTarget`: an exception in an event listener, a timer or a queued callback is reported to its `error` event ([The global object's error event](docs/built-ins-fetch.md#the-global-objects-error-event)), and a promise left rejected to its `unhandledrejection` event ([its promise rejection events](docs/built-ins-fetch.md#the-global-objects-promise-rejection-events)). Error constructors include `Error`, `EvalError`, `TypeError`,
`ReferenceError`, `RangeError`, `SyntaxError`, `URIError`, `AggregateError`,
`SuppressedError`, and `DOMException`.

Non-standard data-format APIs and SemVer are import-only Goccia runtime modules, not auto-installed globals: `goccia:csv`, `goccia:json5`, `goccia:jsonl`, `goccia:toml`, `goccia:tsv`, `goccia:yaml`, and `goccia:semver`. They expose named exports only; use `import * as CSV from "goccia:csv"` when you want the namespace-object shape. There is no default export.

`goccia:ast` is an experimental runtime module behind `--experimental-ast`. It exposes one `parse` function that returns a source file's statement structure — kinds, offsets, line/column, nesting — plus its comments and, on request, every token (`tokens: true`), its expressions, object properties, parameters, class members, module specifiers and import attributes, and the erased type syntax — annotations, generics, overload signatures, `this` parameters and `declare module` names (`expressions: true`), and per-call language compatibility modes (`compat: [...]`), so a lint rule, a formatter, a codemod or a check that needs to know what is code can be a GocciaScript program. Every offset and position is into the text that was passed, including for a `.tsx` file the engine rewrote before parsing. See [AST Built-ins](docs/built-ins-ast.md), [ADR 0117](docs/adr/0117-javascript-visible-ast-module.md), [ADR 0118](docs/adr/0118-original-file-source-ranges.md), [ADR 0161](docs/adr/0161-goccia-ast-reports-type-level-declarations-by-kind.md), [ADR 0162](docs/adr/0162-the-parse-tree-reaches-expressions-on-request-through-one-child-enumeration.md), [ADR 0163](docs/adr/0163-goccia-ast-reports-the-committed-token-stream.md), [ADR 0168](docs/adr/0168-goccia-ast-reports-the-children-of-type-only-module-statements.md), [ADR 0172](docs/adr/0172-goccia-ast-reports-erased-type-syntax-recorded-on-request.md), and [ADR 0302](docs/adr/0302-goccia-ast-parse-accepts-per-call-language-modes.md).

`node:async_hooks` is an import-only module too, at Node's own address. It exports `AsyncLocalStorage` and `AsyncResource`, named and on the default export; the `async_hooks` observer API (`createHook`, `executionAsyncId`, and the rest) is out of scope. The engine propagates the async context, so a store bound with `run` survives `await` and every promise-reaction continuation. See the [Async Context reference](docs/built-ins-async-context.md) and [ADR 0112](docs/adr/0112-native-async-local-storage.md).

Native FFI needs an explicit `ffi` grant (`--allow-ffi[=<library>,...]` or `"allow-ffi"` in a config file's `permissions` block). It provides native-layout structures, unions, fixed-length arrays, access to native memory through them, callbacks, function pointers, and guarded library lifetimes through GocciaScript's custom bidirectional ABI machinery. See the [FFI reference](docs/built-ins-ffi.md) and [ADR 0095](docs/adr/0095-custom-bidirectional-ffi-abi-engine.md).

See [Built-in Objects](docs/built-ins.md) for the complete API reference.

## Example

```javascript
class CoffeeShop {
  #name = "Goccia Coffee";
  #beans = ["Arabica", "Robusta", "Ethiopian"];
  #prices = { espresso: 2.5, latte: 4.0, cappuccino: 3.75 };

  getMenu() {
    return this.#beans.map((bean) => `${bean} blend`);
  }

  calculateTotal(order) {
    return order.reduce((total, item) => total + (this.#prices[item] ?? 0), 0);
  }

  get name() {
    return this.#name;
  }
}

const shop = new CoffeeShop();
const order = ["espresso", "latte"];
const total = shop.calculateTotal(order);

console.log(`Welcome to ${shop.name}!`);
console.log(`Your order total: $${total.toFixed(2)}`);
```

## Getting Started

### Install

Prebuilt binaries ship with every release and every nightly for macOS and
Linux (x64 and arm64) and Windows (x64 and x86):

```bash
# macOS and Linux
curl -fsSL https://www.gocciascript.dev/install | sh

# a pinned version
curl -fsSL https://www.gocciascript.dev/install | GOCCIA_VERSION=0.17.0 sh

# macOS and Linux, with Homebrew
brew install frostney/tap/gocciascript
```

```powershell
# Windows PowerShell
irm https://www.gocciascript.dev/install.ps1 | iex
```

The installers put `GocciaRunner`, `GocciaTestRunner` and `GocciaREPL` on your
`PATH`. Each [release archive](https://github.com/frostney/GocciaScript/releases)
carries the whole toolchain; see
[Installing GocciaScript](docs/installation.md) for other directories, installing
from an archive and removing it again. The binaries
need only libraries the operating system provides: HTTPS uses the platform's
TLS stack (OpenSSL on Linux), and `Intl` uses the system ICU when present and
embedded data otherwise. From 0.19.0, each release and the nightly also carry
`GocciaRunner` and `GocciaTestRunner` as `wasm32-wasip1` WebAssembly modules
for a WASI host, with ICU's data file beside them; see
[WebAssembly](docs/webassembly.md#publishing).

### Build from source

Building needs the [FreePascal](https://www.freepascal.org/) compiler (`fpc`)
3.3.1 from [fpc-toolchain](https://github.com/frostney/fpc-toolchain), build
`3.3.1-b5` or later: the engine ([docs/engine](docs/engine/README.md)) relies on its
native thread-local variables and code generator fixes. The FPC 3.2.2 that
package managers install builds only the code outside `source/engine`.
[lwpt](https://github.com/frostney/lwpt) 1.0 or later builds, tests and formats
the project, and stops with a message on a compiler that is not 3.3.1.

A 32-bit x86 build, such as `i386-win32`, does its `Double` arithmetic in
SSE2, so it runs only on a Pentium 4, Athlon 64 or later CPU
([ADR 0191](docs/adr/0191-fpc-i386-builds-compute-doubles-in-sse2.md)).

CI builds with the build [`toolchain.lock`](toolchain.lock) pins. Install it
from the checkout's root, then lwpt, which compiles with the `fpc` on the `PATH`
([Build System — Prerequisites](docs/build-system.md#prerequisites)). On Linux
it needs `xz` to unpack, and the build needs GCC and the C library's files to
link: on Debian and Ubuntu, `apt-get install gcc libc6-dev xz-utils`:

```bash
curl -fsSL https://raw.githubusercontent.com/frostney/fpc-toolchain/main/scripts/install.sh | sh -s -- --lock toolchain.lock --default
curl -fsSL https://raw.githubusercontent.com/frostney/lwpt/main/scripts/install.sh | INSTALL_DIR="$HOME/.local/bin" sh
export PATH="$HOME/.local/bin:$HOME/.local/share/fpc-toolchains/bin:$PATH"
```

Put the last line in your shell's profile too.

On Windows, PowerShell installs both, puts them on the `PATH` of the session and
builds:

```powershell
& ([scriptblock]::Create((irm https://raw.githubusercontent.com/frostney/fpc-toolchain/main/scripts/install.ps1))) -Lock toolchain.lock
$env:PATH = "$(Resolve-Path $env:LOCALAPPDATA\fpc-toolchains\toolchains\3.3.1\bin\*-win64);$env:PATH"
irm https://raw.githubusercontent.com/frostney/lwpt/main/scripts/install.ps1 | iex
$env:PATH = "$env:USERPROFILE\bin;$env:PATH"
lwpt build --mode release runner testrunner repl
```

On macOS and Linux:

```bash
# Dev build of everything
lwpt build

# Production build
lwpt build --mode release

# Build the runner only
lwpt build runner
```

See [Build System](docs/build-system.md#build-commands) for build modes,
targets, clean builds, and troubleshooting. The commands below use
`./build/<tool>` from a source build; with an installed release, drop the
`./build/` prefix.

### Run a Script

```bash
lwpt build runner && ./build/GocciaRunner example.js
printf "const x = 2 + 2; x;" | ./build/GocciaRunner --print
```

By default, the runner is silent about the script's last evaluated value.
Pass `--print` to emit it; use `--output=json` for programmatic consumers. See
[Build System](docs/build-system.md#compile-and-run) for runner options,
JSON output, sandbox execution, import maps, config files, and
resource limits.

### Run via Bytecode

Scripts, tests, benchmarks, and the REPL compile to bytecode and run in the
engine's VM, and `GocciaBundler` compiles source to the public `.gbc` artifact.

```bash
./build/GocciaRunner example.js
./build/GocciaBundler example.js
./build/GocciaRunner example.gbc
```

See [Bytecode VM](docs/bytecode-vm.md) for the compiler and VM architecture.
Module artifacts can also satisfy imports: use `GocciaRunner
--prefer-bytecode app.mjs` for disk companions, or import a `.gbc` file
explicitly ([Precompiled bytecode modules](docs/bytecode-loading.md)). Loading
checks that the artifact's compile profile matches the engine.

### Reproduce An Execution

Use one fixed JavaScript-visible clock, UTC time zone, `en-US` default locale, and portable random stream:

```bash
./build/GocciaRunner example.js --deterministic
./build/GocciaRunner example.js --deterministic=42   # other random numbers, the same on every run
```

The number is a [seed](docs/host-environment.md#seeds): run a program under a thousand of them, and repeat a failing run from its seed alone.

Timeouts and profiling still use the real monotonic clock. The equivalent config key is `"deterministic": true`, or the seed; embedders can inject their own clock and RNG providers through the engine host environment.

For repeatable profile counts across a file or directory, use `--profile-deterministic --profile-output=counts.json`; timing fields are zero. See [Profiling](docs/profiling.md#directories-and-deterministic-captures). `--profile=compile` reports lex, parse and compile time and the compiler's work per source function, before execution ([Profiling — Compile Profile](docs/profiling.md#compile-profile---profilecompile)).

For custom providers, pass a JavaScript module to `--host-environment` or implement the Pascal host interfaces. See [Host Environment](docs/host-environment.md) for both examples and the provider contract.

### Wait Without Waiting

`--virtual-timers` gives a script `setTimeout` and `setInterval` on a virtual clock. A wait of three days takes no real time, and `Date` reads three days later:

```bash
./build/GocciaRunner example.js --virtual-timers
```

The config key is `"virtual-timers": true`. Do not use it for a script that waits for a server or another program: its waits are over at once. See [Virtual Timers](docs/virtual-timers.md).

### Start the REPL

```bash
lwpt build repl && ./build/GocciaREPL
```

### Run Tests

GocciaScript has 40,000+ JavaScript end-to-end tests, covering language features, built-in objects, and edge cases.

Some test directories request permissions in their configs, so accept them for
the run with `-P` (or trust the suite once per checkout with
`./build/GocciaTestRunner --trust tests/` and drop `-P`):

```bash
lwpt build testrunner
bash fixtures/ffi/build.sh  # once in a new checkout: the library the FFI tests load
./build/GocciaTestRunner -P tests
```

The test runner supports Vitest-compatible external and inline snapshots,
property shapes, asymmetric matchers, custom serializers, and `-u` updates.
Importing `vi` from `"vitest"` resolves to a bundled compatibility shim, so
suites written against `vi.fn`, `vi.spyOn`, and factory-form `vi.mock` (a
synchronous arrow factory returning an object literal — no automock, no
spread-based partial mock) run unmodified. An embedder can
[opt in to the shim](docs/testing-api.md#the-vitest-compatibility-shim) without
the testing globals; see
[Test Framework API](docs/testing-api.md) for the full factory constraints and
the members that are not implemented.
See [Testing](docs/testing.md) for test organization and [Build System](docs/build-system.md#compile-and-test) for runner options.

### Run Benchmarks

```bash
lwpt build benchmarkrunner && ./build/GocciaBenchmarkRunner benchmarks
./build/GocciaBenchmarkRunner benchmarks/fibonacci.js
```

The benchmark runner auto-calibrates iterations per benchmark, reports ops/sec with variance (CV%) and engine-level timing breakdown (lex/parse/compile/execute). Output formats: `console` (default), `text`, `csv`, `json`, `compact-json` (the same envelope as `json` without `build`, `memory`, `stdout`, or `stderr`). Calibration and measurement parameters are configurable via [environment variables](docs/benchmarks.md#configuring-benchmark-parameters). Retained AWFY and JetStream reference measurements are published through the [Performance page](https://www.gocciascript.dev/performance).

## Recommended-profile quick tour

The recommended profile favors modern, explicit forms. The corresponding core
ECMAScript forms remain implemented through the compatibility paths listed
above:

- **Arrow functions and methods by default** —
  ``const greet = (name) => `Hello, ${name}!`;``; traditional `function`
  syntax uses `--compat-function`.
- **Iterator-oriented loops by default** — use array methods, iterators, or
  `for...of`; traditional `for(;;)`, `for...in`, `while`, and `do...while`
  each have targeted compatibility flags.
- **Classes** with private fields — `class Account { #balance = 0; ... }`
- **ES modules** — default, named, and namespace imports/exports are supported; project code prefers named exports for clarity.
- **Strict equality by default** — `===` and `!==` (`==`/`!=` require `--compat-loose-equality`)

Beyond the static imports of its own project a script reaches nothing by default: other host reads, computed dynamic imports, `fetch` over the network (a [`data:` URL](docs/built-ins-fetch.md#data-urls) needs no grant), FFI, and `node_modules` are all refused with `PermissionDenied` (thrown, or the rejection of the promise a dynamic `import()` or `fetch` returns) until the host grants them with `--allow-read`, `--allow-net`, `--allow-ffi`, or `--allow-import` (or a config file's `permissions` block). A deny always wins. See [Permissions](docs/permissions.md).

A config file's `permissions` block is only a request: its grants take effect once the user trusts the config (`--trust <path>`) or accepts it for one run (`-P`). A block that only denies needs no trust. See [Permissions — Config trust](docs/permissions.md#config-trust).

The CLI tools share WHATWG-style import map support with `--import-map=<file.json>`, `--alias key=value`, and automatic `goccia.json` discovery for project-level module aliases. Host-supplied dependencies should normally be configured as virtual ES modules with `--module`, `--modules`, or a config `modules` object; they participate in the same import pipeline as filesystem modules. Global injection remains supported for compatibility.

An import-map entry can also name a `github:` provider package. `GocciaRunner --add` and `--install` pin it in `goccia.lock.json`, and a run loads it once the `import` capability grants it (`--allow-import=github`). See [Provider Imports](docs/provider-imports.md).

Structured data files and text assets can also be imported directly:

```javascript
import { name, version } from "./package.json";
import { name as packageName } from "./config.toml";
import { name as appName } from "./config.yaml";
import { content, metadata } from "./README.md";
```

Runtime parsers are available through named Goccia modules for JSON5, TOML, YAML, JSONL, CSV, and TSV. See [Built-in Objects](docs/built-ins.md) and [Language](docs/language.md) for the full data format reference.

```javascript
import * as TOML from "goccia:toml";
import * as YAML from "goccia:yaml";

TOML.parse(sourceText); // TOML 1.1.0 configuration data
YAML.parse(sourceText); // block scalars, anchors/aliases, merge keys, YAML 1.2 tags
```

See [Language](docs/language.md#modules) and [Architecture Decision Records](docs/adr/) for the full conformance details.

JSONL parsing is also available from `goccia:jsonl` via `parse(text)` and `parseChunk(text)`, and `.jsonl` files can still be imported as structured-data modules.

**Async/await** with full Promise support, including top-level `await`:

```javascript
const fetchData = async () => {
  const result = await Promise.resolve({ status: "ok" });
  return result;
};

// Top-level await (ES2022+)
const data = await fetchData();
```

**Strict equality by default** — `===` and `!==`; `==` and `!=` are available only with `--compat-loose-equality`.

For a full guided walkthrough, see the [Tutorial](docs/tutorial.md). For the
complete implementation, default-profile, and compatibility-path detail, see
[Language](docs/language.md).

## FreePascal and native embedding

An embedder can [pump asynchronous host work](docs/raw-values.md#asynchronous-host-work) alongside JavaScript promises and built-in work.

FreePascal builds GocciaScript's native binaries, so the engine needs no other
runtime underneath, and it is the toolchain for releases and the documented
embedding API. Delphi support is planned for a later release
([ADR 0188](docs/adr/0188-the-delphi-projects-and-the-wasm-test-runner-leave-with-the-old-engine.md)).

Embedding is covered under [Embed it](#embed-it) and in
[Embedding the Engine](docs/embedding.md).

## Architecture

GocciaScript runs every program through one pipeline: the source pipeline (preprocessors, lexer, parser) builds an AST, the engine's compiler (`Goccia.Compiler`) turns it into register bytecode, and its VM (`Goccia.VM`) runs it:

```mermaid
flowchart LR
    Source["Source Code"] --> Preprocessors["Preprocessors"] --> Lexer --> Parser --> AST
    AST --> Compiler["Bytecode Compiler"] --> VM["VM"] --> Result["Result"]
```

Every value is one NaN-boxed 64-bit `TValue`: numbers never allocate, and strings, objects and the other heap things are cells in a generational heap with a moving nursery and a mark-and-sweep old space (`Goccia.Core`). Objects keep their properties in shapes shared through a transition tree, which inline caches key on. The VM interprets the bytecode (`Execute`, with `FastLoop` for the hot instructions); on Linux x86-64 a baseline JIT and an optimizing tier compile hot functions. Hosts drive the engine through `TGocciaEngine` (`Goccia.Embed`); an engine stays on the thread that made it. Releases up to 0.14 also offered a tree-walk interpreter as a second execution mode; GocciaScript 0.15.0 removed it ([ADR 0138](docs/adr/0138-bytecode-is-the-only-way-gocciascript-executes.md)).

See [Architecture](docs/architecture.md) for the pipeline and layers, [Bytecode VM](docs/bytecode-vm.md) for bytecode execution, [Core patterns](docs/core-patterns.md) for implementation patterns, and [GocciaScript Context](CONTEXT.md) for canonical terminology.

## Design Principles

- **Explicitness**: Modules, classes, methods, and properties use explicit, descriptive names even at the cost of verbosity. Shortcuts are avoided.
- **OOP over everything**: Rely on type safety of specialized classes rather than generic data structures.
- **Define vs Assign**: `Define` creates a new variable binding; `Assign` changes an existing one. These are distinct operations throughout the codebase (see [Core patterns](docs/core-patterns.md#define-vs-assign)).
- **An engine belongs to its thread**: The engine's state (heap, shapes, built-ins, job queue) lives in threadvars, so values never cross threads. A thread can have several engines, and a call on one makes it current; code outside the engine keeps its state in parameters and objects.
- **Root values across allocations**: The collector moves young cells, so native code keeps the values it needs on the temporary root stack (`PushRoot`, `RootAt`, `PopRoots`) instead of in Pascal locals.

See [Core patterns](docs/core-patterns.md) and [Architecture](docs/architecture.md) for the design rationale.

## Documentation

| Document | Description |
|----------|-------------|
| [Vision](VISION.md) | Why GocciaScript exists: an ECMAScript engine for embedding, its conformance and performance goals, and the AI-agent sandbox as a reference host |
| [Questions and Answers](docs/questions.md) | Short answers on scope, compatibility, TypeScript, Node.js, the sandbox and production use |
| [Tutorial](docs/tutorial.md) | Your first GocciaScript program — a guided walkthrough for newcomers |
| [Language](docs/language.md) | ECMAScript support, recommended defaults, compatibility flags, and rationale |
| [Language Tables](docs/language-tables.md) | Quick-reference: ECMAScript feature matrix and TC39 proposal status |
| [Type Annotations](docs/type-annotations.md) | TypeScript-compatible type syntax, `--strict-types`, and the `<` disambiguation rules |
| [Built-in Objects](docs/built-ins.md) | Available built-ins and API reference |
| [FFI Built-ins](docs/built-ins-ffi.md) | Native libraries, aggregate types, native memory, callbacks, function pointers, lifetimes, and safety limits |
| [AST Built-ins](docs/built-ins-ast.md) | The experimental `goccia:ast` module: statement and expression views, type syntax, ranges, tokens, and comments |
| [Temporal Built-ins](docs/built-ins-temporal.md) | Temporal API: dates, times, durations, time zones |
| [Binary Data Built-ins](docs/built-ins-binary-data.md) | ArrayBuffer, SharedArrayBuffer, TypedArray API |
| [File API Built-ins](docs/built-ins-file.md) | `Blob` and `File` |
| [Sandbox Search Built-ins](docs/built-ins-sandbox-search.md) | `fs.globSync`, and `grep` and `fuzzyFind` from `goccia:search`, with their shared test vectors |
| [Async Context](docs/built-ins-async-context.md) | `node:async_hooks`: `AsyncLocalStorage`, `AsyncResource`, and what propagates |
| [Errors](docs/errors.md) | Error types, parser/runtime display, `Error.cause`, `try`/`catch`/`finally` |
| [JSON Output](docs/json-output.md) | The `--output=json` and `--output=compact-json` envelopes, including errors and timeouts |
| [Architecture](docs/architecture.md) | Pipeline, main layers, scopes, errors, microtask queue, design direction |
| [Bytecode VM](docs/bytecode-vm.md) | Compiler, opcodes, register VM, `.gbc` format |
| [Core patterns](docs/core-patterns.md) | Recurring implementation patterns |
| [GocciaScript Context](CONTEXT.md) | Canonical project terminology and glossary |
| [Value System](docs/value-system.md) | NaN-boxed values, heap cells, shapes, property access and conversions |
| [Garbage Collector](docs/garbage-collector.md) | Generational GC: moving nursery, mark-and-sweep old space, contributor rules, stress tooling |
| [Adding Built-in Types](docs/adding-built-in-types.md) | Step-by-step guide for adding new built-in types |
| [Adding a `goccia:` Module](docs/adding-host-modules.md) | One worked example of a module that scripts import, from its natives to its tests |
| [Embedding the Engine](docs/embedding.md) | Embedding GocciaScript in FreePascal applications |
| [Your First Program with libgoccia](docs/libgoccia-tutorial.md) | From the download of the shared library to a script that calls a function of your C program, and the same in Rust, C# and Nim |
| [Embedding with libgoccia](docs/libgoccia.md) | Hosts in C and languages that call C: ownership, errors, threads, async programs, limits, permissions, modules, unloading and versions |
| [libgoccia Reference](docs/libgoccia-reference.md) | Every type, constant and function of the shared library, generated with its header |
| [Raw Engine Values](docs/raw-values.md) | Pascal code on the engine's own values: rooting, natives, shared bytes, closures |
| [Heap Snapshots](docs/heap-snapshots.md) | Writing and restoring heaps, the pause checkpoint, codecs, and `--heap-snapshots` test diagnostics |
| [Module Resolution](docs/module-resolution.md) | Resolution order, opt-in `node_modules` lookup, and the deviations from Node |
| [Provider Imports](docs/provider-imports.md) | `github:` import-map entries, `goccia.lock.json`, the `.goccia` cache, and verify on load |
| [Virtual Module Configuration](docs/virtual-modules.md) | CLI, config-file, and embedding reference for host-supplied modules |
| [Several Engines on One Thread](docs/several-engines.md) | Pascal hosts with more than one engine on a thread: calls between them, limits and what is refused |
| [Running Programs over Files in Memory](docs/sandbox-host.md) | Pascal hosts that run untrusted or generated programs: the files, quotas, nested runs, limits and outcomes |
| [Running an Engine in Steps](docs/running-in-steps.md) | Pascal hosts with a loop of their own: calls, pending work and timers in real time |
| [Modules the Host Supplies Later](docs/late-modules.md) | Pascal hosts whose modules take time to arrive, or have names not known in advance |
| [Virtual Timers](docs/virtual-timers.md) | `--virtual-timers`: `setTimeout` for a script, what `Date` reads after a wait, and when not to use it |
| [Host Environment](docs/host-environment.md) | Injecting JavaScript-visible clock, time-zone, and random providers |
| [Permissions](docs/permissions.md) | The capability model: `read`, `net`, `ffi`, `import`, deny-wins, the module-graph exemption, `PermissionDenied` |
| [Installing GocciaScript](docs/installation.md) | What the install commands do, which systems the tools run on, installing from an archive, and removing them |
| [Running Code You Don't Trust](docs/sandbox.md) | A guide to sandbox mode: copied files, limits, calling it from Node.js and Python, and what to add around it |
| [Capability Audit Events](docs/capability-audit.md) | Structured host capability decisions, embedding sink, and CLI JSONL output |
| [Testing](docs/testing.md) | Test organization, running tests, CI |
| [Coverage](docs/coverage.md) | `--coverage`: what is counted, ignore comments, report formats and paths |
| [Test Framework API](docs/testing-api.md) | Assertions, mocks, lifecycle hooks, async patterns |
| [Custom Matchers](docs/testing-custom-matchers.md) | `expect.extend`, its asymmetric form, and the `equals` a matcher is given |
| [Test Context](docs/testing-context.md) | The object a test and its hooks are given: fixtures, its callbacks, and skipping a running test |
| [Benchmarks](docs/benchmarks.md) | Benchmark runner, output formats, writing benchmarks |
| [Code Placement](docs/code-placement.md) | Code layouts and hardware counters: telling a benchmark delta's work from where its code and stack sit |
| [Build System](docs/build-system.md) | Build commands, compiler configuration, CI/CD |
| [WebAssembly](docs/webassembly.md) | Building the applications as `wasm32-wasip1` modules, and what a WASI host lacks |
| [Profiling](docs/profiling.md) | Bytecode VM profiling: opcodes, functions, the compile profile, output formats |
| [Architecture Decision Records](docs/adr/) | Durable architectural decisions and trade-offs |
| [Contributing](CONTRIBUTING.md) | Single contribution standard: workflow, mandatory rules, testing, FreePascal style |
| [AGENTS.md](AGENTS.md) | Agent operating manual for coding assistants; [CONTRIBUTING.md](CONTRIBUTING.md) is the contributing guide for everyone |

## Contributing

**[CONTRIBUTING.md](CONTRIBUTING.md)** is the **contributing guide for all contributors** (humans and AI): workflow, mandatory rules, testing, FreePascal code style, `lwpt format`, editor setup, build/run quick reference, and the documentation index.

**[AGENTS.md](AGENTS.md)** (and **[CLAUDE.md](CLAUDE.md)**, which imports it with `@AGENTS.md`) is **only for AI assistants**—how to use the repo and defer to CONTRIBUTING. It is not a second contributing guide and should stay short.

## License

See [LICENSE](LICENSE) for details.
