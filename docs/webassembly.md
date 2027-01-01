# WebAssembly

*For contributors building or testing the applications as WebAssembly modules.*

To use the modules or the npm package, start with the
[WebAssembly page](https://www.gocciascript.dev/webassembly).

## Executive Summary

- **Two modules** — `GocciaRunner` and `GocciaTestRunner` build as `wasm32-wasip1` modules that import only WASI preview 1 and use native WebAssembly exceptions (`exnref` / `try_table`); `HostPlatform.inc` names what a WASI host lacks
- **Bounded recursion** — the host's call stack is all native code has; each deep recursion has a measured limit, which JSON, `flat` and value copies share with the calls around them; other recursions combined can still overflow it
- **Files the host offers** — a program from stdin needs no preopened directory; `fetch` reaches the network through a device file, a sandbox run gets functions of the host's program through another, and Intl reads the locale data of the ICU4C linked in from a data file; where a host offers neither, `fetch` fails without connecting and Intl has no locale data
- **Tested in CI** — the `wasm` job's three runners run every test file on the module against `tests/wasm-known-failures.txt`
- **Runs in the playground** — a visitor can run a vendored version's modules in their browser instead of on the server
- **An npm package** — `packages/gocciascript` wraps the runner's module for Node, Bun and browsers, and shares its WASI host with the playground

## Building

`GocciaRunner` and `GocciaTestRunner` build for WebAssembly as `wasm32-wasip1` modules, which import only WASI
preview 1 (`wasi_snapshot_preview1`), and CI runs them under Node's `node:wasi`
([ADR 0235](adr/0235-applications-build-for-webassembly-with-freepascal.md)). Install the target's units with the
toolchain (`install.sh --lock toolchain.lock --targets wasm32-wasip1`), build the [ICU](#icu) they link once, then
the modules:

```bash
bash scripts/build-wasm-icu.sh build/wasm-icu
lwpt build runner-wasm testrunner-wasm
```

The modules go to `build/wasm32-wasip1/`, beside the native programs. The host preopens the directories a run reads or writes, and needs none for a program from stdin
([Files the host preopens](#files-the-host-preopens)).

The build links them with `wasm-ld` ([ADR 0244](adr/0244-webassembly-modules-link-with-wasm-ld.md)) and compiles
them with native WebAssembly exceptions (`-CTwasmexceptions`, standardized `exnref` / `try_table`,
[ADR 0255](adr/0255-webassembly-modules-use-native-webassembly-exceptions.md)): their entries in `lwpt.toml` pass
`-Xe` and `-CTwasmexceptions`. `fpc-toolchain` ships `wasm-ld` in its `cross/bin`, matching `exnref`
RTL/package units selected by `fpc.cfg` while keeping wasi-sdk 34's `noeh` C++ libraries so `-fno-exceptions` ICU4C
links unchanged, and selective `goto` lowering that keeps `br_table` jump tables in labeled procedures such as the VM
dispatch loops ([ADR 0257](adr/0257-webassembly-builds-use-fpc-toolchain-3-3-1-14-br-table-dispatch.md)). `wasm-ld`
leaves out the functions, data and imports nothing references. The module carries no DWARF, since `wasm-ld` cannot read
the symbols FreePascal writes for it, and no name section, since `--compress-relocations` needs a stripped module, so a
trap names its functions by number only. `wasm-ld` puts the 8 MB stack at the bottom of linear memory, below
the static data, so a stack that overflows traps instead of overwriting that data.

The entries pass `--compress-relocations` and `-O2` to `wasm-ld`. Release builds (`--mode release`) also run Binaryen's
`wasm-opt -O3 --one-caller-inline-max-function-size=100 --strip-target-features` when `wasm-opt` is available
([ADR 0256](adr/0256-optimize-production-webassembly-modules-with-binaryen-wasm-opt.md)). Install the pinned Binaryen
release locally with `bash scripts/install-binaryen.sh build/binaryen` and put `build/binaryen/bin` on `PATH` (or set
`GOCCIA_WASM_OPT=/path/to/wasm-opt`; `GOCCIA_WASM_OPT=0` skips `wasm-opt` and `GOCCIA_WASM_OPT=1` requires it, as CI
does). `wasm-ld` keeps the `target_features` custom section so that Binaryen auto-detects the
exact WebAssembly feature set emitted by FPC and ICU4C, then `--strip-target-features` removes it from the final
module.

### Runtime and browser support

Because the modules use standardized native WebAssembly exceptions (`exnref` / `try_table`), hosts must support the
finalized exception-handling proposal:

- **Browsers:** Chrome/Edge 137+, Firefox 131+, Safari 18.4+ (macOS and iOS).
- **Node.js:** 24.15.0+ or 25+ by default (`--experimental-wasm-exnref` on Node.js 22–24.14).
- **Wasmtime / Bun:** Wasmtime 47+ and Bun 1.3+.

In the playground, browsers that lack `exnref` support (or `Worker`) automatically run on the server instead of trying
to compile an unsupported module.

## How a run differs

The module runs without threads, sockets or FFI:

- Files run one at a time on the main thread.
- `--timeout` is checked from the instruction counter, which then counts every instruction, after each collection, and
  from the native loops that poll for an interrupt, such as the regular expression matcher and BigInt arithmetic, or
  look at the limits without charging instructions, such as the writing of a decoded text. A run with a timeout or
  `--max-instructions` takes a copy of the interpreter's fast loop that counts
  ([ADR 0309](adr/0309-counted-runs-take-a-fast-loop-on-hosts-without-threads.md)): 1.07 times as long across AWFY
  as a run without a limit, and 1.29 times on a loop that does nothing.
- `fetch` goes through the host's fetch device when it offers one ([Fetch through the host](#fetch-through-the-host)),
  and fails without connecting otherwise; provider imports always do. `Atomics.wait` and `Atomics.waitAsync` can only time out,
  asleep until their timeout or the run's deadline, as no other agent runs; `$262.agent.start` is refused.
  A nested sandbox run (`runScript`, the shell's `goccia`) works as elsewhere, on the module's one thread.
- Intl has locale data only when the module links ICU and its host offers ICU's data ([ICU](#icu)); FFI refuses, and
  an OS error carries no code.
- The host's call stack is all the native recursion has. A recursion through built-ins ends in a `RangeError` after
  300 nested calls, and one that re-enters the interpreter from a built-in (a callback) after 250; proxies forward at
  most 800 deep, JSON nests at most 1,000 deep, `flat` 2,400, and source code 256 levels (with syntax trees at most
  1,536 tall). The levels of JSON, of `flat` and of a value copied to a host's function or out of a nested sandbox run
  count toward the 300 calls (4 levels of JSON or a copy as one call, 8 of `flat`). So a getter that starts such a
  built-in again ends in the `RangeError` too, and each call around one lowers how deep it goes: from about 50
  callbacks on for JSON and copies, and from the first for `flat`. A callback at the bottom of such a value (a getter,
  a reviver) needs room for 50 calls more. These were measured against V8's default WebAssembly stack of 984 KB; other
  native recursion, a getter behind many proxies among it, has no limit of its own and can still overflow the host's
  stack, which ends the module.
- Linear memory has no lazy virtual mappings, so the default nursery is 1 MiB (`EngineNurseryBytes`), the temp root
  stack (`TempRoots`), gray stack, remembered list, and chunked call-frame stack (`FrameChunks`) start small and grow
  on demand up to their full limits, and the value stack (`VStack`) uses `GetMem` instead of `AllocMem` so WebAssembly's
  zeroed pages are not eagerly zero-filled.

## Files the host preopens

A WASI module reaches only the directories its host preopens. A program from stdin needs none: it runs with its output,
errors and exit code as elsewhere. What names a file (a path argument, an import, `--config`, `--log`) needs its
directory preopened, and fails with an error naming the file without it.

```bash
wasmtime run GocciaRunner.wasm < app.js                      # no files
wasmtime run --dir . GocciaRunner.wasm app.js                # the current directory's files
wasmtime run --dir .::/app GocciaRunner.wasm /app/app.js     # the same, at /app
wasmedge --dir "/app:$PWD" GocciaRunner.wasm /app/app.js     # the same, under WasmEdge
```

FreePascal's runtime takes the first preopened directory as the current one, which relative paths start from. When the
host preopens none, there is no current directory, and relative paths start from `/`.

A directory preopened under a relative name gets an absolute one as the program starts (`Goccia.WASIPreopens`): `.` is
`/host/cwd` in error messages and `import.meta.url`, `../lib` is `/host/lib`, and `../..` is `/`. `app` is `/app`, and
beside `.` also `/host/cwd/app`; WasmEdge drops the leading `/` of a name, so the command above hands the module a
directory named `app`. The runtime itself keeps the relative name, under which no expanded path is absolute; the module
loader then read an imported data file as JavaScript
([#3282](https://github.com/frostney/GocciaScript/issues/3282)). `Goccia.WASIPreopens` writes the runtime's own tables, as it
offers no call for this, so a new toolchain can break it; the `wasm` job checks it.

On Windows a host can name a directory with its drive, as Wasmtime's `--dir C:\p` does. Such a name is absolute: the
files are `C:/p/app.js` in paths and `file:///C:/p/app.js` in `import.meta.url`. The runtime's file name functions know
no drives, so `SysUtils.ExtractFileDir` answers `C:` for `C:/app.js`; `Goccia.FileUtils` has its own for WASI, which answers `C:/`.

With no current directory, `SysUtils.GetCurrentDir` leaves an I/O error pending in the runtime, which silently drops
the output written after it until a checked write raises it as `EInOutError: Invalid drive specified`
([#3280](https://github.com/frostney/GocciaScript/issues/3280)). Code the applications run therefore asks
`HostCurrentDirectory` (`Goccia.FileUtils`) for the current directory, never `GetCurrentDir`. The runtime also finds nothing at
a preopened directory's own name, only below it. Code that may be handed that directory therefore calls
`HostDirectoryExists` and `ForceHostDirectories` (`Goccia.FileUtils`), not `DirectoryExists` and `ForceDirectories`
([#3289](https://github.com/frostney/GocciaScript/issues/3289)).

## Fetch through the host

A module has no sockets, so the applications hand each request to their host through a file, keeping the module's
imports to WASI preview 1 ([ADR 0237](adr/0237-webassembly-fetch-goes-through-a-host-device-file.md)). A host that can
perform HTTP requests preopens the directory `/.goccia` holding the file `fetch`, after the directories the run reads,
as the first one preopened is the current one ([Files the host preopens](#files-the-host-preopens)). For each request
the transport (`Goccia.CLI.FetchDevice`) opens that file, writes the request, reads the answer to its end and closes
it; the host performs the request at the first read. Without the file, no transport is installed and `fetch` fails
without connecting.

The request is one UTF-8 JSON object (followed, when the request has a non-empty body, by `"bodyLength"` in the JSON, a line feed, and exactly that many raw body bytes):

```json
{"version":1,"method":"GET","url":"https://icanhazdadjoke.com/","headers":[["accept","application/json"]],
 "redirect":"follow","timeoutMs":5500,"maxResponseBytes":8388608,
 "net":[{"allowAll":false,"allow":["icanhazdadjoke.com"],"denyAll":false,"deny":[]}]}
```

`method` is `GET`, `HEAD`, `POST`, `PUT`, `PATCH` or `DELETE`; only the last four can come with a body, and a host
refuses a method it does not know. `headers` are `[name, value]` pairs whose characters are each one byte. `timeoutMs`
is the time left before the run's deadline or the request's `AbortSignal.timeout()`, whichever is sooner, plus 500 ms,
so that the engine's deadline ends the run or aborts the signal first (0: neither applies). `net` is the run's net
rules, one object per capability layer. A deny the host cannot read, such as one that lists a method it does not know,
denies every request, so a host is updated before its module's rules name a new method. The answer is one line of
UTF-8 JSON ended by a line feed, then the body's bytes:

```text
{"ok":true,"status":200,"statusText":"OK","url":"https://icanhazdadjoke.com/","redirected":false,"headers":[["content-type","application/json"]],"bodyLength":106}
<106 bytes>
```

A network error is `{"ok":false,"error":"<the TypeError's message>"}`, with `"deniedScope":"<host[:port]>"` when the
host refused the destination, which rejects the fetch with `PermissionDenied` for that scope. Fields the transport does
not know are skipped (`Goccia.FetchDevice.Protocol`).

The body is what the script reads: a host that asks for a compressed response undoes the response's content codings, as
the server's client does ([Compressed responses](built-ins-fetch.md#compressed-responses)) and a browser does by
itself.

Everything `fetch` decides before network work stays in the engine: the device never sees a host `--allow-net`
refuses. A host that follows redirects and resolves names itself checks each hop and each resolved address against
`net` before it requests or connects to it, and answers a refusal with its `deniedScope`; the Node test host does. The
transport holds the final URL a host reports to `--allow-net` as well, and refuses a name only `private` allows, as
the request's URL or the final one, since no device reports the address it reached. Each refusal rejects with
`PermissionDenied` and is audited as a `net.fetch` deny. A module has one thread, so the run waits in the read while
the host performs the request.

### In a browser

The playground's browser runner performs each request with a synchronous `XMLHttpRequest` in its worker, for the
page's own allowed hosts only. A browser cannot do all that the server's client does:

- It follows redirects itself and reports only the final URL, without disclosing whether a `POST`, `PUT`, `PATCH` or `DELETE`
  kept its method or was downgraded to `GET` (including a `303` redirect back to the exact same URL). The request's URL is checked before the
  request (by the engine and by the page) and the final URL after it; nothing checks a middle hop, which the browser has
  already requested. Because the final method of such a request is unknown (the browser host omits `finalMethod`), both
  the browser host and the engine's transport conservatively require both its method and `GET` on the final destination
  before returning its response, even when the final URL matches the request URL. `redirect: "error"` and `"manual"`
  fail only once a redirect was followed, and `"manual"` cannot answer with the redirect itself.
- It resolves names itself, so nothing checks the address any hop reached, and a name only `private` allows is refused.
- CORS applies: a server that does not allow the page's origin fails as a network error, and only the response headers
  it exposes are seen. `icanhazdadjoke.com`, the playground's example, sends `Access-Control-Allow-Origin: *` and
  exposes none beyond the CORS-safelisted ones. A `PUT`, `PATCH` or `DELETE` to another origin is always preflighted: the
  server must allow the method in `Access-Control-Allow-Methods`.
- It drops request headers it forbids, such as `Host` and `Connection`.
- A response over HTTP/2 or HTTP/3 has no reason phrase, so its `statusText` is empty where the native client reports
  one such as `OK` over HTTP/1.1.
- It sends an `Accept-Encoding` of its own, whatever the script asks for, and may undo a coding the server's client
  leaves, such as `zstd`.
- It checks the body against the ceiling once all of it has arrived and is decoded.

### Testing the device

`scripts/run-wasi.js --fetch-device` offers the device under Node, performing each request in a child Node process, and
`--fetch-device-log <file>` records each request it receives. Both hosts use one codec for the contract,
`scripts/lib/fetch-device-codec.mjs`, the browser's runner included
([Running in the browser](../website/README.md#running-in-the-browser)).

## Functions of the host

A host gives a script functions of its own, and reads its completion value, through a second file in `/.goccia`, `host`
([ADR 0422](adr/0422-a-program-gives-a-script-functions-through-a-device-file.md)). `GocciaRunner` opens it in
[sandbox mode](build-system.md#gocciarunner-sandbox-mode), for the run that its command line names, and not for what
that run starts itself.

The file stays open for the run and takes one request after another. What is written is the request, the first read
after it performs it, and the answer ends where a read gives nothing. Both are UTF-16 text, low byte first:

| Request | Meaning | Answer |
| --- | --- | --- |
| `h` | What does the script get? | `v` when the host wants the completion value, then `<string><string>` for each function: its module, empty for a global, and its name. A function's number is its place in the list |
| `c<n>:<ms>:<most>:<value>` | Call function `n` with an array of arguments. `ms` is the time the run has left (0: no limit), `most` the largest copy the answer may be | `r<value>` it returned, `x<value>` it threw, `p<id>:` it returned a promise, `l` it did not answer in time |
| `w<ms>:` | Wait at most `ms` for a promise to settle | `r<id>:<value>` or `x<id>:<value>` for one that did |
| `v<value>` | The completion value | none |
| `!<string>` | A function the script cannot have, and why. The run ends | none |

`source/engine/Goccia.ValueCopy.pas` lists the forms of `<value>` and `<string>`, and what each value counts beside its
characters: a copy is no larger than the script's memory limit, which a few characters for each of a million objects
would get around. `source/app/Goccia.CLI.HostDevice.pas`
is the engine's side, and `host-device.ts`, `host-functions.ts` and `value-copy.ts` in `packages/gocciascript/src` are the
package's.

A host performs a call while the module waits in a read. The package's worker blocks on Node. In a browser it suspends
the module with [JavaScript Promise Integration](https://github.com/WebAssembly/js-promise-integration), for runs with
functions only.

## ICU

The modules link ICU4C 79.1 from `build/wasm-icu`, where `scripts/build-wasm-icu.sh build/wasm-icu` puts it, and read ICU's data from a file their host offers
([ADR 0245](adr/0245-webassembly-modules-link-icu.md)). The releases and the nightly ship them so.

- **Building ICU** — `scripts/build-wasm-icu.sh <directory>` downloads ICU's sources, its data's sources and wasi-sdk 34,
  each pinned by SHA-256, and builds ICU with wasi-sdk's clang: fpc-toolchain ships `wasm-ld` and wasi-sdk's sysroot
  but no C compiler. It needs a C++ compiler, `make` and `python3` on the host, and does nothing when the directory
  already holds a build of the same script, filter and table. CI caches the directory by their hash.
- **Linking** — the entries define `GOCCIA_STATIC_ICU` and add `build/wasm-icu/lib` to the library path. `Goccia.ICU.pas`
  then links ICU's libraries, the C++ runtime and
  `wasilibc`, which puts C's `malloc` on FreePascal's heap and runs ICU's constructors.
- **Resolving functions** — a module loads no shared library, so `Goccia.ICU.pas` looks each function up by name in
  `scripts/wasm-icu/icu-symbols.c`, a table compiled with ICU's headers, which give every entry its versioned name and
  real signature. `node scripts/generate-wasm-icu-symbols.js` writes it from the names the sources resolve, and
  `--check`, which the `wasm` job runs, fails when it is out of date.
- **The data** — `icudt79l.dat`, ICU's data for the 20 locales of `scripts/generate-intl-data.js` and `az` and `si`,
  without what Intl never reads (`scripts/wasm-icu/data-filter.json`). Another locale is not supported, so locale
  matching falls back to the default locale (`supportedLocalesOf(["fi-FI"])` is `[]`).
  On its first use of ICU, the module points ICU at `/.goccia/icu`, which ICU reads the file from, whole, into memory.
  A host that offers no such directory leaves the module without ICU: Intl then formats without locale data, as a
  module without ICU does.
- **Hosts** — `scripts/run-wasi.js --icu-data <directory>` preopens a directory holding the file at `/.goccia/icu`.
  The `wasm32-wasip1` archive carries the file under `icu/` and ICU's license as `ICU-LICENSE.txt`. The playground's
  browser runner stages it with the modules and reads it when a module first opens it
  ([ADR 0246](adr/0246-playground-reads-icu-data-on-first-intl-use.md)), so a run that never uses ICU (Intl, or a
  Temporal calendar other than ISO 8601) never downloads it.

## What the host lacks

`source/shared/HostPlatform.inc`, which `Goccia.inc` and the engine's `Goccia.Checks.inc` both include, names what a
WASI preview 1 host lacks. Code that works around what a host lacks branches on these symbols; a call of a WASI API
branches on `WASI`.

| Symbol | The host has no | So |
| --- | --- | --- |
| `GOCCIA_NO_SOCKETS` | socket API | a network request goes to the host's fetch device, or fails before it connects without one; URL and host checks still run. lwpt's HTTP client has a define of its own for this, `HTTPCLIENT_NO_SOCKETS`, which the WebAssembly entries in `lwpt.toml` pass |
| `GOCCIA_NO_DYNAMIC_LIBRARIES` | shared libraries | FFI libraries are not found; ICU is there only when linked in (`GOCCIA_STATIC_ICU`, [ICU](#icu)) |
| `GOCCIA_NO_THREADS` | threads (only `wasm32-wasip1threads` has them) | `Goccia.ThreadLaunch` runs a thread's work on the caller's thread; the deadline is polled from the instruction counter |
| `GOCCIA_HIDDEN_CALL_STACK` | call stack in linear memory | the native stack guard counts nested calls and the levels of the values that natives walk (`NATIVE_DEPTH_MAX` in `Goccia.Core`) instead of reading addresses |

The clocks read WASI's `clock_time_get` to the nanosecond (`Goccia.TimingUtils`).

## Performance and footprint

On `darwin/arm64` under `Node.js v24.18.0` WASI, the shipped ICU-linked release `GocciaRunner` module built with
`fpc-toolchain` `3.3.1+14`, `-CTwasmexceptions`, and Binaryen `wasm-opt` measures:

- **Size:** 12.02 MB raw, 3.24 MB gzip-9, 2.29 MB brotli-11 (`GocciaTestRunner`: 11.98 MB raw, 2.27 MB brotli-11).
- **Startup (empty script):** 4.5 ms `WebAssembly.compile`, 60 ms cold Node WASI subprocess, 18.4 ms cold
  `--output=json` `timing.total_ns`, 5.8 ms warm precompiled instantiate + `_start`.
- **Execution (14 AWFY workloads, geomean):** 0.95x of the native `darwin/arm64` interpreter (`GOCCIA_JIT=0`), and
  0.62x of QuickJS-ng v0.18.0 `qjs-wasi.wasm` under the manifest warm protocol (0.68x when every workload is warmed
  past V8 TurboFan tier-up, 0.80x under `--no-liftoff`). With `--timeout`, execution is 0.65x of
  `qjs-wasi.wasm` without a limit (0.60x without `--timeout` in the same runs).

Full per-workload figures and methodology live in
[ADR 0257](adr/0257-webassembly-builds-use-fpc-toolchain-3-3-1-14-br-table-dispatch.md).

## Publishing

The `wasm` job of `ci.yml` uploads the two release modules, ICU's data file and ICU's license as the
`gocciascript-wasm32-wasip1` artifact, and the tagged release and the nightly publish them as
`gocciascript-<label>-wasm32-wasip1.tar.gz`, with `GocciaRunner.wasm`, `GocciaTestRunner.wasm`, `icu/icudt79l.dat`
and `ICU-LICENSE.txt` beside the licences (`LICENSE`, `THIRD-PARTY-LICENSES.txt`) and the `tests/`, `fixtures/`, `benchmarks/` and `examples/` every archive carries
(`.github/scripts/package-release-archive.sh`).

## The playground

The website vendors each version's `wasm32-wasip1` archive when its release has one, and the playground runs that
version in the visitor's browser by default instead of on the server. A version without the archive, a browser that
cannot run the modules, and a visitor who unticks Run in browser run on the server, and so does a default browser run
whose module does not start; a visitor who ticked Run in browser sees that error instead: see
[Running in the browser](../website/README.md#running-in-the-browser),
[ADR 0236](adr/0236-playground-runs-webassembly-modules-in-the-browser.md) and
[ADR 0247](adr/0247-playground-runs-in-the-browser-by-default.md).

## The npm package

<!-- search: npm install, use from JavaScript, Node.js, Bun or a browser -->
`packages/gocciascript` is the source of the npm package `gocciascript`
([ADR 0319](adr/0319-one-npm-package-runs-the-engine-as-webassembly.md)). Its
[README](../packages/gocciascript/README.md), which npm shows, describes the interface, and the website's
[WebAssembly page](https://www.gocciascript.dev/webassembly) shows how to use it.

- **The host is shared.** `src/wasi-shim.ts`, `src/fetch-device.ts`, `src/icu-data.ts`, `src/load-module.ts` and
  `src/wasm-capabilities.ts` serve the playground too, whose worker imports them. The website's tests cover them, except
  for `load-module.ts`, which the package's tests cover.
- **A run** is one instance of the module in a worker: `src/run-request.ts` turns the options into
  [sandbox mode](build-system.md#gocciarunner-sandbox-mode)'s command line and its JSON diff into the result, and
  `src/runner.ts` keeps the workers, which later runs use again. The compiled module is shared; an instance, its memory
  and its files never are.
- **On Node** the worker asks the thread that started it for ICU's data, each request of a script and each call of a
  [function](#functions-of-the-host), and blocks until the answer is there. `scripts/lib/fetch-device-perform.mjs` makes the requests, as it does for
  `scripts/run-wasi.js --fetch-device`. **In a browser** the worker loads the data and makes the
  requests itself, and the page calls its functions.
- **The website** runs that page's scripts with the package's own code: `src/browser-runner.ts` takes the addresses of
  the module and of the locale data, which `browser.ts` has inside the package and the website serves itself.
- **`browser.ts`, `node.ts`, `just-bash.ts`, `eve.ts` and `cli.ts`** are the entry points. The last one runs the module
  on `node:wasi` instead, on the real files.

Build the package from a directory with the archive's layout, such as an extracted `wasm32-wasip1` archive, and test
the tarball in projects that install it:

```bash
cd packages/gocciascript
bun install
bun scripts/build.ts --version 0.0.0-dev --wasm <directory> --out /tmp/gocciascript
bun scripts/test.ts --package /tmp/gocciascript node
```

`scripts/test.ts` also takes `bun`, `eve` (an agent in development and as a deployment) and `browser` (Vite and Next.js
in Chromium, Firefox and WebKit, or the ones `BROWSERS` names, after `npx playwright install`). The job `npm-package` of
`pr.yml` runs them on the modules of the `wasm` job: WebKit on Windows, where it needs no system packages, the rest on
Linux.

### Publishing the npm package

`.github/workflows/npm-publish.yml` publishes the package. It downloads a GitHub release's `wasm32-wasip1` archive,
builds the package on that `GocciaRunner.wasm` unchanged, uses the tarball on Node and Bun, and publishes the same
tarball. It has no token: npm accepts it as a [trusted publisher](https://docs.npmjs.com/trusted-publishers), by its
file name, this repository and the environment `npm`.

- **Once, before the first release,** an owner of the package on npm publishes a prerelease version by hand, as npm trusts
  a workflow only for a package it has. This command makes the workflow its publisher:

  ```bash
  npm trust github gocciascript --file npm-publish.yml --repo frostney/GocciaScript --env npm --allow-publish
  ```

  npm drops the entry unless the workflow publishes within two days, so run a trial next.

- **The environment `npm`** may be used by `main` and by tags such as `0.22.0` only. Whoever can push such a tag can
  publish, as with the GitHub release.
- **A release** publishes itself: `ci.yml`'s job `npm` starts the workflow on the tag once the GitHub release exists. The
  package has the release's version, and takes npm's tag `latest`, or `previous` when npm has a newer release. When that
  run fails, or never starts because the `release` job failed after publishing, start it on the tag:
  `gh workflow run npm-publish.yml --ref 0.22.0 -f release=0.22.0`.
- **A trial** is a prerelease version, from a release or the nightly:
  `gh workflow run npm-publish.yml -f release=nightly -f version=0.22.0-pre.1`. It gets the tag `next`, or `latest` as
  long as npm has no release of the package. `-f dry-run=true` does everything but publish.
- **A repeated run** for a version that npm has does nothing and succeeds.
- **A new version** can take about five minutes to show up on npm after `npm publish` has succeeded.
- **The version `0.0.0-stage`** in npm's list is a placeholder that the first publish made. It is not a release.
- **To approve each version by hand,** change `npm publish` to `npm stage publish` in the workflow.

## Testing

`scripts/run-wasi.js` runs a module under Node's `node:wasi`, preopening each `--dir` (the current directory by
default, none with `--no-dir`) at the same path inside it, or under the name in `--dir <path>::<name>`:

```bash
node scripts/run-wasi.js build/wasm32-wasip1/GocciaTestRunner -P tests/built-ins/Math
```

`scripts/run-wasm-test-suite.js build/wasm32-wasip1/GocciaTestRunner --icu-data build/wasm-icu` runs every test file in a module
instance of its own and compares the outcome with `tests/wasm-known-failures.txt`, which names each file that fails on
WebAssembly, with ICU linked in and its data offered, and why.
It fails on a file the list does not name, and on a listed file that passes, whose entry then goes; a listed file
that traps or faults counts as listed only when its reason names the host stack. `scripts/check-wasm-modules.js`
checks that both modules import only WASI, that `--timeout` ends a script that never stops, one stuck in BigInt
arithmetic and one in a pass of a `TextDecoder` that charges no instructions (under `run-wasi.js --clock-step`, a clock
that moves only when it is read), that `--max-instructions` counts the same in the fast loop as outside it, that a directory run in one
instance fails a file that times out alone, and that programs from stdin run, and fail, as elsewhere when the host
preopens no directory (`run-wasi.js --no-dir`) or only `/.goccia`. It also checks that a script's imports, data files
included, load from a directory preopened under a relative name or one with a drive, and that `--copy`, `--copy-rw`, `--config`, a config's
`log` file and a snapshot work with the preopened directory itself, that a sandbox run starts nested runs, and that a
later `import()` loads a module again after every save, also within one second.
A walk of a nested value started again from inside it has to end in a `RangeError`. With `--icu-data` it checks that `GocciaRunner`
formats with ICU's data when its host offers the file and without locale data when it does not.
It also runs `scripts/check-wasm-fetch.js`, which runs `fetch` through the device against a local server (a response,
a compressed one, a 404, redirects, the ceiling and its largest value, timeouts, a refused host, a refused middle hop, an unnamed private
address, a name only `private` allows, and `.invalid` and `localhost` names), beside ICU's data when given, and without it. The `wasm` job of `pr.yml` and `ci.yml` builds
ICU, or restores it from its cache, builds the modules with `--mode release` and runs both scripts under Node 24 (`>=24.15.0`); on a pull
request it also
runs the playground's browser runner on them ([Running in the browser](../website/README.md#running-in-the-browser)).

A file that overflows the host's stack ends its module instance, so a host runs each script in a fresh instance, or
starts a new one after such a trap.

The suite takes about 16 minutes on one GitHub runner and has run past 26 on a slow one, more than the job's 30-minute
timeout leaves after the build, so the `wasm` job runs on three, each building the modules and running its shard of the
files with `--shard <i>/<n>` (every n-th file of the sorted list); the first also runs `scripts/check-wasm-modules.js`, uploads the modules from `ci.yml`
and runs the browser runner from `pr.yml`. A file that takes longer than 30 seconds is logged as it ends, and the run
ends with its five slowest files.
