# WebAssembly

*For contributors building or testing the applications as WebAssembly modules.*

## Executive Summary

- **Two modules** — `GocciaRunner` and `GocciaTestRunner` build as `wasm32-wasip1` modules that import only WASI preview 1
- **Named host gaps** — `HostPlatform.inc` names what a WASI host lacks; code that works around a gap branches on those symbols
- **Bounded recursion** — the host's call stack is all native code has; each deep recursion has a limit measured on its own, and recursions combined can still overflow it
- **Tested in CI** — the `wasm` job's three runners run every test file on the module against `tests/wasm-known-failures.txt`
- **Runs in the playground** — a visitor can run a vendored version's modules in their browser instead of on the server

## Building

`GocciaRunner` and `GocciaTestRunner` build for WebAssembly as `wasm32-wasip1` modules, which import only WASI
preview 1 (`wasi_snapshot_preview1`), and CI runs them under Node's `node:wasi`
([ADR 0235](adr/0235-applications-build-for-webassembly-with-freepascal.md)). Install the target's units with the
toolchain (`install.sh --targets wasm32-wasip1 3.3.1-b11`), then:

```bash
eval "$(fpc-toolchain env 3.3.1+11)"
FPC_TARGET_CPU=wasm32 FPC_TARGET_OS=wasip1 ./build.pas runner testrunner
```

The modules replace `build/GocciaRunner` and `build/GocciaTestRunner`, so build without the variables again before
running them natively. The host must preopen the directories a script reads.

## How a run differs

The module runs without threads, sockets, ICU or FFI:

- Files run one at a time on the main thread.
- `--timeout` is checked from the instruction counter, which then counts every instruction, and from the native
  loops that poll for an interrupt, such as the regular expression matcher and BigInt arithmetic: a run with a
  timeout takes no fast path, about 1.8 times as long on a hot loop. A run with `--max-instructions` counts them
  anyway.
- `fetch` and provider imports fail without connecting. `Atomics.wait` and `Atomics.waitAsync` can only time out,
  asleep until their timeout or the run's deadline, as no other agent runs; `$262.agent.start` and a nested sandbox
  run (`runScript`, the shell's `goccia`) are refused.
- Intl has no locale data, FFI refuses, and an OS error carries no code.
- The host's call stack is all the native recursion has. A recursion through built-ins ends in a `RangeError`
  after 300 nested calls, and one that re-enters the interpreter from a built-in (a callback) after 250; proxies
  forward at most 800 deep, JSON nests at most 1,000 deep, `flat` 2,500, and source code 256 levels (with syntax
  trees at most 1,536 tall). These were measured against V8's default WebAssembly stack of 984 KB; other native
  recursion has no limit of its own and can still overflow the host's stack, which ends the module.

## What the host lacks

`source/shared/HostPlatform.inc`, which `Shared.inc` and the engine's `Goccia.Checks.inc` both include, names what a
WASI preview 1 host lacks. Code that works around what a host lacks branches on these symbols; a call of a WASI API
branches on `WASI`.

| Symbol | The host has no | So |
| --- | --- | --- |
| `GOCCIA_NO_SOCKETS` | socket API | a network request fails before it connects; URL and host checks still run |
| `GOCCIA_NO_DYNAMIC_LIBRARIES` | shared libraries | ICU and FFI libraries are not found |
| `GOCCIA_NO_THREADS` | threads (only `wasm32-wasip1threads` has them) | `ThreadLaunch` runs a thread's work on the caller's thread; the deadline is polled from the instruction counter |
| `GOCCIA_NO_LIBM` | C math library | `FdLibm`, a port of fdlibm 5.3, computes `Math`'s functions, and `Goccia.NumberRemainder` `%` |
| `GOCCIA_HIDDEN_CALL_STACK` | call stack in linear memory | the native stack guard counts nested calls (`NATIVE_DEPTH_MAX` in `Goccia.Core`) instead of reading addresses |

The clocks read WASI's `clock_time_get` to the nanosecond (`TimingUtils`).

## Publishing

The `wasm` job of `ci.yml` uploads the two `--prod` modules as the `gocciascript-wasm32-wasip1` artifact, and the
tagged release and the nightly publish them as `gocciascript-<label>-wasm32-wasip1.tar.gz`, with `GocciaRunner.wasm`
and `GocciaTestRunner.wasm` beside the `tests/`, `benchmarks/` and `examples/` every archive carries
(`.github/scripts/package-release-archive.sh`).

## The playground

The website vendors each version's `wasm32-wasip1` archive when its release has one, and the playground can run that
version in the visitor's browser instead of on the server, if the visitor chooses to: see
[Running in the browser](../website/README.md#running-in-the-browser) and
[ADR 0236](adr/0236-playground-runs-webassembly-modules-in-the-browser.md).

## Testing

`scripts/run-wasi.js` runs a module under Node's `node:wasi`, preopening each `--dir` (the current directory by
default) at the same path inside it:

```bash
node scripts/run-wasi.js build/GocciaTestRunner -P tests/built-ins/Math
```

`scripts/run-wasm-test-suite.js build/GocciaTestRunner` runs every test file in a module instance of its own and
compares the outcome with `tests/wasm-known-failures.txt`, which names each file that fails on WebAssembly and why.
It fails on a file the list does not name, and on a listed file that passes, whose entry then goes; a listed file
that traps or faults counts as listed only when its reason names the host stack. `scripts/check-wasm-modules.js`
checks that both modules import only WASI, that `--timeout` ends a script that never stops and one stuck in BigInt
arithmetic, and that a directory run in one instance fails a file that times out alone. The `wasm` job of
`pr.yml` and `ci.yml` builds the modules with `--prod` and runs both scripts under Node 24; on a pull request it also
runs the playground's browser runner on them ([Running in the browser](../website/README.md#running-in-the-browser)).

A file that overflows the host's stack ends its module instance, so a host runs each script in a fresh instance, or
starts a new one after such a trap.

The suite takes about 16 minutes on one GitHub runner and has run past 26 on a slow one, more than the job's 30-minute
timeout leaves after the build, so the `wasm` job runs on three, each building the modules and running its shard of the
files with `--shard <i>/<n>` (every n-th file of the sorted list); the first also runs `scripts/check-wasm-modules.js`, uploads the modules from `ci.yml`
and runs the browser runner from `pr.yml`. A file that takes longer than 30 seconds is logged as it ends, and the run
ends with its five slowest files.
