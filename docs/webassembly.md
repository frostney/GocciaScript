# WebAssembly

`GocciaRunner` and `GocciaTestRunner` build for WebAssembly as `wasm32-wasip1` modules, which import only WASI
preview 1 (`wasi_snapshot_preview1`) and run in any WASI host, such as Node's `node:wasi` or wasmtime
([ADR 0235](adr/0235-applications-build-for-webassembly-with-freepascal.md)). Install the target's units with the
toolchain (`install.sh --targets wasm32-wasip1 3.3.1-b11`), then:

```bash
eval "$(fpc-toolchain env 3.3.1+11)"
FPC_TARGET_CPU=wasm32 FPC_TARGET_OS=wasip1 ./build.pas runner testrunner
```

The modules replace `build/GocciaRunner` and `build/GocciaTestRunner`, so build without the variables again before
running them natively. The host must preopen the directories a script reads, and the module runs without threads,
sockets, ICU or FFI: files run one at a time on the main thread, `--timeout` is checked from the instruction
counter, `fetch` fails, Intl has no locale data, and a recursion through built-ins ends in a `RangeError` after 300
nested calls.

## What the host lacks

`source/shared/HostPlatform.inc`, which `Shared.inc` and the engine's `Goccia.Checks.inc` both include, names what a
WASI preview 1 host lacks. Code branches on these symbols, not on `WASI`; Lakon's WASM lane takes the same ones.

| Symbol | The host has no | So |
| --- | --- | --- |
| `GOCCIA_NO_SOCKETS` | socket API | a network request fails before it connects; URL and host checks still run |
| `GOCCIA_NO_DYNAMIC_LIBRARIES` | shared libraries | ICU and FFI libraries are not found |
| `GOCCIA_NO_THREADS` | threads (only `wasm32-wasip1threads` has them) | `ThreadLaunch` runs a thread's work on the caller's thread; the deadline is polled from the instruction counter |
| `GOCCIA_NO_LIBM` | C math library | `FdLibm`, a port of fdlibm 5.3, computes `Math`'s functions and `%` |
| `GOCCIA_HIDDEN_CALL_STACK` | call stack in linear memory | the native stack guard counts nested calls (`NATIVE_DEPTH_MAX` in `Goccia.Core`) instead of reading addresses |

The clocks read WASI's `clock_time_get` to the nanosecond (`TimingUtils`).
