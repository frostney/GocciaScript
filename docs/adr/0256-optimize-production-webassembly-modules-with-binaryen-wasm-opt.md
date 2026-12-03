# Optimize production WebAssembly modules with Binaryen wasm-opt

**Date:** 2026-12-03
**Area:** `build`, `apps`
**Refines:** [ADR 0244](0244-webassembly-modules-link-with-wasm-ld.md)
**Related:** [ADR 0235](0235-applications-build-for-webassembly-with-freepascal.md),
[ADR 0236](0236-playground-runs-webassembly-modules-in-the-browser.md)

## Context

FreePascal's `wasm32` backend has no assembly peephole optimizer (`compiler/wasm32/aoptcpu.pas` is an empty subclass of
`TAsmOptimizer`). It emits redundant stack/local sequences such as `local.set X; local.get X` instead of `local.tee X`,
redundant blocks, and unmerged constants. Even after `wasm-ld --strip-all` (ADR 0244), the ICU-linked `GocciaRunner`
production module was 16.92 MB raw (2.65 MB brotli-11), with an 8.74 MB code section.

Binaryen's `wasm-opt` optimizes linked WebAssembly binaries directly, shrinking code size, compile time, and runtime
cost. However, benchmarking naive `wasm-opt -O3` against AWFY under Node.js WASI uncovered a severe regression:
Binaryen's default `--one-caller-inline-max-function-size=-1` (unlimited) inlined the engine's single-caller 63 KB
interpreter `FastLoop` directly into its 146 KB caller `Execute`, creating a ~179 KB mega-function that degraded V8
TurboFan tier-up and made AWFY **1.83x slower** than the unoptimized module. Capping single-caller inlining at
`--one-caller-inline-max-function-size=100` prevented that merge and turned `-O3` into a consistent win across size,
compile time, startup time, and AWFY throughput.

Separately, passing `--compress-relocations` and `-O2` to `wasm-ld` compacts LEB128 relocation padding and shrinks raw
size by ~661 KB (~17 KB brotli-11) at link time even when `wasm-opt` is not installed.

## Decision

- **Pass `--compress-relocations` and `-O2` to `wasm-ld` on `--prod` `wasm32-wasip1` builds.** Both flags are cheap
  linker-only wins that apply whether or not `wasm-opt` is present.
- **Run Binaryen `wasm-opt -O3 --one-caller-inline-max-function-size=100 --strip-target-features` after linking on
  `--prod` `wasm32-wasip1` builds.**
  - When `wasm-opt` will run, `build.pas` also passes `-k--keep-section=target_features` to `wasm-ld` so Binaryen
    automatically reads the exact WebAssembly feature set emitted by FreePascal and ICU4C (such as bulk memory,
    sign-extension, non-trapping float-to-int, reference types, and native exceptions when enabled) without hardcoding
    feature flags in `build.pas`, and `--strip-target-features` removes the custom section from the finished module.
  - `GOCCIA_WASM_OPT` controls execution: `0` disables `wasm-opt`, `1` requires it on `PATH` (failing the build if
    missing), a file path names an explicit binary, and leaving it unset uses `wasm-opt` from `PATH` when present or
    skips with a notice when absent.
- **Pin Binaryen (`version_133`) by SHA-256 in `scripts/install-binaryen.sh` and cache it in CI (`pr.yml`, `ci.yml`).**
  CI builds set `GOCCIA_WASM_OPT=1` so published release, nightly, and playground modules are guaranteed to be
  post-link optimized.
- **Keep `-O3` without `--converge` or `-Oz`.** `-O3` with `--one-caller-inline-max-function-size=100` runs in ~6 s
  (~2 s once FPC avoids giant state-machine functions) and beats `-Os` on AWFY throughput (~1.6% faster) for <15 KB
  brotli-11 difference; `--converge` took ~96 s for ~3 KB brotli-11.

## Consequences

- On the ICU-linked `--prod` `GocciaRunner` (FPC 3.3.1+12, Node.js v24 WASI, 7 AWFY benchmarks interleaved with 1
  warmup + 3 repetitions):

  | Metric | `wasm-ld` only | `+ wasm-opt -O3 -ocimfs=100` | Delta |
  |---|---:|---:|---:|
  | Raw module size | 16,923,259 B | 13,095,498 B | -22.62% (-3.83 MB) |
  | Brotli-11 size | 2,652,121 B | 2,382,321 B | -10.17% (-270 KB) |
  | `WebAssembly.compile` median | 7.5 ms | 5.9 ms | -21% |
  | Cold `_start` median | 38.5 ms | 33.9 ms | -11.9% |
  | Warm instantiate + empty run | 8.11 ms | 7.45 ms | -8.1% |
  | AWFY geomean throughput | 1.000x | 1.052x | +5.2% (Richards +8.9%, Bounce +8.8%, Json +8.5%) |

- The entire `wasm32-wasip1` test suite (`scripts/check-wasm-modules.js`, `scripts/run-wasm-test-suite.js`, and the
  website playground runner tests) runs directly against the `wasm-opt`-optimized modules in CI.
- Local contributors without `wasm-opt` installed can still build `--prod` modules (getting the `wasm-ld` flags and a
  clear notice), or run `bash scripts/install-binaryen.sh build/binaryen` to match CI byte-for-byte.
