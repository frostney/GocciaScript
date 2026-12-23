# A counted run on a host without threads takes a fast loop that counts

**Date:** 2026-12-23
**Area:** `engine`, `webassembly`
**Related:** [ADR 0207](0207-a-runs-limits-live-in-the-engine.md),
[ADR 0257](0257-webassembly-builds-use-fpc-toolchain-3-3-1-14-br-table-dispatch.md),
[ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md),
[WebAssembly: How a run differs](../webassembly.md#how-a-run-differs)

## Context

The WebAssembly module has no timer thread to raise a deadline, so a run with `--timeout` counts its instructions
and reads the clock every 4,096 units. A counted run, whether for a deadline or for `--max-instructions`, skipped
`FastLoop` and ran every instruction in `Execute`. The playground passes both limits on every run, so this was the
path most WebAssembly runs took.

Measured on the `--prod` module under Node.js 24.18.0 on a desktop Mac (Apple silicon), as interleaved runs of the 14
AWFY workloads, each figure the geometric mean of a workload's median ratio to the same module without a limit:

| What ran | Times as long |
|---|---|
| `--timeout` | 2.37 |
| `--max-instructions` | 2.37 |
| Both | 2.38 |
| `--timeout`, in a module whose clock reads are removed | 2.39 |
| No limit, in a module that never enters `FastLoop` | 1.96 |

- **Leaving `FastLoop` is most of the cost** (1.96 of the 2.37). `FastLoop` keeps its loop variables in locals, which
  V8 holds in machine registers; `Execute` is one very large function that keeps its state in memory.
- **The rest is the count** (about 1.2 times), charged in `Execute` on every instruction.
- **The clock is not the cost.** Without its reads the run took as long.
- **V8's tier-up is not the cost either.** With its baseline compiler off (`--no-liftoff`) the timed run still took
  1.90 times as long, and the module without `FastLoop` 1.70 times.

Other engines pay for a bound in the same two ways. QuickJS-ng (read at v0.18.0) counts a counter down at jumps and
calls only and asks its host at zero, always, in its one loop; that bounds time and gives no instruction count.
Wasmtime offers both: [epochs](https://docs.wasmtime.dev/examples-interrupting-wasm.html), which the host advances
and compiled code checks at loops and calls, cost about 10% by its documentation and are not deterministic; fuel
counts, so it is exact and costs more.

## Decision

- **`FastLoop`'s source is compiled twice on a host without threads.** Its body moves to `Goccia.FastLoop.inc`.
  `Goccia.VM` includes it once as `FastLoop`, unchanged, and under `GOCCIA_NO_THREADS` a second time with
  `GOCCIA_FASTLOOP_COUNTS` defined as `FastLoopCounted`, which `Execute` enters where it would enter `FastLoop`.
- **The copy charges each instruction before it runs it**, from the same `InstrLeft` that `Execute` and the native
  loops charge, and gives the charge back when it leaves an instruction to `Execute`, which charges it again. When
  the counter is spent it returns, and `Execute` reads the clock or stops the run. The count of a run is therefore the
  one `Execute` alone reaches, and the clock is read as often as before.
- **Coverage and the runtime profile still keep a run in `Execute`**, which records what they need.
- **A collection looks at the clock.** On these hosts `CollectMinor` ends with one look at the deadline. A script that
  keeps overflowing its stack spends its time in collections that scan the deep stack, few instructions apart, and
  ran on past its limit for that long.
- **Native builds keep one copy.** A deadline there is raised by the timer thread and counts nothing.

Rejected:

- **Looking at the clock only at back edges and calls**, in the one `FastLoop`. It would bound `--timeout` but not
  count, so a run with `--max-instructions` would stay on the slow path, and it would add its check to runs without a
  limit.
- **Counting in a local** that is written back whenever the loop leaves or calls out. It was no faster than the
  counter in memory (1.12 times against 1.05 over the same workloads) and needs a write-back at every exit.
- **Counting in every run**, in one copy: a run without a limit would pay for it.

## Consequences

- Measured as above, on one build before and one after the change, five interleaved runs each:

  | Times as long as before the change without a limit | Before | After |
  |---|---|---|
  | AWFY, no limit | 1 | 1.00 |
  | AWFY, `--timeout` | 2.34 (Storage 1.74 to Sieve 3.49) | 1.07 (Storage 1.00 to Sieve 1.26) |
  | AWFY, `--timeout` and `--max-instructions` | 2.34 | 1.07 |
  | An empty loop, `--timeout` | 4.22 | 1.29 |
  | A loop that adds, `--timeout` | 4.84 | 1.29 |
  | Recursive Fibonacci calls, `--timeout` | 3.14 | 1.05 |

  Against `qjs-wasi.wasm` v0.18.0 without a limit, in runs interleaved with it, the AWFY geometric mean is 0.65 with
  `--timeout` and 0.60 without. ADR 0257 measured 1.35 with `--timeout`.

- `--max-instructions` stops at the same instruction as before. Over the JavaScript test suite the count of each file
  is unchanged, except in two whose count differs from run to run and one that measures how deeply getters nest.
  `scripts/check-wasm-modules.js` compares the smallest budget a script passes under with the count `Execute` alone
  reaches.
- An endless loop, a chain of additions, a tree of calls, BigInt arithmetic, a regular expression, a generator, a
  getter and native callbacks each end as soon after a 300 ms limit as before (15 to 22 ms after it).
  A script that
  overflows its stack over and over ended 252 ms after a 100 ms limit before and 27 ms after it now (median of 7).
- A getter called from `FastLoopCounted` runs in the same loop, as in a run without a limit, where it used to nest a
  native call: a getter that recurses without end under a limit now ends in the `RangeError` it ends in without one.
- The module grows by 22 KB (0.2%). The production macOS runner is the same, byte for byte.
- An instruction added to `FastLoop` is added to both.
