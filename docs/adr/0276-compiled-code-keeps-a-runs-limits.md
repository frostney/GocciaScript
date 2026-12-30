# Compiled code keeps a run's limits

**Date:** 2026-12-10
**Area:** `jit`, `runtime`, `embedding`
**Related:** [ADR 0174](0174-a-host-stops-a-run-from-another-thread-through-an-abort-handle.md), [ADR 0186](0186-g2-serializes-every-core-before-new-jit-code-runs.md), [ADR 0198](0198-an-abort-handle-belongs-to-the-next-run.md), [ADR 0207](0207-a-runs-limits-live-in-the-engine.md)

**Superseded in part by [ADR 0399](0399-every-thread-compiles-its-own-code.md):** every thread compiles, so `JitTakeThread`,
`JitClaimThread` and `JitReleaseThread` are gone.

## Context

A run with a timeout, an instruction budget (its own or a shared one), a frame limit or an armed abort handle ran in
the interpreter (`JitBlocked`): the baseline JIT's code charged no instructions and checked only the fixed frame
bound. An embedder that bounds every run, as a hosted sandbox must, so never ran compiled code, however hot. Its runs
also run on threads it starts, and only the thread that loaded `Goccia.VM` or called `JitTakeThread` compiles, with no
safe way to hand the JIT to a run's thread and back.

## Decision

**The baseline JIT's code keeps every limit the interpreter keeps, with the same instruction count, and a host can
give a run's thread the JIT for that run.**

- Instructions are charged per block. A leader (the first instruction, the entry, every jump or handler target, the
  instruction after one that may run script code, charge native work or leave the block, and every 127th) charges
  its block's instructions to `InstrLeft` before any of them runs. An exit or a throw from inside a block gives back
  what it charged and will not run; an arithmetic or comparison helper that may call `valueOf` or `toString` runs
  with the rest of the block given back, then charges it again. A charge that `InstrLeft` cannot cover goes to
  `JitChargeSlow`, which charges one instruction at a time as `ChargeInstruction` does; refused, the code exits at
  the block's leader and the interpreter aborts the run at the instruction where it would have. A shared budget's
  next reserve is left to the interpreter the same way, at the instruction that needs it: a refused reserve spends
  the budget for every engine that shares it, and a block's later instructions may never run. A yield or return that `JitGenStep` runs in the interpreter's place is charged
  there. So `InstructionCount` and the instruction a cap stops at are the interpreter's.
- `JitTable` holds an entry only at a leader, so every way into compiled code is charged.
- A charge is skipped while nothing is counted (`InstrCounted`, one byte read). Code compiled during a counted run
  keeps the charge inline; code compiled while nothing was counted (host set-up, an uncounted run) keeps it out of
  line. Both are correct in either mode.
- Deadlines and the abort handle already set `Interrupt` and `FrameLimit := 0`. Compiled code polls `Interrupt` at
  every back edge, and its call, construct and entry stubs now compare against the thread's `FrameLimit`, as
  `FramesFull` does, so a deadline, an abort or `MaxFrames` stops compiled loops and recursion as it stops the
  interpreter. After a native call, compiled code checks the abort handle as the interpreter's call does, so no
  further native runs once a host has cancelled. A tail call's floor follows the frame bound as the interpreter's
  does (`TailFloorNow`), and the construction shortcuts that run none of a constructor's instructions or run its
  fields before its frame (a derived class's implicit constructor, a class with fields, a super call whose parent's
  fields `Construct` runs before the parent's frame) leave a counted or frame-bounded run's construction to the
  interpreter: the implicit constructor under either, the others under a frame bound.
- The optimizing tier keeps no count or frame bound: it is not compiled or entered during a counted or frame-bounded
  run, and an engine that installed one of its regions runs such runs in the interpreter (`OptInstalled`).
- `JitClaimThread` gives the calling thread the JIT while it holds the claim (one holder at a time), and
  `JitReleaseThread` hands it back to the thread that held it before. `TGocciaSandboxHost.CompileRootRuns` claims it
  for the root run's thread; a nested run's thread never claims, so a `runScript` child stays interpreted.
- What compiled code caches about an engine's shapes belongs to that engine's thread: the define, private-member and
  optimizing tier's caches are per thread and emptied when its engine ends, and instanceof's cache is emptied when
  the JIT changes hands, so an engine that ends while another thread holds the JIT leaves nothing behind.
- `JitSetCompileThreshold` sets the entries a function needs before it is compiled (20 by default) for the process.
  A fresh engine runs many set-up functions past 20 entries; a host whose engines each live for one short run raises
  the threshold so a run compiles only what runs hot in it. A counted run counts entries inline until a function is
  hot, so code not yet compiled costs no call into the JIT.
- `JitInterpretThread(True)` keeps a thread in the interpreter whoever holds the JIT, for a host that wants the
  interpreter for a run (the fuzz harness's bounded run, which the grammar differential compares with the JIT).

## Consequences

- A bounded run's hot code runs compiled. With instructions counted, five micro-benchmarks (integer arithmetic,
  classes, closures, recursion, object literals) ran 3 to 9 times faster than the counted interpreter on Linux
  x86-64; with nothing counted, the guards (the count's byte read at each block, the frame-bound and abort checks)
  cost the baseline JIT 2 to 8% on them (the medians of 7 runs, three alternating rounds against `main`).
- ADR 0198's consequence that a run with an armed handle uses only the interpreter no longer holds.
- An engine made for each short run pays for compiling what passes the threshold in that run. In one embedder that
  does, 29 workloads on Linux x86-64 (the medians of 9 runs each) took 12% longer in total than in the interpreter at
  the default threshold of 20, each 26% longer on average (the geometric mean of their ratios); about the same at 100
  and 300; and 3% less in total at 1000, each 4% less on average, where the most call-heavy one took 17% less.
  Workloads whose time is spent in native code kept their time.
- `jit-limits-test` compares the interpreter and the JIT on thousands of capped, shared-budget and frame-limited runs,
  on built engines and on engines cloned from an image ([ADR 0274](0274-engine-clone-from-a-verified-image.md)), and
  stops compiled loops that allocate nothing by deadline, abort handle and cap; `sandbox-host-jit-test` covers
  `CompileRootRuns` on built and cloned engines. The JavaScript suite also runs compiled under an instruction count.
- One thread compiles at a time, as before: other threads, nested runs and parallel workers run interpreted.
- An op added to the blocks' list (`JitBatchOp`) must run no script code and charge no native work on its fast path,
  and leave only to the next instruction, its own exit or a throw.
