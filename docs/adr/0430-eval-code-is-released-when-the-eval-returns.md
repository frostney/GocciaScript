# Eval code's compiled code is released when the eval returns, and its mapping is reused

**Date:** 2026-12-29
**Area:** `jit`, `engine`
**Refines:** [ADR 0194](0194-jit-code-mappings-are-sealed-read-execute.md): that an engine keeps every mapping it
published until it ends, and that each publication writes into fresh pages.
**Related:** [ADR 0186](0186-g2-serializes-every-core-before-new-jit-code-runs.md),
[ADR 0399](0399-every-thread-compiles-its-own-code.md), [The JIT](../bytecode-vm.md),
[#3880](https://github.com/frostney/GocciaScript/issues/3880)

## Context

Each JIT publication took a mapping of its own: `mmap`, a page fault on the copy, `mprotect` to read-execute and
`membarrier`. The engine kept every mapping until it ended. Eval code is compiled into a template of its own for every
call, and at `GOCCIA_JIT_HOT=1` it is compiled on entry, so a loop of evals kept one page per eval. test262's
`S7.8.5_A1.1_T2.js` runs 65,536 evals per mode: at threshold 1 its peak RSS was 407 MB against 140 MB at the default
threshold, with 206,000 page faults against 72,000, and 2.3 s of system time against 0.3 s.

Releasing the page alone brought the memory back but not the time: a fresh mapping per eval still costs the `mmap`, the
fault, and now an `munmap`. Measured in isolation, 131,072 publications of 400 bytes took 1.2 s of system time with a
fresh mapping each (1.3 s when each is unmapped after), 0.43 s when they reuse one mapping (write-only, copy,
read-execute, barrier), and 0.09 s for the barrier alone.

## Decision

**Eval code's compiled code is released when the eval returns.** Eval code runs once. After its call returns nothing
enters it again: its closure is the eval native's own and never reaches a script. `ReleaseScriptCode` frees the
template's entry tables, marks it not compiled, so it would run in the interpreter, and takes its mapping out of the
engine's list. The eval native (`G_Eval`, `EvalInCaller`), the `Function` constructor's wrapper, which only makes the
function, `ShadowRealm.prototype.evaluate` and the test262 host's `evalScript` call it. Code with an optimized region
installed keeps its mappings until the engine ends, as before.

**The released mapping is the engine's spare, and the next template's code that fits takes it.** The spare stays
sealed read-execute. A shared stub never takes it: the stubs are the thread's and outlive the engine, which unmaps its
spare when it ends. `JitPublish` makes it write-only, copies, seals it read-execute again and serializes every core
(ADR 0186) before the entry is exposed. A page is never writable and executable at once, and code that can still run
is never written. The engine keeps one spare, the larger when a second is released, and unmaps it when it ends.

## Consequences

- At threshold 1, `S7.8.5_A1.1_T2.js` takes as many page faults (72,000) and as much peak memory (140 MB) as at the
  default threshold. Its system time falls from 2.31-2.42 s to 1.69-1.94 s, against about 0.3 s at the default
  threshold (single runs on a loaded machine). Each eval still makes three system calls, two `mprotect` and the
  barrier, as it made three before (`mmap`, `mprotect` and the barrier): the price of sealing (ADR 0194) and of
  serializing (ADR 0186). In isolation those three cost 0.43 s per 131,072 publications; the rest of the gap was not
  broken down.
- Only the code of the run-once template itself goes. A function the eval code creates and calls has a template and
  code of its own, which stay until the engine ends, as every other function's do.
- The spare goes to the next template's code that fits, an ordinary function's included, which then keeps it until
  the engine ends.
- The eval's bytecode template still lives until the engine ends, as every template does.
- A publication's mapping may now have held earlier code. The barrier after the copy is what makes that safe on every
  core, as it already was for a new mapping at an address a core had fetched from before. Where `membarrier` has no `SYNC_CORE`,
  only the writing core serializes, the hazard ADR 0186 already accepts for that case.
- `jit-permissions-test` checks that evals, small and of several pages, run compiled and leave less than 64 pages of
  code more mapped, that `Function` constructor calls do too, and that 1,000 evals take fewer than 500 page faults,
  which they would not if each took a fresh mapping (1,265 when `JitPublish` ignores the spare). Equal code addresses
  would not show the reuse: the system hands a page it just took back to the next mapping.
