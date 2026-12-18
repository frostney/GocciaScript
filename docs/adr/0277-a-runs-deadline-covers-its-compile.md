# A run's deadline counts from the moment its source is handed to the engine, its compile included

**Date:** 2026-12-18
**Area:** `engine`, `embedding`, `cli`
**Related:** [ADR 0207](0207-a-runs-limits-live-in-the-engine.md), [ADR 0242](0242-every-abort-leaves-cut-short-module-evaluations-to-load-again.md), [#2965](https://github.com/frostney/GocciaScript/issues/2965), [Embedding: Timeout](../embedding.md#timeout), [Engine: Execution limits](../engine/README.md#execution-limits)

## Context

`TGocciaEngine` armed a run's limits (`LimitsArm`) after it had compiled the entry, just before the entry's first
instruction. A timeout was checked only by running code: a back edge, a call, a built-in's loop. An entry whose parse
and compile took longer than the limit therefore ran to its end under it: an 11.4 MB file that takes 1.15 s to compile
ran all of its code under `--timeout=500ms` and exited 0 ([#2965](https://github.com/frostney/GocciaScript/issues/2965)).
A module a running script imported was compiled under armed limits, but nothing looked at the deadline until the
compile was over, so the run ended at the module's first call, long after the deadline, and the REPL kept the module
it had compiled for the next line to run.

The owner decided on 2026-12-10 that the limit covers it: the limit counts from the moment the file is handed to the
engine.

[ADR 0207](0207-a-runs-limits-live-in-the-engine.md) keeps a run's limits in the engine and lets code below it reach
them through one hook, `NativeWorkHook`. That hook charges instruction units and, when a limit is spent, leaves the
engine's error pending for a native to return: neither fits the parser and the compiler, which count no instructions
and run with no frame to take an error.

## Decision

- **Where the clock starts.** `Run` and `RunArtifact` arm the limits before they hand the entry's source to the
  compiler or start loading its bytecode file, after the host's setup (`PrepareHost`) and the host environment module.
  Every front end over `TGocciaEngine` (GocciaRunner, GocciaTestRunner, GocciaBenchmarkRunner, GocciaREPL,
  GocciaScriptLoaderBare, an embedder) takes the rule from there; the engine binary (`goccia`) arms its limits before
  its pre-parse, after the engine's boot. The host environment module and `InjectModuleGlobals` keep a window of their
  own, of the same length, armed when they start, as before.
- **How the compile looks.** The pre-parser's scanner, the parser, the JSX transform and the compiler keep a countdown
  and call `CheckCompileLimits` (`Goccia.NativeLimits`) every 1,024 tokens, statements or expressions. It reaches the
  VM's limit record through a second hook, `CompileLimitHook`, installed by `VMInit` and cleared by `VMDone` as
  `NativeWorkHook` is. The VM's side (`CompileDeadlinePassed`) reads the thread's `Interrupt` and reads the clock only
  once the timer has set it, so a compile that the deadline does not reach pays a decrement per step and a thread
  variable read per 1,024. There is no second deadline: the hook reads the deadline `LimitsArm` set.
- **How it stops.** A passed deadline records the timeout's abort as a back edge does (`AbortKind`, `Aborting`,
  `Interrupt`, `FrameLimit := 0`) and raises `ECompileStopped`, which the parser does not catch. The compile frees what
  it built. The entry fails with the timeout's message and `Aborted = gaTimeout`, so every host prints and reports it as
  a timeout met while running: the same message, exit code and `--output=json` error. A module compiled during the run
  fails its import with the abort, which passes every `catch` and `finally`, and its record is superseded as
  [ADR 0242](0242-every-abort-leaves-cut-short-module-evaluations-to-load-again.md) supersedes the evaluations an
  abort cut short: a later import compiles it again.
- **What the compile poll does not take.** The instruction budget does not count the compile, and the host's abort
  handle, which sets `Interrupt` too, is taken at the run's first call rather than during the compile.

## Consequences

- A file too large to compile within its limit ends as a timeout before any of it runs, in each front end, and the
  next run on the same engine (the REPL's next line, the test runner's next file on the same worker) runs as before.
- The deadline is still not looked at inside some linear passes over the source: the newline normalization and line
  split before the parse, and the copy of the source lines after it. Each takes a fraction of the parse's time and the
  next phase looks at the deadline when it starts. A native data file's parse (a `.json` import) does not look at it
  either ([#2993](https://github.com/frostney/GocciaScript/issues/2993)).
- The time before the clock starts, the engine's boot, the host's setup and the host environment module's own window,
  stays outside the entry's limit.
- `CompileLimitHook` is the second hook from code below the engine to the VM's limits. ADR 0207's rule otherwise
  stands: no unit outside the engine keeps limit state or arms a limit.
