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
  its pre-parse, after the engine's boot. GocciaTestRunner's `vi.mock` hoisting, which parses the whole test file, is
  inside the interval too: `HoistTestMocks` only keeps the file for the engine's next run, which hoists its mocks
  (`RunHoistedMocks`) once its limits are armed and before its entry compiles, without restarting the deadline. The
  host environment module and `InjectModuleGlobals` keep a window of their own, of the same length, armed when they
  start, as before.
- **How the compile looks.** Every pass over the source, the tree or the bytecode whose work grows with the source
  calls `CheckCompileLimits` (`Goccia.NativeLimits`) every 1,024 steps, through a countdown or, in the loops a long
  comment or identifier spends its time in, through the bound of a piece of 1,024 characters: the pre-parser's scanner and the
  lexer at each character of a token, comment or run of white space, and the scanner and the parser at each token; the
  JSX transform at each construct and each character it copies or trims; the compiler at each statement and each
  expression; each walk over the tree at each node (the compiler's scans, the declaration and Annex B walks, the
  module checks, the `vi.mock` hoister, `goccia:ast`'s flattening); a pass over a statement list at each statement,
  with a countdown of its own, so that a short list, which a block in a `finally` clause runs again for each way out of
  its `try`, looks at nothing; `CompactNops` at each instruction; the copy of the source lines at each line. The
  newline normalization, the line split and its copy of each line (`TextSemantics`) call it every 16,384 code units. A decimal BigInt
  literal's conversion, whose time grows with the square of its digits, calls it every 1,048,576 limb updates. It
  reaches the VM's limit record through a second hook, `CompileLimitHook`, installed by `VMInit` and cleared by `VMDone`
  as `NativeWorkHook` is. The VM's side (`CompileStopDue`) reads the thread's `Interrupt` and reads the clock only once
  something has set it, so a compile that no limit reaches pays a decrement per step and a thread variable read per
  1,024. There is no second deadline: the hook reads the deadline `LimitsArm` set.
- **How it stops.** The run is to stop once its deadline has passed, its host's abort handle has asked, or an abort is
  recorded; a memory refusal alone leaves the compile to finish. The stop records the abort as a back edge does,
  through the code both share (`RecordAbort`: the host's cancellation when its abort handle asked, else the timeout,
  unless an abort was recorded first), and raises `ECompileStopped`, which the parser does not catch and the handlers
  that catch every exception (the `vi.mock` hoister's) let through. A compile that fails once the run is to stop, its
  own error or this one, fails with the abort's (`RecordCompileFailure`, which reads the clock). The compile frees the
  tree and tokens it built; the function templates it already registered stay registered, unreachable, until the engine
  is destroyed. The entry fails with the abort's message and `Aborted` (`gaTimeout`, or `gaHostAbort` for the host's
  cancellation), so every host prints and reports it as one met while running: the same message, exit code and
  `--output=json` error. A module compiled during the run fails its import with the abort, which passes every `catch`
  and `finally`, and its record is superseded as
  [ADR 0242](0242-every-abort-leaves-cut-short-module-evaluations-to-load-again.md) supersedes the evaluations an
  abort cut short: a later import compiles it again. `goccia:ast`'s `parse`, a native that compiles nothing but parses
  while the script runs, throws the abort's error, which no `catch` takes.
- **One finalization.** One `try`/`finally` in `RunEntryHooked` ends the whole armed interval, however it ends: a
  compile the limits stopped, an entry that did not compile, a host callback (`OnWarning`) that raised, a run that
  failed or finished. A run that failed or aborted, its compile included, discards the work pending when it ends, the
  work the host queued before it and the timers its host environment module set among it
  (`DiscardFailedRunWork`). The limits are disarmed there, except for a test or benchmark file whose entry ran to its
  end, whose suites they still cover.
- **What the compile poll does not take.** The instruction budget does not count the compile.

## Consequences

- A file too large to compile within its limit ends as a timeout before any of it runs, in each front end, and the
  next run on the same engine (the REPL's next line, the test runner's next file on the same worker) runs as before.
- The bound, measured on a fast machine on the 11.4 MB file of
  [#2965](https://github.com/frostney/GocciaScript/issues/2965) (1.25 s to compile): at every limit from 50 ms to
  1,150 ms the compile took the deadline within 16 ms of it (the timer thread's latency is about 10 ms), and the run
  ended at most 90 ms after that. What runs after the stop is the teardown, which looks at nothing: freeing the tree
  and the tokens the parse built so far, 3 ms at 200 ms and 75 ms to 90 ms once the parse is done. Inside the passes,
  what looks at nothing is single library calls on one string (a search, a trim or a copy of a JSX text or of the
  transform's output, a few milliseconds for 16 million characters), the pass over a short statement list before its
  statements compile, and `FinishTemplate`'s two scans of a finished function's code, 0.4 ms on that file, which a
  bytecode file's load shares outside any compile. Code the compile shares with running code looks at nothing either,
  since a run's code must not meet `ECompileStopped`: the interning, hashing and copies of one name. An identifier of
  16 million characters spends about 50 ms there, and its compile was measured stopping up to 50 ms past the
  deadline.
- A bytecode file's load (`RunArtifact`) is inside the limit but looks at nothing while it runs; the run's first frame
  takes the deadline.
- A native data file's parse (a `.json` import) does not look at the deadline either
  ([#2993](https://github.com/frostney/GocciaScript/issues/2993)).
- The time before the clock starts, the engine's boot, the host's setup and the host environment module's own window,
  stays outside the entry's limit, and so does work a front end does before it hands the file over: GocciaRunner's
  `--source-map` runs the JSX transform once for the map before the run.
- `CompileLimitHook` is the second hook from code below the engine to the VM's limits. ADR 0207's rule otherwise
  stands: no unit outside the engine keeps limit state or arms a limit.
