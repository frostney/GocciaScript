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
- **How the compile looks.** The work that reads a source before it runs calls `CheckCompileLimits`
  (`Goccia.NativeLimits`) at the places this list names, through a countdown of 1,024 steps unless it says otherwise:
  - the pre-parser's scanner and the lexer at each character of a token, comment or run of white space (through the
    bound of a piece of 1,024 characters in the loops a long comment or identifier spends its time in), and the lexer
    at each character of a numeral it strips of its separators;
  - the scanner and the parser at each token, the tokens the parser takes through `Match` and the ones it scans past
    in a skip included; the parser's passes over the names one statement declares, over the binding names of a
    declaration or a pattern, over an array or object literal's elements as it turns them into an assignment
    pattern, over a parameter list's names in its duplicate check, over a type's tokens, and over a
    legacy octal literal's digits;
  - the JSX transform at each construct and each character it copies or trims;
  - the compiler at each statement and each expression; each walk over the tree at each node (the compiler's scans,
    the declaration and Annex B walks, the module checks, the `vi.mock` hoister, `goccia:ast`'s flattening); a pass
    over a statement list at each statement, with a countdown of its own, so that a short list, which a block in a
    `finally` clause compiles again for each way out of its `try`, looks at nothing; `CompactNops` at each
    instruction, and `LayOutIslands`, which takes its place for a function with a jump too long for its offset
    ([ADR 0278](0278-a-jump-too-long-for-its-offset-goes-through-islands-of-jumps.md)), at each step of its passes
    over the code, the far jumps and the islands; the copy of the source lines at each line;
  - at every step, with no countdown: each search of a module's import or export names (`AddImport`, `AddExport`,
    `AddIndirect`), whose lists grow with the module, each search of a class's private names in the parser
    (`DeclareName`, `HasDeclaration`), and each class element in the class compile's early-error check, its list of
    private names, its definitions and its static initialization;
  - a numeral's conversion: a `0x`, `0o`, `0b` or legacy octal literal's every 1,048,576 digits, a decimal literal's
    or a decimal BigInt literal's exact conversion, whose time grows with the square of its digits, every 1,048,576
    limb updates; a regular expression literal's validation every 4,096 steps of the pattern compiler;
    `goccia:ast`'s report every 1,024 characters of a string it escapes;
  - the line split and its copy of each line every 16,384 code units and the newline normalization every 65,536
    (`TextSemantics`), and the table of line starts the parse's coordinates read every 65,536.

  It reaches the VM's limit record through a second hook, `CompileLimitHook`, installed by `VMInit` and cleared by
  `VMDone` as `NativeWorkHook` is. The VM's side (`CompileStopDue`) reads the thread's `Interrupt` and reads the clock
  only once something has set it, so a compile that no limit reaches pays a decrement per step and a thread variable
  read per 1,024. There is no second deadline: the hook reads the deadline `LimitsArm` set. What the list leaves out
  looks at nothing, and the consequences below give its measured time.
- **How it stops.** The run is to stop once its deadline has passed, its host's abort handle has asked, or an abort is
  recorded; a memory refusal alone leaves the compile to finish. The stop records the abort as a back edge does,
  through the code both share (`RecordAbort`: the host's cancellation when its abort handle asked, else the timeout,
  unless an abort was recorded first), and raises `ECompileStopped`, which the parser does not catch and the handlers
  that catch every exception (the `vi.mock` hoister's) let through. A compile that fails once the run is to stop, its
  own error or this one, fails with the abort's (`RecordCompileFailure`, which reads the clock, and the two handlers
  of the engine binary, `goccia`, that print a parse and a compile error). The compile frees the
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

- A file too large to compile within its limit ends as a timeout before any of it runs, in each front end. The next
  run goes on as before: the REPL's next line on the same engine, the test runner's next file on the same worker in an
  engine of its own, and an embedder's next run on the same engine, even when its `Discard` raised during the
  finalization (`scripts/engine/embedder-host-work-test.pas`).
- The bound, measured on a fast, otherwise idle machine with sources that each repeat one construct (146 kinds: long
  tokens, comments, numerals, many names in one statement, deep nesting, classes, JSX, TypeScript, `goccia:ast`,
  `vi.mock`), each made larger by doubling until its compile took half a second or it reached 64 MB, and run under
  limits of 10%, 30%, 50%, 70% and 90% of its own compile time (the engine binary at 10%, 50% and 90%), the faster of
  two runs at each: every run ended within 160 ms of its deadline, most within 100 ms. A source's figure moves by tens
  of milliseconds from one sweep to the next, so the figures here are ranges over the sweeps made, more than ten for
  the slowest sources: a destructuring of a million names in a 9 MB source ended 91 to 114 ms past its deadline at
  70%. While other work holds the processors a run ends later still (266 ms was seen once): what runs after the stop
  waits for one like any other work. Every run under 10% ended as a timeout (the engine binary, which takes no module,
  ran the 107 sources that are scripts); a source whose own early error the parse or the compile reaches before a
  higher limit ends with that error instead. The timer thread's latency is about 10 ms. Most of what runs after the
  stop is the teardown, which looks at nothing: freeing the tree and the tokens the parse built so far, up to about
  100 ms on that destructuring. It grows with what the compile built, so a larger source ends later: an array literal
  of 4,195,000 elements in a loop, three times the sweep's size (1.7 s to compile, its jumps laid out by
  `LayOutIslands`), ended 4 to 162 ms past limits of 10% to 98% of its time.
- The sources that ended furthest past their deadline pass a span that looks at nothing and is read to its end because
  it cannot stop part way:
  - the parser's token list doubling its storage, one copy of every token so far: about 80 ms at four million
    tokens; with the teardown, a TypeScript type parameter list of two million names ended 104 to 155 ms past its
    deadline;
  - freeing the line lists of a source of 32 million empty lines (the lexer's, the pipeline's copy and the host's),
    about 120 ms; such a source ended 101 to 125 ms past its deadline;
  - code the compile shares with running code, which must not raise `ECompileStopped` when a run's code calls it: the
    interning, hashing and copies of one name. The engine binary, which compiles a 32 MB identifier in about 60 ms there,
    ended 126 to 143 ms past its deadline.
- Shorter spans that look at nothing: single library calls on one string (a search, a trim or a copy of a JSX
  text or of the transform's output, a few milliseconds for 16 million characters), the list growth of the line split
  (about 30 ms at 32 million lines), the pass over a short statement list before its statements compile, the end of a
  decimal literal's exact conversion after its digits (a division of two large numbers, about 75 ms for 262,144
  digits, whose time is [#2996](https://github.com/frostney/GocciaScript/issues/2996)), the freeing of the lexer's
  tokens once the parse is done (about 40 ms for that destructuring), and `FinishTemplate`'s two
  scans of a finished function's code, which a bytecode file's load shares outside any compile.
- A bytecode file's load (`RunArtifact`) is inside the limit but looks at nothing while it runs; the run's first frame
  takes the deadline.
- A native data file's parse (a JSON, YAML or TOML import) is inside the limit and looks at it through polls of its
  own, the ones `JSON.parse`, `goccia:yaml` and `goccia:toml` take while a script runs, not through
  `CheckCompileLimits`. The spans those parsers read to their end are
  [#2999](https://github.com/frostney/GocciaScript/issues/2999). A script that reads a `goccia:ast` report through
  `JSON.parse` stops in that parse the same way.
- The time before the clock starts, the engine's boot, the host's setup and the host environment module's own window,
  stays outside the entry's limit, and so does work a front end does before it hands the file over: GocciaRunner's
  `--source-map` runs the JSX transform once for the map before the run.
- `CompileLimitHook` is the second hook from code below the engine to the VM's limits. ADR 0207's rule otherwise
  stands: no unit outside the engine keeps limit state or arms a limit.
