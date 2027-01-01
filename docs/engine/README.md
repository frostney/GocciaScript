<!-- doc-length-limit: 890 -->
# Engine

This is GocciaScript's engine. It keeps Goccia's lexer, parser and RegExp compiler (`source/units`) and provides
everything after the AST: compiler, register bytecode, VM, object model, GC and built-ins (`source/engine`). It began as
a spike to find out whether an FPC engine built for speed could match or beat QuickJS while passing test262; it replaced
the old engine, whose units are gone, and every application in `source/app` runs on it.

## Executive Summary

- **What is here** — how to build, run, test and change the engine in `source/engine`; [design.md](design.md) describes how it works inside
- **The compiler matters** — it needs FPC 3.3.1 from fpc-toolchain, at the build `toolchain.lock` pins; older builds hang on or miscompile parts of the engine ([Build](#build))
- **The gate** — a change adds no test262 failure and keeps the Web Tooling digests; one near allocation or rooting also passes a GC stress run ([Gate](#gate))
- **Limits and hosts** — the page has the reference for execution limits, script entries, workers, sandbox mode, bytecode files and each command-line program
- **Before you write engine code** — read the [working rules](#working-rules) on rooting, hot functions and inlining

## Status

test262 runs through `.github/workflows/engine.yml` against the pinned suite on every pull request that changes a file
it reads, the engine's sources among them ([which jobs a pull request runs](../build-system.md#which-jobs-a-pull-request-runs)), and every
test passes (with the corrections in `scripts/test262-patches`, [test262](../test262.md)). The JavaScript suite
under `tests/` passes in full on every platform. A failure in either fails the job.

Largest remaining test262-adjacent gaps outside the pinned run: Intl (Temporal's non-ISO calendars and
locale data), realms (`$262.createRealm`, ShadowRealm), import defer, immutable ArrayBuffers. Performance is measured against QuickJS and Node with `scripts/engine/wallclock.sh` on JetStream and
the Web Tooling Benchmark.

## Layout

| Path | Contents |
|---|---|
| `source/engine/` | the engine: `Goccia.Core` (values, cells, shapes, GC), `Goccia.Compiler`, `Goccia.Instructions`, `Goccia.VM`, `Goccia.ObjModel` and the built-in units; `goccia.dpr` is the command-line host |
| `source/engine/prelude/` | built-ins written in JavaScript (RegExp's spec layer, Set methods, iterator helpers, disposal, base64); compiled at start-up, snapshotted into the binary by the build |
| `scripts/engine/` | build, gate, gcstress and wall-clock scripts; `ci/` holds the tests the Engine workflow runs; `run262.py` is the contract-4 test262 runner (its host object, `$262.js`, is `source/engine/prelude/test262host.js`) |
| `docs/engine/` | this file and [design.md](design.md) |

## Build

The engine builds with FPC 3.3.1 from fpc-toolchain (native TLS threadvars), build 3.3.1+5 or later; CI uses the build
[`toolchain.lock`](../../toolchain.lock) pins, and lwpt compiles with the `fpc` on the `PATH` ([Build System —
Prerequisites](../build-system.md#prerequisites)). Older builds hang in the DFA pass on some units (before 3.3.1+4) or
drop part of a threadvar's address at -O1 (patches 0121 and 0123, by 3.3.1+5); 3.3.1+5 can fail an incremental compile
(0124 to 0128 in 3.3.1+6); 3.3.1+6 at -O4 hoists an array or record field load out of a loop into a copy it then
indexes (0129 in 3.3.1+7); up to 3.3.1+16, -O2 on aarch64-darwin can reuse the register of a threadvar's or global's
address that a loop still reads through (0163 and 0164 in 3.3.1+17, [Working rules](#working-rules)); up to 3.3.1+20,
-O3 on x86 can test a field through an address it no longer loads (0233 in 3.3.1+21); up to 3.3.1+21, a loop in a
routine with labels can overwrite a register it still reads (0251 in 3.3.1+22); up to 3.3.1+22, a routine on Windows x64
can change the upper half of one of `xmm6` to `xmm15`, which its C caller needs (0296 in 3.3.1+23); up to 3.3.1+23,
setting the machine's time on Linux changes how long a wait or a time limit takes (0347 in 3.3.1+24):

```sh
lwpt build --mode release engine             # build/engine/goccia
sh scripts/engine/build.sh            # the same, logged to build/engine/build.log
build/engine/goccia file.js           # run a script (always a Script; modules run through --test and the test262 host)
build/engine/goccia --help            # list the options (-h too)
build/engine/goccia --test262 --help  # list the test262 host's options
```

A command line that cannot be run (status `2` below) is refused before anything runs, with the error, the usage line or
both on stderr; `--` ends the options, so a file whose name starts with `-` can run. On Windows the binary never
receives an empty argument: the runtime that splits the command line makes an argument only once it has a character for
it, and reads `""` as one quote character. `scripts/engine/cli-options-test.sh` checks every refusal and every option.

Exit statuses follow the [CLI conventions](../contributing/cli-conventions.md#exit-codes); `4` and `9` are its own:

| Status | When |
|---|---|
| `0` | The file ran to its end; `--help`; `--test` printed the file's report or its suite error, a failed test, a syntax error and a spent limit included; `--test262` printed the case's outcome record, whatever the outcome |
| `1` | The file did not run or failed: a syntax error (`parse error: ...` on stdout), an early error the compiler finds (`compile error: ...`), an uncaught exception (`Uncaught ...`), a spent limit (`Fatal error: ...`), a file that is not there, or an invalid option value (`Invalid value for --<option>: ...` on stderr); under `--test` too, a source too long to compile and a memory limit the engine's set-up does not fit under |
| `2` | The command line could not be run: no file, an unknown option, a value on a boolean flag, a missing option value, an empty or a second file argument, a file name or working directory that is not UTF-8 |
| `4` | `--test`: the test host's own set-up failed (`__GOCCIATEST__ setup error: ...`), before the file ran |
| `9` | `GOCCIA_WATCHDOG=N`: the development watchdog ended a run that went on for more than N seconds |
| `70` | An engine fault: the engine found its own state broken (`Engine fault: ...` on stderr), or under `GOCCIA_ARTIFACT_ROUNDTRIP=1` a bytecode file it wrote did not read back (`artifact round trip: ...`) |
| other | An exception that nothing handled, such as the runtime's `217` |

Without `--max-memory`, or with `0`, the heap ceiling is the default, as for `GocciaRunner`, and the option wins over a
test file's `max-memory`; `--max-instructions=0` and `--timeout=0` set no limit, `--max-stack=0` the VM's own bound.

The `engine` entry brings the Pascal include of each JS prelude in `source/generated` up to date, then builds in two stages:
the first binary compiles the preludes and writes their bytecode, the second embeds it. It always compiles
optimized (`-O4`); `--mode release` strips the binary and a development build keeps line information.
On Linux x86-64 it fails when `scripts/engine/tlsscan.py` finds a native-TLS miscompile (a threadvar address with
an absolute relocation), the bugs 3.3.1+4 and 3.3.1+5 fix; it stays as a guard against a toolchain that regresses, and is
skipped when python3 or binutils is missing. It also fails on a call whose target is a threadvar: FPC 3.3.1's GNU
assembler output (`-Aas`, the AFL fuzz build) writes a call of a procedural threadvar as a direct call of the variable
(`call U_$...` for `call *%fs:...@tpoff`), which jumps into the thread's data, and ld refuses it from another unit as
a TLS mismatch. The engine calls each of its hook threadvars through a local copy (`CallLazyCompileHook` and the
others), which FPC calls through a register. A new hook called directly fails the check in every native Linux x86-64
build, though only the AFL build miscompiles it. The full build (`lwpt build` without entries) includes `engine` and
every application, each built the same way.

The engine builds for every target GocciaScript ships: Linux and macOS on x86-64 and aarch64, Windows on x86-64 and
i386. Only Linux x86-64 has the JIT (`GOCCIA_JIT` in `Goccia.Checks.inc`): it emits code for the System V calling convention
and names its thread's variables by their distance ([ADR 0399](../adr/0399-every-thread-compiles-its-own-code.md)). Each JIT publication is written to a private writable mapping and sealed
read-execute before use. An engine frees its own compiled code when it ends, and a thread's last engine the stubs they share.
The code of eval code and of a Script's top level that `TGocciaEngine` runs, which run once, is released when the eval returns or the Script's top level ends, and the next code that fits reuses its mapping (`ReleaseScriptCode`).
See [ADR 0194](../adr/0194-jit-code-mappings-are-sealed-read-execute.md) and [ADR 0430](../adr/0430-eval-code-is-released-when-the-eval-returns.md).
The other targets run the interpreter. With `FPC_TARGET_CPU` and
`FPC_TARGET_OS` naming another platform, the snapshot comes from a program built for the host
(`scripts/hooks/prelude-snapshot.pas`), since it holds the same bytes on every platform, and the target is built with
it; the target's library paths come from FPC's own configuration
([Build System — Cross-compiling](../build-system.md#cross-compiling)). aarch64 needs 3.3.1+7: earlier builds form a `tbz` or `tbnz`
past its 32 KiB reach (patches 0131 to 0134). Without `fork` (Windows),
GocciaTest262Runner starts itself again for each case (`--isolation=process`), killed at the deadline as a forked
case is ([ADR 0215](../adr/0215-every-test262-run-has-a-worker-process-of-its-own.md)).

### Proper tail calls

A call in tail position (ES2026 §15.10.1 IsInTailPosition: strict code, not a generator or async function, no try
block, `using` declaration or `for-of` loop still to act after it) gets bit 41 of its `opCall` or `opCallV`, set
by `Goccia.Compiler` for a `return`'s value and a concise arrow body, through `?:`, `&&`, `||`, `??` and a comma
expression's last operand (§15.10.2). Once the frames are 1,024 deep, or half a smaller `--max-stack` bound,
such a call of a bytecode function replaces the calling frame (`XTailCall` in `Goccia.VM`): FastLoop hands it to
Execute, and compiled code exits to the interpreter at it. A shallower one stays an ordinary call, so stack traces
keep its frames and compiled code its own calls. A construction's frame, a native, bound or proxy callee, a
generator or async callee, and another realm's function keep their frames
([ADR 0187](../adr/0187-g2-reuses-a-frame-for-a-tail-call-only-past-a-depth-floor.md)).

### Execution limits

The host takes GocciaRunner's limits: `--timeout=` (500ms, 5s, 2m or milliseconds), `--max-instructions=N`,
`--max-stack=N` (nested calls below the entry's frame; 0 or none is the VM's bound of 200,000) and
`--max-memory=`. A spent timeout or
instruction budget aborts the run: every taken backward jump and every call checks it, no `catch` or `finally`
runs and no further job runs, and the host prints `Fatal error: file timed out after Nms` or `Fatal error:
Execution exceeded instruction limit of N` and exits 1. A timer thread interrupts the engine thread by setting
its `Interrupt` and dropping its frame bound to 0, which the existing frame check of each call sees, so calls pay
nothing extra (a host without threads polls the deadline from the instruction counter instead:
[WebAssembly](../webassembly.md)). Under an instruction budget `Execute` counts every instruction itself and skips
`FastLoop` (on a host without threads it enters a copy of `FastLoop` that counts); the count is exact and the same on
every run. Compiled code keeps every one of these limits: it charges its
instructions per block as the interpreter would, so the count is the same with the JIT on and off, polls the
interrupt at its back edges and checks the thread's frame bound at its calls ([ADR 0276](../adr/0276-compiled-code-keeps-a-runs-limits.md)).
The optimizing tier keeps no count or frame bound: a counted or frame-bounded run never enters it, and on an engine
that installed one of its regions such a run is interpreted.

With `--test` the four limits come from the command line (a `goccia.json` gives only `max-memory`, and no timeout is set
by default) and bound the file as GocciaTestRunner's do: the host gives them to its engine, whose `Run` arms them and
whose `RunTests` keeps them to the end of the suites' report. The timeout and the memory limit also cover the file's
mock hoisting, parse and compile, which the instruction budget does not count; all four cover the code that runs: the
top level, `describe` bodies, hooks and tests, a `vi.mock` factory, an async test and the jobs and timers it waits for,
and the report. The engine's and the testing library's set-up run before the other three, under the memory limit (exit 1
if it does not fit). A spent timeout, instruction budget or memory limit ends the file wherever it is spent, no `catch`
or `finally` runs, and the host prints `__GOCCIATEST__ {"suiteError":"file timed out after Nms"}` (or `Execution
exceeded instruction limit of N`, or the memory limit's message) and exits 0, in GocciaTestRunner's words. `--max-stack`
counts from each test function's own frame (`CallRebased`), so a test may catch its `RangeError`.

The frame bound stays 0 while the interrupt is set, also where the engine's own thread raises it. It does so in
four places, each after a look at the interrupt: where a run sets its bound (`SetMaxFrames`), before and after the
call of a test function whose frames count from its own frame (`CallRebased`), and where a memory refusal is
delivered (`DeliverMemoryRefusal`). A stop another thread publishes between that look and the write has its frame
bound of 0 overwritten, and calls would then pass it by until the next back edge. So each of the four writes ends by
putting such a stop in force again (`RestoreStops` in `Goccia.VM`): the host's abort request is published again under
its signal's lock, and the interrupt is read again with the timer's lock held, which the timer thread holds for its
stores ([ADR 0285](../adr/0285-a-test-s-deadline-ends-by-stopping-its-timer-before-its-abort-is-cleared.md)), and the
frame bound dropped when it is set. `scripts/engine/frame-bound-stop-test.pas` publishes a request and a timer's fire
inside each of the four windows (`FrameBoundWindowHook` in `Goccia.VM`, a hook for tests that only a host's own code
sets) and checks that the next call ends the run.

**The deadline's timer.** The timer thread fires at the deadline. Its fire also ends a wait the run is in: a fetch,
`Atomics.wait`, an `Atomics.waitAsync` timeout or a host's work. So a waiting run stops at the deadline too, not at
the end of its wait. While the engine's thread waits (`WaitForRunEvent` in `Goccia.VM`), it gives its event to the
timer (`RunWait`), and the timer thread sets it as it fires. Both happen under the timer's lock, so a fire is never
missed.

A run's deadline, and the end of an `Atomics` or `fetch` wait, is a tick of `GetTickMilliseconds`
(`Goccia.TimingUtils`), which setting the machine's time does not move. Read that clock wherever a time is compared with
such a tick, not Free Pascal's `GetTickCount64`, which is the wall clock on macOS.

A host's work counts when its code waits through `WaitForNativeEvent` (`Goccia.NativeLimits`). Once the deadline has
fired, each such wait returns within a millisecond, so code that waits on in a loop does not spin. A wait the host's
code makes on its own, such as a plain `RTLEventWaitFor`, is not ended at the deadline.

On macOS the thread sleeps on a kqueue timer marked critical (`NOTE_CRITICAL`), which the system barely delays. The
plain timed wait it used before woke up to 150 ms late on hosted CI runners, and up to 200 ms at background priority.
Now a loop or a wait there stops within a few milliseconds of the deadline, though at background priority on Apple
silicon the system can still run the thread late. On Windows the thread wakes at the system's timer tick, up to about
27 ms late. A timer naps a day at most, however far off its deadline is.

When a run ends, its timer thread stays and waits for the next run in the process, of any engine, instead of ending
([ADR 0327](../adr/0327-a-deadlines-timer-waits-for-the-next-run.md) has what that saves). At most 32 threads wait like
that, and they end with the process.

On macOS a timer ends with its run, because each holds one file descriptor, its kqueue. It is closed when the run ends,
and a child process does not inherit it. When the process has no descriptor left, the timer uses the plain timed wait, and
the run goes on as late as that wakes. [ADR
0314](../adr/0314-the-deadlines-timer-wakes-on-time-and-its-fire-ends-the-runs-waits.md) has the measurements, and
[ADR 0281](../adr/0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md) the kernel's rule.

`scripts/engine/limit-timer-on-time-test.pas` checks this. A native wait of 20 s under a deadline of 200 ms must end
within 2 s, and a run of 300 ms under a deadline of 2e13 ms must leave the timer thread asleep and, on Linux and macOS,
have that deadline on the monotonic clock. On macOS the run's kqueue must close on exec and be closed when the run
ends, and a loop, calls, native work and the waits must each end as a timeout, with the timer firing within 20 ms of
the deadline in three of five attempts. `LimitTimerPlainWait` and
`LimitTimerFiredLateMs` (`Goccia.VM`, settings for tests that only a host's own code uses) make the timer use the
plain timed wait and say how late it fired, so the test can show what the critical timer changes. On a desktop Mac the
plain wait is late enough for that only at background priority (`taskpolicy -b`).

The timeout counts from the moment the host hands the file to the engine, before its pre-parse, parse and compile
(and the test runner's `vi.mock` hoisting) ([ADR 0277](../adr/0277-a-runs-deadline-covers-its-compile.md)). No code
runs then, so nothing takes a back edge or a call: the work that reads the source calls `CheckCompileLimits`
(`Goccia.NativeLimits`) as it goes, at the places ADR 0277 lists: mostly every 1,024 steps (characters of a long
token, tokens, JSX constructs, statements, expressions, tree nodes, instructions), at each name a module imports or
exports (one statement's list of names has no cap), and at each step where one step's work grows with the source (a
class element), with the numeral conversions, a regular expression literal's validation and the text passes on step counts of their own. Measured
on an idle machine with sources that each repeat one construct, a run ended within 160 ms of its deadline, most within
100 ms; ADR 0277 names the spans behind the largest figures. It reaches the VM through `CompileLimitHook`, which
`VMInit` installs and `VMDone` clears. Under a deadline each look reads the clock and fires a deadline that has
passed on the engine's own thread (`CompileStopDue` in `Goccia.VM`), so a compile does not wait for the timer
thread ([ADR 0281](../adr/0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md)). Running
code stops when that thread fires, except at a compile it starts (the `Function` constructor, a dynamic
`import()`), which stops by the clock too. What the host has the engine parse or evaluate before the entry (a manifest, globals, the host environment module) runs under the same limits, each step with a window of its own ([Virtual Modules § Limits](../virtual-modules.md#limits)).
`scripts/engine/compile-deadline-clock-test.pas` checks this with every timer thread held back ten minutes
(`LimitTimerHoldBackMs` in `Goccia.VM`, a setting for tests that only a host's own code sets: no command line
option or environment variable reaches it). The compile stops once the deadline has passed or the host's
abort handle has asked: it records the abort as a back edge does (`RecordAbort`, the host's request first) and raises
`ECompileStopped`; the compile frees the tree it built (the function templates it registered stay until the engine is
destroyed) and the host prints the same `Fatal error: file timed out after Nms`, or reports the host's cancellation. A
deadline that passes after the compile is taken at the run's first call. The instruction budget does not count the
compile.

The memory limit is always in force: `--max-memory`, else half of the memory available to the process (a Linux
cgroup's limit, else physical memory) up to 8 GB (700 MB on a 32-bit build). Under a limit the nursery is no larger than 8/17 of the room (a little under half) that old space and the charged bytes leave below it, fitted again as either grows, so the collection that
tests the limit runs, at the first refusal, before the heap can pass it by more than 128 KiB ([Memory Ceiling](../garbage-collector.md#memory-ceiling)). A full collection that leaves more live than the limit refuses at
the next back edge or call with a catchable `RangeError: Allocation failed: GC heap size exceeds the configured
memory limit` ([ADR 0185](../adr/0185-g2-refuses-memory-at-the-next-safe-point.md)). At a call with at least 1,024
frames on the stack it is `RangeError: Maximum call stack size exceeded` with the stack-memory suggestion. A script
can catch it, drop what it holds and go on. Eight refusals in a row that free nothing end the run as a spent limit
does, with `Fatal error: Live heap of N bytes exceeds the memory limit of M bytes` (exit 1; GocciaRunner's JSON report
names it `MemoryLimitError`). A limit below what the engine's own set-up needs (with `--test`, the test API's too) ends before the script with `Fatal error: The engine's set-up does not fit under the memory limit of M bytes` (exit 1). An explicit reservation that does not fit, such as an `ArrayBuffer`'s bytes, an array's
elements or a built string, is a `RangeError` at once. Those refusals are counted with the others; when they are what
reaches eight, the fatal line names the request instead: `Fatal error: An allocation of N bytes does not fit under the
memory limit of M bytes` ([ADR 0210](../adr/0210-a-refused-reservation-counts-toward-the-memory-limits-end.md)). Compiled loops poll for both at every back edge (one compare of the thread's `Interrupt`): the
baseline code exits to the interpreter there, and an optimized region leaves at the jump with its frame state
written back. `scripts/engine/limits-test.sh` checks all of this but the look at each of a module's names: those
names are found through a table ([ADR 0279](../adr/0279-module-names-are-found-through-tables.md)), and the 10,000
names its cases held now compile in about 20 ms, less than the smallest limit a case sets (50 ms).

A built-in whose loop runs as often as the script says (an array-like's `length` up to 2^53 - 1, a `split`, an
iterator's values, an object's own keys) polls the same `Interrupt` each step (`PollInterrupt`), since it takes no back
edge or call and may allocate nothing the memory limit counts: `Array.prototype.join.call({ length: 2 ** 53 - 1 })` ends
at the deadline instead of running on. Listing own keys (`Object.keys`, `Reflect.ownKeys`) polls once per key, and so
does each built-in that then walks them (`Object.values`, `entries`, `assign`, `getOwnPropertyDescriptors`,
`defineProperties`, `freeze`, `isFrozen`, spread, rest, `for-in`): a String object's millions of characters are millions
of keys, whose index atoms count against the memory limit for as long as the engine lives. A spread array looks once per
1,024 values, for one unit each.

`JSON.parse`, and with it a JSON module import, charges one step per value it reads, as `JSON.stringify` charges one per
element or member it writes. It polls every 1,024 values, behind a countdown, and charges the rest when the text is
read. A long span polls on its own: a string's value (however the string is written), a run of white space and a
number's digits each charge one step per 4,096 code units. Before it reads, it copies the whole text in pieces of 65,536
code units, with a look at the limits between them that charges nothing. A parse under way when the deadline passes, the
budget is spent or the host aborts ends at its next poll with the limit's error and frees what it built.

The YAML and TOML parsers behind `goccia:yaml`, `goccia:toml` and their file imports charge one step per YAML event,
and one per TOML table header, key-value line, array, inline table and entry of either (`CheckDataWork`, through
`CheckNativeWork`). A span of 4,096 code units or more charges one more step for each 4,096 it reads: a YAML scalar or
other token, with the blank lines and comments before it; a TOML string, bare key, bare value, or run of white space,
blank and comment lines, each counted on its own; and each pass over the digits of a long number. Nothing else is
charged, so a document without such a span counts the steps it counted before.

Other passes look at the limits without a charge (`CheckDataLimits`, through `CheckNativeLimits`): the scan for control
characters that each parser makes before it starts, every 4,096 code units; the YAML scanner, every 1,024 tokens, so
that tokens that make no event, such as document markers, stop too; the walks over a mapping's keys and the keys a YAML
merge copies, every 1,024, and the walks that build a YAML key's canonical text, at each container and every 1,024
items or 4,096 code units of a string; the parts of a dotted TOML key, every 1,024 parts and every 4,096 code units of
them; and the conversion of the parsed tree into the JSON text the engine builds its values from (`DataTreeToJSON`),
every 1,024 nodes and every 4,096 code units of a string. Each parse first copies its text in pieces of 65,536 code
units with such a look between them, as `JSON.parse` does.
So an import of a 20 MB file that holds one YAML scalar stops
within about 15 ms of a deadline that passes while it reads, on an arm64 Mac; it used to read the whole scalar first,
more than a second past the deadline. A plain scalar is then compared with `null`, `true` and `false` only when it is
as long as the word.

What still runs without a look at the limits is outside the parsers' loops. A garbage collection does not stop for a
deadline: one on a heap of millions of parsed values takes tens of milliseconds (about 55 ms for the 2,000,000 objects
of a JSON array of 48 million characters on an arm64 Mac). Freeing what a stopped parse built takes 7 to 11 ms for
20,000 TOML tables, and giving back the copy of a text of 100 million code units about 6 ms on Linux x86-64. An import
reads and decodes its file before its parse starts.

Strings that `join`, `JSON.stringify`, `padStart`, `padEnd`, `repeat` and a concatenation (`+`, `+=`, `concat`,
template literals) build stop at V8's length bound, 536,870,888 code units, with `RangeError: Invalid string length`,
before anything is made. A longer source does not compile (`Source is too long`): the passes over it count in 32 bits.

The timer is a plain thread of the system unit's (`BeginThread`), and a timer that ends is joined
(`WaitForThreadTerminate`): the join sleeps until the thread has ended. `TThread.WaitFor` looks for the end only every
100 ms on the main thread, and a loop that yields until the end gives the processor away on a busy Mac ([ADR
0324](../adr/0324-the-deadlines-timer-thread-is-joined.md)).

A regular expression search looks at the deadline and the host's abort while it runs ([ADR
0317](../adr/0317-regexp-searches-look-at-the-run-limits.md)). The matcher looks every 65,536 of its steps, on one
countdown: across all the start positions a search tries, the lookarounds it runs, a lookaround inside a lookaround too,
and the pattern's next searches ([ADR 0325](../adr/0325-the-searches-of-one-pattern-share-a-countdown.md)).
So the short searches of a loop over matches look as often as one long search. A back reference counts toward it three
steps per code unit it compares, and each write of all the capture slots (two per group) a step per four slots: an
attempt's clearing, a choice point's save and restore, a lookaround's copy in and out. So a pattern of thousands of
groups looks as often as one of a few. The skip to the next start position that can match looks every 1,048,576 code
units it reads, and brings the matcher's next look a step closer per 16 ([ADR
0447](../adr/0447-a-regular-expression-search-scans-for-its-next-start-and-a-lazy-loop-for.md)). So `/(?:a|x)*b/.test(("a".repeat(20000) + "c").repeat(40))`, which ran
18 s under `--timeout=100`, ends within a few milliseconds of it. The step limit is apart and unchanged: it counts per
start position.
The matcher works out from a pattern what it can go past without trying, and reads that four code units at a time: a
search the positions that cannot start a match (under `m`, `^` goes from line to line), and a lazy loop over one
character, such as `[^;]*?`, the characters that what follows it cannot start with.

The native loops over a search's matches look at all the limits every 1,024 matches, behind a countdown. These are
`match` with a global pattern, `replace` and `replaceAll` with a pattern or a string, and `split` with a pattern, which
searches for each separator where no script code can tell that from the specification's try at every position. A `split`
pushes all of a pattern's groups for each part, so it looks sooner by one search per 8 groups. The searches
between two looks of the loop share the matcher's countdown, so together they take at most 65,536 steps without a look.
Each match, or each part a `split` makes, costs one step of an instruction limit, as each part of a `split` with a
string does; a `replace` of one match costs its one step. The matcher's own steps cost nothing: a search is one call, as
an `indexOf` is. So a single long search under `--max-instructions` alone runs to its end, and a deadline or the host's
abort stops it. The loop that builds a replacement looks sooner the longer its template is. A replacer function is
script code called for each match, and `matchAll` hands out one match each time script code asks for the next: both stop
as script code does. A `Symbol` method called directly and a subclass's `exec` run through the prelude's JavaScript,
which does too.

`repeat`, `padStart` and `padEnd` write a long text in pieces of at most 65,536 code units, and look at the limits
after each full one, for one step of an instruction limit (`RepeatCodeUnits`). A text of 500 million code units is 1 GB of fresh memory, and on a
busy or virtual machine the system can take long to hand it out ([ADR
0324](../adr/0324-the-deadlines-timer-thread-is-joined.md)).

A built-in that reads a whole string looks at the deadline and a host's abort every 4,096 to 65,536 code units
(`PollDeadlineLimits` in `Goccia.VM`): `normalize`, the case mappings, `encodeURIComponent` and its siblings,
`parseInt`, `parseFloat`, `Number`, `JSON.stringify` and the comparison of two long strings, also in a search through
an array. So does the hash of a long string that becomes a key of an object, a `Map` or a `Set`, or a `Symbol`'s.
`TextEncoder` looks every 262,144, `BigInt` every `LOOK_WORK` steps, a RegExp compile every `REGEXP_STEP_WORK`. None
charges instruction units. `escape` and `unescape` are prelude JavaScript and stop as script code does. `normalize`
hands the normalizer pieces across whose ends nothing reorders or composes, so the result is the whole text's.

Code below the engine, in `source/units`, cannot call `PollInterrupt`: a sandbox's glob, grep and fuzzy search walk
files and run the regex matcher of `Goccia.RegExp.VM`. It polls `CheckNativeWork` (`Goccia.NativeLimits`) instead,
which charges one unit of native work through the `NativeWorkHook` the engine installs for as long as the thread has
a VM (`PollInstructionUnits`): it observes the same deadline, instruction budget, memory refusal and host abort as
`PollInterrupt`. A refusal raises `ENativeWorkStopped` with the engine's error pending, the uncatchable abort of a
spent limit or the catchable `RangeError` of a memory refusal, and the native returns `False` with it pending. On a
thread with no engine there is no run, and `CheckNativeWork` checks nothing
([ADR 0207](../adr/0207-a-runs-limits-live-in-the-engine.md)). `scripts/engine/native-work-hook-test.pas` checks this.
Code below the engine that waits for another thread, such as a provider download waiting for its worker, waits
through `WaitForNativeEvent` (`Goccia.NativeLimits`) and the `NativeWaitHook` the engine installs beside
`NativeWorkHook`: the wait is the engine's `WaitForRunEvent`, so a host's abort wakes it, and it returns `False` once
the host has aborted the run. It reads the run's deadline from the deadline it was given
([ADR 0211](../adr/0211-a-provider-download-runs-on-a-worker-the-run-stops-waiting-for.md)).

BigInt multiplication, division, exponentiation, radix conversion and parsing take time that grows faster than
their operands, so `TBigInteger` asks the engine through `BigIntegerAbortCheck` as it goes: a spent limit stops the
operation, and its caller polls and aborts before the unfinished value is used. A BigInt has at most 2^30 bits (V8's
bound), but a literal is not checked. `BigInt` refuses a longer string as no number (`SyntaxError`); a product, power
or left shift past it is `RangeError: Maximum BigInt size exceeded`, decided from the operands' sizes. A shift count of
any size is exact: a right shift past the bound leaves 0 or -1. A power of two raised to a power is a shift.

Whatever the frame bound, a call that native code makes (a getter, a `toString`, a sort comparator, a generator's
`next()`) nests the interpreter on the native stack, so it is refused with a `RangeError` once that stack runs low.

### HTML-like comments

The `goccia` host runs the whole language (an unrestricted profile), but reads HTML-like comments
([Annex B](../language.md#annex-b-web-browser-legacy-features)) only under `--compat-annex-b`, which sets the profile's
`AnnexB` switch (`ProfileHTMLComments` in `Goccia.Core`). The pre-parse lexes as the parse does, and `BuildLazySource`
keeps its setting for the lazy compiles, which run under a default profile. The test262 host (`InitTest262Engine`)
turns `AnnexB` on for every case, and `goccia --test` reads `compat-annex-b` from the test file's configuration, or
takes `--compat-annex-b` as GocciaTestRunner does.
`scripts/engine/html-like-comments-test.sh` checks the host with and without the flag
([ADR 0222](../adr/0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md)).
An embedder's unrestricted profile reads HTML-like comments only under `AnnexB` too, on every entry path
([Embedding](../embedding.md#preprocessors-and-compatibility), [ADR 0306](../adr/0306-unrestricted-profile-reads-an-entry-as-the-whole-language.md));
`scripts/engine/unrestricted-profile-test.pas` checks each switch's form on those paths under both profiles.

### Script entries with imports

An explicit `--source-type=script` entry keeps GocciaScript's acceptance of import and export declarations
([language.md](../language.md#modules)); a `.cjs` entry, always a Script, refuses them with a `SyntaxError`
(`RefuseModuleDeclarations` in `Goccia.Eval`, [ADR 0212](../adr/0212-a-cjs-entry-is-always-a-script.md)). The engine takes the entry's import declarations and re-exports out of the
Script and runs them, each at its own line and column, as a module of their own keyed by the entry's path plus
`#script-imports`, so its requests resolve as the entry's would, from the entry file's real directory when a symlink
names it. That module's graph links as one, so a missing export fails before any module evaluates, and a missing
module or export is located at the name the entry was run under ([Errors](../errors.md), a `.gbc` entry as its frames are). It then evaluates, through the event loop when a top-level await
waits on more. Each imported name then becomes a const global lexical binding that shares the cell of the binding
it imports: it reads live, throws in that binding's temporal dead zone, and refuses assignment. An export
declaration declares its binding as it would without `export`. The entry's own file, imported by a module, loads
as a separate module.

### Host environment

GocciaRunner takes `--host-environment=<module>` and the config key `host-environment`, as
[Host Environment](../host-environment.md) describes. The module is evaluated before the entry. Its clocks reach
`Date`, `Temporal.Now` and `performance`, and its `random(streamId)` reaches `Math.random` (stream `0n` for the
first realm, a derived stream for each other realm). The time zone is read once, when the module loads, where
GocciaScript reads it on each use. A named zone gives `Date` its local time from the zone's TZif data
(`Goccia.Temporal.TimeZone`), as Temporal reads it, rather than from libc's `TZ`. `performance.now()` counts from
the time origin, taken as the monotonic time, the epoch time, then the monotonic time again. An error thrown in
the module is located there, without its source.

### Reports, workers and the audit log

An uncaught value is reported from its string data properties only (`name`, `message`, `Symbol.toStringTag`): a
getter or Proxy trap does not run, and an object without them reads as `[object Tag]`, as GocciaRunner reports it.
An error a host prelude makes with `newError` (a `DOMException`, whose `name` and `message` are prototype getters)
falls back to the name and message it was made with, which `newError` keeps in internal slots the script cannot see. The `message` of the global `error` event reads them the same way (`n.errorHeader` in the events prelude), so `reportError(new DOMException("boom", "AbortError"))` gives `Uncaught AbortError: boom`.

A JSON report's `memory.gc` comes from the engine's heap: `liveBytes` is the old space and the nursery's used part,
garbage included until a collection frees it; `peakLiveBytes` is the most the heap held at a collection or a
direct old-space allocation; `allocatedDuringRunBytes` counts every byte allocated after the engine was made.
The engine does not count objects, so `startObjectCount`, `endObjectCount` and `collectedObjects` stay 0. One file reports
its memory at the top level. Files run at once report each file's memory and their sum, and files run one after
another report only the sum.

A directory's files run at once when more than one worker is allowed (`--jobs`, else the processors). Each file
prints its console output and its failure, but no banner and no `--print` value, as GocciaRunner's workers do;
GocciaRunner also leaves the failure out.

`--audit-log` opens each engine's events with `capabilities.effective`. Then come the decisions of the Function
constructor, a ShadowRealm and a `node_modules` grant, each at the script's call site. An event that cannot
be written ends the run past every handler with `Fatal error: capability audit delivery failed: ...`.

### FFI

With the `ffi` capability (`--allow-ffi`, or a trusted config's `allow-ffi`), the engine installs the `FFI` global that
[FFI Built-ins](../built-ins-ffi.md) describes, through `Goccia.FFI`. The call plans, layouts, callback trampolines and
library guard are GocciaScript's own units; `Goccia.FFI` is their JS face. FFI objects are ordinary objects with
internal slots, so nothing is finalized by the collector: libraries, signatures and callback slots are released
when the engine is torn down, and a closed library is unloaded no earlier than that. An aggregate's fields are its
own accessor properties.

The engine's collector moves young objects, so a buffer's address is taken only after every argument conversion has run.
A call that can enter script through a callback runs a minor collection first, which moves the buffers it passes
into the old space, where nothing moves. `goccia --test` grants the permissions of the test file's `goccia.json`, as
`GocciaTestRunner -P` accepts them.

### fetch

`fetch` is `prelude/fetch.js`'s, which answers a `data:` URL itself ([data: URLs](../built-ins-fetch.md#data-urls)) and sends every other request over `Goccia.Fetch`: the URL's host is judged by the net capability before the call
returns, as [Fetch Runtime APIs](../built-ins-fetch.md) describes, and without an embedder's
[fetch transport](../embedding.md#fetch-transport) each request runs on a worker thread through the shared HTTP
client, which checks the capability again on every hop and against every resolved address. Those hop decisions are
audited when the request settles, at its `fetch()` call; a transport owns the checks of its own I/O, and only a
destination it refuses is audited, as a `net.fetch` deny
([ADR 0237](../adr/0237-webassembly-fetch-goes-through-a-host-device-file.md)). The event loop settles finished requests before anything else, after observing any signal
whose deadline passed, and while a request is in flight it waits for it before firing timers: the engine's timers do not
keep real time, so an `AbortSignal.timeout` timer would otherwise abort the request as soon as the loop went idle.
The wait wakes at a signal's deadline and at the run's timeout. A timer that is due while a request is in flight
fires after the request settles, but a request that a [host's function](../embedding.md#a-function-that-answers) answers delays none.

### Coverage

`--coverage` (and `--coverage-format`, `--coverage-output`) report through GocciaScript's tracker and writers
(`Goccia.Coverage`, `Goccia.Coverage.Report`), with Istanbul's definitions of a statement, a line, a branch and a
function ([docs/testing.md](../testing.md#coverage)). Under coverage the compiler registers each Istanbul site of a
covered source with the thread's tracker (by source name and location, so compiling a site again finds the same
index) and emits a counter at it: `opCovStmt` at a statement, `opCovBranch` at the start of a branch path and
`opCovFn` at the start of a function's body; every function compiles eagerly, so one never called still lists its
statements. The instructions do nothing in normal dispatch. The VM runs every instruction through a hook, in the
interpreter only (no fast loop, no compiled code), which counts each counter as it runs. Each file's thread keeps its
own tracker, merged into the run's by location when the file ends.

### Read capability

The read capability judges the run's module graph as GocciaScript's loader does ([ADR 0122](../adr/0122-unified-capability-model.md)): a deny wins; a literal import inside the project the host named (`ProjectRoot`, outside its `.goccia` cache) or inside the `node_modules` package a literal bare import resolved in (that package's own files' literal imports too) needs no grant; anything else, a computed
`import()` specifier included, needs a read grant. `Goccia.HostAPI` sets the resolver's probe guard, so every candidate
path is judged before the host is asked whether it exists, then judges the file the request resolved to. A refusal
throws `PermissionDenied` naming the specifier as written, with the host path and the grant in the host's
suggestion, and both kinds of decision are audited. The host's own loads (the command line's
manifests, globals and host environment), before a run, between two or as one starts, are not judged. What a config names is read as the script's: judged
against the directory of the config that names it, its JavaScript manifests and globals modules evaluated in a realm
of their own, and a globals module may export data only.

### Provider imports and install mode

A `github:` import-map entry resolves through the shared resolver's package store, as on the old engine
([ADR 0122](../adr/0122-unified-capability-model.md)). The runner grants it when an import scope covers the
repository (`github`, `github:<owner>` or `github:<owner>/<repo>`); a refusal throws `PermissionDenied` naming the
package, with the grants that would cover it or the deny that refused it. A package file reached through its
import-map entry, or imported by another file of the same package, is part of the module graph despite living in
`.goccia`. Each one is checked against its pin as it loads (`Goccia.Modules` `SetModuleContentCheck`), so the bytes
compiled are the bytes hashed. Sandbox mode refuses every provider package. Install mode (`--add`, `--remove`,
`--install`, `--update`) runs the old runner's installer (`Goccia.Packages.Install`) unchanged.

### Profiling

`--profile` reports through GocciaScript's profilers and writers (`Goccia.Profiler`, `Goccia.Profiler.Compile`,
`Goccia.Profiler.Report`). Profiled files run one at a time; each file's thread records into the main thread's
profilers (`Adopt`). Under the runtime profile (`Goccia.Profile`) every instruction runs through the interpreter's
counted loop, as under coverage: it counts each opcode (the engine's own names), each pair of consecutive ones, and for a
binary arithmetic or comparison instruction whether both operands are Numbers (the scalar fast path). A function
is timed from its frame's push to the push that reuses its slot or the next instruction in a frame below it, so an
unwinding throw needs no hook. A resumed generator or async function counts as a call; a call that only creates a
generator does not, and a module resumed after an await continues its one evaluation. Allocations are the objects
made, charged to the innermost profiled function. The host's code (the preludes) is not profiled: its time and
allocations are its caller's. An opcode or compile profile compiles the entry as if its completion value were
reported, so `--output` and `--print` do not change the code profiled.

The compile profile's parse side is the shared parser's. `Goccia.Compiler` reports each function's compile at the
position the parser recorded it at, and counts its own work under the old compiler's counter names, with
`moduleNameLookups` and `moduleNameProbes` added ([ADR 0279](../adr/0279-module-names-are-found-through-tables.md)), and the module-record and module-request counters that [Profiling](../profiling.md) describes ([ADR 0338](../adr/0338-a-programs-modules-and-requests-are-found-through-tables.md)):

| Counter | What the engine counts |
|---------|------------------------|
| `nodesCompiled` (and nodes by kind) | each statement and expression compiled |
| `constantEmitAttempts` | each expression's literal check |
| `constantEvaluationVisits` | each binary operator's right operand checked for an immediate |
| `expressionTypeVisits` | each expression's kind classification |
| `numberProofVisits` | each number immediate checked for a small integer |
| `localLookups`, `localLookupProbes` | scope lookups, and the bindings each examined (one once hashed) |
| `upvalueResolutions`, `upvalueListProbes` | each function an upvalue lookup climbs, and the names it scans (one bucket once hashed) |
| `localListScans` | the bindings each closed scope walks |
| `parameterNameProbes` | each parameter name's duplicate test and its record |
| `directEvalRecordProbes` | each entry of a direct eval's scope description |
| `moduleNameLookups`, `moduleNameProbes` | each search among a module's import names, export names or exported locals, and the names it compared (1 once the list is searched through a table, at 16 names or more). The searches made where code uses an imported name, or a name no scope declares, are in the record of the function that holds that code; the loader's searches (`ResolveExport`, `ExportedNames`) are in the totals only |
| `parameterInitializerVisits` | each parameter the closure check visits |
| `parameterInitializerSourceChecks` | each initializer or pattern checked for a closure |

The binding-name, type-argument and arrow probe counters are the shared parser's. A `Function` constructor's source is a unit
of its own, and its parameters and body are parsed on their own as units too, as GocciaScript validates them;
under the compile profile the engine parses them for that, ignoring the results.

### Sandbox mode

GocciaRunner's sandbox mode ([ADR 0068](../adr/0068-goccia-sandbox-runner.md),
[ADR 0122](../adr/0122-unified-capability-model.md)) runs through `TGocciaSandboxHost` (`Goccia.Sandbox.Host`), with the same
options, config section, copied inputs, diff and write-back as the old engine's (the shared `Goccia.Sandbox.*` and
`Sandbox*` units). A program runs in a fresh
engine that is given the sandbox context (`Goccia.Sandbox`): its modules and data files are read from the
virtual filesystem (`Goccia.Modules` `SetFileReadHook`), and `prelude/sandbox.js` installs the `fs`, `goccia` and
`goccia:search` modules over `Goccia.Sandbox`'s natives.

A nested run (`runScript`, or the shell's `goccia`) runs in an engine of its own on the same thread, inside the native's
call. It has its caller's capabilities, a part of the time, instructions and memory its caller has left
([ADR 0400](../adr/0400-the-time-and-instructions-of-nested-sandbox-runs-are-their-caller-s.md)), and under `--deterministic`
a random stream forked from its caller's. Its value comes back as text (`Goccia.ValueCopy`) for the caller's realm to
decode, and its error with the location only: no code frame, no host suggestions.

The child has its own heap: its collections free nothing of its caller's, which is collected only before the child would
be refused memory. When its event loop runs out of work while a `FinalizationRegistry` cell still waits on its target,
the engine collects once, so a caller's cleanup that came due during a nested run still runs.

### Module reload

A module record read from a regular file, source or data (JSON, text, bytes, TOML and the other formats), remembers when
the file was last modified (`Goccia.Modules`): the host's file system says so to the microsecond
(`TryHostFileModifiedTime`), or a sandbox's virtual one through `SetFileTimeHook`. A request that finds the record
settled and the file newer loads it again
([ADR 0139](../adr/0139-a-reload-links-into-the-cached-module-record.md)): a changed module gives a later `import()` its
new version, and an import that failed is retried. The old record is superseded rather than refilled, so what imported
it keeps its bindings; once no module that imported it is left and no `import()` of it is under way, its values go with
the last reference a script holds (`ReleaseReplaced`), also when it never linked or evaluated. Until the engine is
destroyed there stay its compiled code, the `import.meta` object when a function of it reads that, and its error when a
deferred namespace was made of it. Under `--deterministic` a sandbox stamps every file with the epoch, so nothing
reloads. A data file that did not load leaves no record: each import reads it again, whatever its time.

### GocciaTestRunner

`lwpt build testrunner` builds `build/GocciaTestRunner` from `source/app/GocciaTestRunner.dpr`: the old
runner's options, file discovery (a directory's `node_modules` is skipped), stdin and `--multifile`, the results
summary, the JSON envelope, exit codes, `--exit-on-first-failure` and coverage. Each file runs on a thread of its
own with an engine in test mode (`TestMode`, `prelude/testing.js`), its suites reported by `RunTestSuites`; at most
`--jobs` run at once, and their console output is printed only in a sequential run. What it shares with
GocciaRunner for one file's engine (the console capture, settings, the import grant) is in
`Goccia.CLI.FileEngine`.

Snapshots format values in `prelude/testing.js` with GocciaScript's port of Vitest's pretty-format, and match them
through `Goccia.HostAPI`'s snapshot natives over the
engine-independent `Goccia.Builtins.Testing.Snapshots` state and the runner's `Goccia.TestRunner.SnapshotHost`
(the `.snap` file, inline edits written back once every file has run, `-u`, CI detection). The file's `--timeout`
covers its suites (`TGocciaEngine.RunTests`); `--test-timeout` runs each test body, and the work it waits for, inside
a native (`callWithin`) under a deadline of its own, so a test that runs out fails with `TIMEOUT after Nms` and the
next one runs. The native runs that work in an event loop of its own, above whatever frames are live when it is
entered, so the testing library enters it as a job of the file's event loop: the native bound to its arguments, which
takes no frame (`underDeadline` in `prelude/testing.js`). With no frame of the library below it, a test, its
`beforeEach` hooks and the work they wait for can make as many nested calls as without the option, and a test's body
starts one job later, after the jobs queued before it; `scripts/test-cli-apps.ts` compares the counts. The native
hands its result to the library's callback before it returns, so a timeout is the test's first failure, ahead of the
jobs the ended body left. The jobs queued when the native returns then run before the library goes on to the test's
`afterEach` hooks, a handler on the promise of the async function the deadline ended among them; a job those jobs queue
is behind the library, and the first hook starts before it
([ADR 0286](../adr/0286-a-test-under-a-deadline-is-entered-as-a-job-of-the-file-s-event-loop.md)). However the body
ends, the native ends that deadline with its timer, so that a fire of the test's deadline never reaches the next test,
a fire of the file's deadline is not lost, and a memory refusal that still waits is kept:
[ADR 0285](../adr/0285-a-test-s-deadline-ends-by-stopping-its-timer-before-its-abort-is-cleared.md) has the protocol,
and `scripts/engine/test-deadline-end-test.pas` checks it. A timeout's message names the length of the deadline in force
(`Execution timed out after Nms`), so when a test's deadline ends, the file's limit is named again, not what is left of
it: a run the file's deadline ends reports the file's limit (`TimeoutMs`, the runner's `--timeout`) whatever deadlines
its tests and describe callbacks ran under, and `scripts/engine/timeout-message-test.pas` checks it.
Host work is attributed as the old library does: a rejection or a throwing job a describe body, hook or test left fails
that unit (`Goccia.Promise` rejection marks, recorded job errors), and so does a timer it started that throws. A failed
hook gives up the timers and jobs it left, and work left after the last suite still runs: an exception it throws or a
rejection it leaves fails the file. `--describe-timeout` bounds each describe callback through the same native, called
as the suites are collected once the file's code has run ([ADR 0392](../adr/0392-describe-callbacks-run-after-the-file-and-an-async-one-is-awaited.md)). The console report's
per-test lines (`❌`, `⏸️`, `📝`) and each failure's wording follow the old library; a test function's frames count from its own
frame for `--max-stack` (`Goccia.VM` `CallRebased`), and a test's `import()` resolves through its file's resolver.
Globals and virtual modules apply as in GocciaRunner (`Goccia.CLI.FileEngine`). Not yet supported: `.gbc` test files.

### Heap snapshots

`Goccia.HeapSnapshot` writes what a value reaches so that a fresh engine of the same build, set up the same way,
restores it ([Heap Snapshots](../heap-snapshots.md), [ADR 0148](../adr/0148-heap-snapshots-at-idle-points.md)).
The writer copies cells as they are: strings, BigInts, symbols (a registered one by its key), value arrays, closed
bindings, accessors, and objects with their kind, flags, prototype, keys, elements and `Aux` values. What an object
holds outside the heap is named instead: a closure's code by the entry or module record it was compiled from and
its path of child templates there (the restoring engine compiles that source and the lazy functions on the path),
a built-in by its path from `globalThis`. Built-ins are named before the entry's code runs; each is written with a
fingerprint of its state (kind, extensibility, prototype, keys, values, the elements present), and a restore
refuses one whose fingerprint differs: the run changed it. An object kind whose state lives elsewhere (Map and Set
tables, buffers, promises, proxies, generators, module namespaces, iterators) and a private name refuse the
snapshot, named after GocciaScript's classes (`no snapshot codec for TGocciaMapValue`). Module records are not
written: the closures carry the module bindings they use, so a restored engine that imports a module evaluates it
again. A module root carries a hash of its source, and a restore refuses a module whose file now holds other code.
The reader checks what it reads, so a damaged or hostile file is refused rather than restored: a raw value must be
one the engine makes (an Int32, one of the five special constants, a Number with only the canonical NaN), and the
prototype chains among the restored objects must end, as `OrdinarySetPrototypeOf` keeps them.

`GocciaTestRunner --heap-snapshots` round-trips each distinct object `expect()` was given. After the file's tests,
`TGocciaEngine.HeapSnapshotObserved` writes each one and describes it through the object model (own keys,
descriptors, prototypes, extensibility; built-ins by name). Once the file's engine is gone, each written object is
restored in a fresh engine on the same thread, set up as the file's was (`TGocciaEngine.HeapSnapshotVerify`), written
again and described again: different bytes or a different description fail the file. The report on stderr is GocciaTestRunner's
(`Heap snapshots: observations=N objects=N passed=N refused=N failed=N`, then each refusal reason with its count).
Over `tests/` no round trip fails. Not yet supported: module records restored whole
([ADR 0150](../adr/0150-heap-snapshots-restore-module-records-whole.md)), the codecs that refuse today, the
embedder's session and restore API and the pause checkpoint.

### GocciaREPL

`lwpt build repl` builds `build/GocciaREPL` from `source/app/GocciaREPL.dpr`: one engine for the session
on a thread of its own (on macOS the main thread), each input run on it as a Script (`TGocciaEngine.Run` again), so
declarations and imports stay for the next input. Values print by the old REPL's rules (`host.js` `replFormat`, the `grfREPL` result form); each
run's Script imports are a module of their own, and a rejection an input leaves goes with it.

### GocciaBenchmarkRunner

`lwpt build benchmarkrunner` builds `build/GocciaBenchmarkRunner` from `source/app/GocciaBenchmarkRunner.dpr`:
the old runner's options, file discovery (a `helpers/` folder is skipped), stdin and `--multifile`, `--jobs`, the
console, text, CSV and JSON reports (`Goccia.Benchmark.Reporter`, shared with the old runner), exit codes and the
profiles (`--profile`, `--profile-deterministic`). Each file runs on a thread of its own with an engine in benchmark
mode (`BenchMode`): the file's limits stay armed while `TGocciaEngine.RunBenchmarks` measures what it registered, and one it spends is the file's error by its own text, in the report, on stderr and as its JSON error's `type`.
`goccia:microbench` (`bench`, `group`, `run`, `summary`, `boxplot`) is `prelude/microbench.js`, which measures with
a warm-up, calibration, rounds, an interquartile outlier filter and percentiles, the `GOCCIA_BENCH_*` settings, a
body's promise or thenable awaited, a generator function's code before its first `yield` as setup and after it as
teardown, and the body's error kept when the teardown throws too. Its clock is a native in nanoseconds, and the
engine's nursery collects as the body allocates. A benchmark's error reads as an uncaught error does in GocciaRunner, with its
location and suggestion. Not yet supported: `.gbc` benchmark files.

### Bytecode files

The engine has its own `.gbc` format (`Goccia.Artifact`), read as untrusted input
([Bytecode VM, Binary Format](../bytecode-vm.md#binary-format)). Regenerate older `.gbc` files with this build.
The artifact carries the compile profile, source path and module link information, and every function is compiled eagerly. Constants carry explicit kinds, so a file cannot forge a pointer. The
reader bounds every length and count (64 MiB, 256 nested functions). The verifier (`Goccia.ArtifactVerify.inc`)
checks every operand of every instruction, the jump targets, a terminator at the end, the exception handler
depth at each instruction, the prologue and direct eval descriptions. It refuses instructions the compiler never
emits and an inline cache two instructions share, but for the compiler's two pairs, and makes every suspension keep
all its registers. It refuses a module record whose parts disagree ([Validation](../bytecode-loading.md#validation)). What the code cannot show, a register holding the
array, object, closure, private name or module cell table an instruction trusts it to hold, is checked at run
time in code read from a file (`TFuncTemplate.Loaded`), an import's read also that its entry is a cell or holds
none yet. A module's cell table is an object of its own kind (`okModCells`), so a file whose code copies it into a
register JavaScript reads hands over only an empty object with no prototype, no properties and no path to a cell:
`Execute` checks it, FastLoop and the baseline JIT hand
those instructions to `Execute`, and the optimizing tier leaves a template that holds one alone. An async function's
promise register is checked each time the function resumes, and a function whose promise is gone is not resumed. A class field's definition
(`opDefField`) is checked in every tier instead: FastLoop and the baseline
JIT test that the receiver is an object inline (the JIT's slow path in `JH_DefField`), and the optimizing tier's
receiver guard deoptimizes, so field initializers keep the fast tiers and the inliner. An enum member's definition
(`opDefEnumMember`) is checked wherever it runs: inline in FastLoop and in `JH_DefField`, which is the baseline JIT's
code for it; the optimizing tier does not take the instruction. In a template read from a file it is always the
uncached define (FastLoop hands it to `Execute`), which neither takes nor fills the inline cache, so a function with
the cached shape in the register changes no member's attributes. The compiler's own code keeps its fast paths.
`GOCCIA_ARTIFACT_SCRAMBLE=<seed>` (tests only) rewrites register operands after reading, so code that passes the
verifier puts the wrong kinds in registers. `scripts/engine/artifact-tamper-tests.py` points a field definition's
and an enum member definition's receiver at a value that turns from an object into a number once the code is hot in each tier, and expects the
TypeError. It also points an enum member's receiver at ordinary objects with a function's shape and then at a
function, points instructions at others' inline caches and module record entries at requests the record lacks, both of which the verifier must refuse, and runs the compiler's pairs.

Code for a file names no global lexical binding by its index in the compiling engine's table: another engine
numbers them differently, so such a binding is found by name at run time. `Goccia.Modules` loads a `.gbc` file as
the module record of its logical address: the file's name with the recorded source extension. An import of
the source and an import of the file then share one record. A file with another profile, or with a goal
other than an explicit `--source-type`, is refused before anything in it runs, never replaced by the source.
A source phase import takes no companion.

`GOCCIA_ARTIFACT_ROUNDTRIP=1` writes, reads and verifies every compiled Script and module before it runs;
`scripts/engine/artifact-roundtrip-tests.py` runs `tests/` through GocciaTestRunner with and without it and reports
any file whose plain run passed and whose round trip differs or is refused as `BAD`, and any file whose plain run did
not pass as `FAIL`. A test that a dropped value is reclaimed while its frame is suspended
(`*-released.js`, `releases-dead-registers`) may pass fewer of its tests after the round trip: compiled source
keeps only the registers live across a `yield` or `await`, and a file's suspensions keep them all.

### GocciaBundler

`lwpt build bundler` builds `build/GocciaBundler` from `source/app/GocciaBundler.dpr`: the old Bundler's
options, configs, output plan and collision checks, stdin, `--multifile`, `--jobs` and `--source-map` (the JSX
transform's map). Each file compiles on a thread of its own with a fresh engine (`TGocciaEngine.CompileArtifact`),
under its file settings. GocciaRunner runs a `.gbc` entry (`TGocciaEngine.RunArtifact`) and, with
`--prefer-bytecode` or the config key, takes a `.gbc` companion for an import in host and sandbox mode, held to
the source's package policy (a CommonJS file's companion is refused). `scripts/test-cli-aot.ts` and the Bundler
sections of `scripts/test-cli-apps.ts` pass against the runner and bundler.

### GocciaTest262Runner

`lwpt build test262runner` builds `build/GocciaTest262Runner` from `source/app/GocciaTest262Runner.dpr`:
the old runner's options, discovery, sharding, run modes, JSON report and per-test profiles (`--profile-dir`), on
the engine's test262 host (`Goccia.Test262`, which `goccia --test262` also runs). `$262.js`, the host object, is compiled in
(`source/engine/prelude/test262host.js`), so the runner works from any directory. Each run is a worker process with a fresh engine (forked on POSIX, the
runner started again with `--worker` on Windows or with `--isolation=process`), killed at `--timeout` (the engine's
test262 host has no cooperative timeout) and graded as `scripts/engine/run262.py` grades it; `--max-memory` is the
child's heap limit. Its statuses match `run262.py`'s for every run of the same suite checkout in the same zone: the
runner applies its corrections to the checkout and runs in UTC, where `run262.py` takes the checkout as it is and
`GOCCIA_TEST262_TZ` ([What a run pins](../test262.md#what-a-run-pins)). `--eval-host` runs stdin after
`$262.js`, so a probe reaches the hooks as `$262`; the old runner's probes read its own `Goccia.test262` object,
which the engine does not have (the `--eval-host` sections of `scripts/test-cli-apps.ts`).

### GocciaScriptLoaderBare

`lwpt build loaderbare` builds `build/GocciaScriptLoaderBare` from `source/app/GocciaScriptLoaderBare.dpr`:
the old loader's command line (compatibility flags, `--source-type`, `--source-name`, `--print`, the limits and
`--profile`) over an engine with `TGocciaEngine.Bare` set. Its global object is the old loader's: the core built-ins,
`DOMException`, `atob`, `btoa`, `PermissionDenied`, `print` and `Goccia` (without `semver`), and no `console`,
`performance`, timers, web APIs or `goccia:` modules. It has no module content provider: an import resolves as
GocciaScript's default resolver resolves it and, once it finds its file, fails with `Error: Cannot load module: no
module content provider is configured` (`code` `ERR_MODULE_LOADING_UNSUPPORTED`). Without `--max-stack` the frame
bound is the engine's own, not the old loader's 10,000, since a bound keeps the optimizing tier off. Against it, the Bare Loader sections
of `scripts/test-cli-apps.ts`, `test-cli.ts`, `test-cli-permissions.ts` and `test-cli-intl-taint.ts` pass.

### GocciaFuzzHarness

`lwpt build fuzzharness` builds `build/GocciaFuzzHarness` from `source/app/GocciaFuzzHarness.dpr`, the old
harness's contract: exit 0 for every outcome the engine models (completed, script-throw, parse-error,
timeout, instruction-limit, memory-limit, module-denied, input-rejected, snapshot-refused) and exit 1 with a
backtrace for anything else. Each input runs twice, on a fresh engine with the fuzz profile (the compatibility
flags on). `[bytecode]` runs in the interpreter (`JitInterpretThread`) under a 1 s timeout, 5,000,000 instructions, 256
frames and a 256 MB heap. `[jit]` runs with only the heap limit, so the JIT compiles hot code (`GOCCIA_JIT_HOT`
lowers its threshold), and a watchdog thread ends the process with exit 0 after 1 s, since that run arms no
deadline. Module loading is denied by a resolver that refuses every specifier and a file-read hook that refuses
every read, so neither a static nor a dynamic import reaches the host filesystem. Inputs over 1 MB are rejected
before they are read, from a file or from stdin (`-`).

`--heap-snapshot FILE` restores FILE as a heap snapshot and exercises what it holds: calls each function three
ways, walks descriptors and prototypes, and stringifies the root. `--write-heap-snapshot-seeds DIR` writes the
eight seeds (primitives, sparse arrays, shared and cyclic graphs, symbols and built-ins, descriptors and
integrity levels, closures, accessors and bound functions, errors and wrappers). Seeds belong to the build that
wrote them: a built-in's fingerprint holds its native code's address, so another build refuses them. The CLI
sections of `scripts/test-cli-apps.ts` for the fuzz harness pass against it.

`--grammar FILE` reads FILE's bytes as the choices of a program generator (`source/app/Goccia.Fuzz.Generator.pas`):
each byte picks the next statement, expression or binding, so every input is a program that parses, and a mutated
input is a program mutated at the level of its syntax. When the bytes run out every further choice is the first,
which is always the smallest (a block ends, an expression is a literal), so a zero byte removes or simplifies what
it chose. The programs read no clock or random numbers, every loop runs a constant number of times, and each
function is called hot (up to 2,500 times, past the optimizing tier's threshold) with arguments whose types can
change late in the loop. Bindings carry the type their value was made with, so expressions use them as numbers,
strings, arrays, objects, BigInts, functions or class instances; a wrong guess is a TypeError the program catches.
Each program prints its results through a renderer of its own rather than the console's formatting, and the harness
compares the `[bytecode]` run's lines with the `[jit]` run's: when both end as the program does (completed, or an
uncaught throw) and neither reached the frame limit, which differs between the runs by design, a difference in a
line or in how they ended exits 1. `--print-program` prints the program instead of running it.
`scripts/engine/grammar-fuzz.py HARNESS CASES` runs a campaign of random inputs without AFL, reports how the runs ended,
and keeps each finding's input, program and report after reducing the input by truncating it and zeroing runs of
bytes.

## Gate

Every change is gated on test262 with no newly failing (id, mode) pair, the 18 Web Tooling digests, and,
for anything near allocation or rooting, a GC stress run:

```sh
GOCCIA_TEST262=/path/to/test262 GOCCIA_WT_DIR=/path/to/wt-verify sh scripts/engine/gate.sh NEW BASE
GOCCIA_WT_DIR=... GOCCIA_JS_DIR=/path/to/jetstream scripts/engine/gcstress.sh
GOCCIA_QJS=/path/to/qjs GOCCIA_WT_DIR=... GOCCIA_JS_DIR=... scripts/engine/wallclock.sh build/engine/goccia [other-goccia]
```

`gate.sh` writes `build/engine/gate/NEW.json` and compares it with `BASE.json`, failing on a runner error, a 0-test
run, any `WRAPPER_INFRA` result in `NEW` or `BASE`, a pair that passed in `BASE` and now fails or did not run, or a Web Tooling bundle that fails, is missing or whose digest `digests.txt` does not expect (and noting
on stderr when `GOCCIA_WT_DIR` is unset and digests are skipped); `run262.py` caps each host process's address space
where `RLIMIT_AS` can be lowered and notes on stderr when a platform such as macOS refuses it and runs without that cap.
`gcstress.sh` runs every bundle with a 256 KB nursery and `--gc-verify`, the scripts in `scripts/engine/regress` (a first line
`// goccia-flags: ...` adds flags), and `scripts/engine/gcstress-tests.py`, which runs every file under `tests/` plainly and under stress;
it exits 0 only when every part ran and passed (the AWFY bundles only when given), 1 for a finding and 2 for an incomplete pass, such as one without the bundles.
[GC Stress and Verification](../garbage-collector.md#gc-stress-and-verification) says what its lines and exit statuses mean.
`scripts/engine/artifact-roundtrip-tests.py` and `scripts/engine/artifact-tamper-tests.py` (see
[Bytecode files](#bytecode-files)) run with the gate. The digest bundles print `DIGEST n:hash` of each workload's result; `scripts/engine/digests.txt`
holds the expected lines.

`.github/workflows/engine.yml` runs part of this in CI on pull requests, each job when the pull request changes a file it reads
([which jobs a pull request runs](../build-system.md#which-jobs-a-pull-request-runs)), and in full on pushes to `main` and `feat/g2-**` that change [more than pages or documentation](../build-system.md#which-merges-start-ci-and-engine),
with the FPC build `toolchain.lock` pins, as the rest of CI. Its tests, except test262, stand in `scripts/engine/ci` ([Adding an engine test](../contributing/workflow.md#adding-an-engine-test)). On Linux x86-64 three jobs build what they run: GocciaTestRunner over
`tests/` with `--heap-snapshots` and again with the JIT, as a program and as a
shared library loaded with `dlopen`, and the bytecode-file round trip over `tests/`, GocciaTest262Runner over the pinned test262 twice on two runners side by side (the JIT at its default threshold, and at `GOCCIA_JIT_HOT=1`, where every run compiles what it calls), and the limits test, the HTML-like comments test, the early-errors test, the command-line options test, the `run262.py` gate test, the
tampered bytecode-file test and a 1,000-case grammar fuzz campaign. `platform-build` builds GocciaTestRunner for
macOS and Linux on aarch64, x86-64 macOS and the two Windows targets, and `platform-test` runs `tests/` on each target's own runner;
on `x86_64-darwin` both switch Spotlight indexing off right after their checkout ([Build system](../build-system.md#ciyml--push-to-main--tags)).
On both macOS targets `platform-build` also runs `scripts/engine/limit-timer-on-time-test.pas` and
`scripts/engine/test-deadline-end-test.pas` against the units it built ([Execution limits](#execution-limits)).
For Linux on aarch64 and the two Windows targets it builds `scripts/engine/limit-timer-kept-test.pas`, which `platform-test` runs.
For i386-win32 it also builds the engine and runs the `scripts/engine/regress/` scripts that `platform-test.sh` lists with a 16 KB
nursery and `--gc-verify`, and `realm-setup-moves.js` again with a 4 KB nursery, which collects at calls in a realm's setup
that a 16 KB one passes over ([#2662](https://github.com/frostney/GocciaScript/issues/2662)), since i386 orders a call's
arguments differently and the scheduled GC-stress workflow runs on Linux x86-64 only. Any
failing test or test262 run fails its job. Push runs share a cancelling concurrency group by ref, and pull-request
runs share one by PR number; a dispatched run (`gh workflow run engine.yml --ref <branch>`) has a group of its own, so
no later run cancels it through concurrency. The digests, GC stress
and the benchmarks stay with the local gate, which needs the bundles under `GOCCIA_WT_DIR` and `GOCCIA_JS_DIR`.

## Changes to Goccia's front end

The engine parses with `source/units`. Building the engine changed it in three ways, each checked against Goccia's tests and
its Pascal unit tests:

- Speed. Parsing and compiling the typescript bundle took about half the instructions afterwards (6.5 G to
  3.1 G, measured in the spike), with identical bytecode on all 18 Web Tooling bundles:
  - a source span holds a plain reference to the source's coordinates instead of a reference-counted
    interface, so copying a span into a token or node no longer initializes, finalizes and counts a
    reference; the AST arena keeps the coordinates alive for as long as the tree
    (`TGocciaASTArena.KeepCoordinates`);
  - line and column are computed from offsets when read, not stored per node;
  - a function's source text is a range of the parse's source, copied only when read;
  - tokens are records in chunks owned by a `TGocciaTokenList`, and punctuators share one lexeme string per
    token type;
  - source lines are split only when an error is raised, and the lexer reads the clock only when asked to;
  - error messages and suggestions are constants rather than `resourcestring`, which FPC converts and
    allocates at every call;
  - `Goccia.ClassMask` replaces chains of `is` tests with one cached bit mask per class.
- `Goccia.Lexer`: `#` must be followed directly by an identifier name (`# x` is a SyntaxError).

Goccia's RegExp compiler rejects a repetition count too large to copy as `ERegExpQuantifierLimit`, an implementation
limit told apart by that class, not an early error: such a literal throws when it is evaluated, not when the script is
parsed. `scripts/engine/lazy-early-errors-test.sh` checks early errors in functions that are never called.

## Working rules

- A `TValue` held in a Pascal local is stale after any allocation: root it (`PushRoot` / `RootAt`) or re-read
  it from a rooted place. `gcstress.sh` finds the misses.
- Keep strings, dynamic arrays and other managed temporaries out of hot functions and out of `Execute`:
  FPC gives such a function an exception frame and initialize / finalize calls on every call. Put the cold
  path in a `noinline` helper, and check hot functions' disassembly for `fpc_pushexceptaddr`.
- Do not mark a nested routine `inline` when it reads its parent's parameters: FPC 3.3.1 on aarch64 inlines it
  with the parent's sp as its frame, while parameters past the eighth argument slot sit above the parent's frame
  pointer, so the inlined code reads other slots (x86-64 is unaffected). Pass what it needs to a top-level `inline`
  routine instead (`DecodePut` in `Goccia.HostAPI`).
- FPC builds before 3.3.1+17 could keep a threadvar's or global's address in one callee-saved register on
  aarch64-darwin and reuse that register while a loop could still read through it. In `FastLoop`,
  `Fr := FrameAt(FrameTop - 1)` after the `XSuperReturn` call took the register that held `InjectThrow`'s address, and
  the next `InjectThrow := True` stored through the frame index
  ([#2715](https://github.com/frostney/GocciaScript/issues/2715),
  [frostney/fpc-toolchain#57](https://github.com/frostney/fpc-toolchain/issues/57), fixed). `XSuperReturn` returns the
  frame instead. The fault had this form: an access violation at a `strb` or `str` through a register that holds a
  small integer, on a line that only sets a threadvar. The CLI section "throws after super() in a lone process do not
  fault" of `scripts/test-cli-apps.ts` runs the programs that faulted; it guards this one place, and only where the
  `cli` job runs on macOS arm64, which is the CI workflow on `main` and not the pull request workflow.
- The engine's Pascal is outside `lwpt format` (`exclude` in `lwpt.toml`'s `[format]`), and the pre-commit format hook skips `source/engine` and the engine's test programs in
  `scripts/engine`: the formatter's parameter renaming does not follow the engine's nested routines and `with` blocks.
- Write a built-in in a prelude when its spec steps are what matter and its speed does not; keep a native fast
  path, guarded on the objects involved being unmodified, where it does.
