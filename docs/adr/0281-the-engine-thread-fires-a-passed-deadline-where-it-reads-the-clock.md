# A compile stops at its deadline by the clock, without waiting for the timer thread

**Date:** 2026-12-19
**Area:** `engine`, `embedding`, `cli`
**Supersedes in part:** [ADR 0277](0277-a-runs-deadline-covers-its-compile.md)'s "reads the clock only once something
has set it" (of `CompileStopDue`) and its "The timer thread's latency is about 10 ms"; ADR 0277's other decisions
stand.
**Related:** [ADR 0207](0207-a-runs-limits-live-in-the-engine.md), [#3018](https://github.com/frostney/GocciaScript/issues/3018),
[Embedding: Timeout](../embedding.md#timeout), [Engine: Execution limits](../engine/README.md#execution-limits)

## Context

A run under a deadline has a timer thread (`TLimitTimer` in `Goccia.VM`). It sleeps in a timed wait until the
deadline, then sets the engine thread's `Interrupt` and drops its frame bound to 0. Since
[ADR 0277](0277-a-runs-deadline-covers-its-compile.md) a compile looks at its run's limits every 1,024 steps
(`CheckCompileLimits`), but that look read only `Interrupt`. A compile past its deadline therefore stopped when the
timer thread woke, not when the deadline passed.

macOS delays a thread's timed wait on purpose. The kernel gives the wait a leeway that depends on the waiting
thread's latency tier (`timer_call_slop` in XNU's `osfmk/kern/timer_call.c`, read at `xnu-12377.1.9`): the interval
shifted by the tier's scale and capped at 1 ms, 5 ms, 20 ms or 75 ms, and at 100 ms for a background process.

The check that a long token stops at `--timeout` failed on `main` for that reason: on GitHub's hosted Intel macOS
runner a string token of 16 million characters ended 169 to 175 ms past limits of 184 to 211 ms in three attempts,
where the check allows 91 to 105 ms ([#3018](https://github.com/frostney/GocciaScript/issues/3018)). A build with
trace marks in the engine then ran on both hosted macOS runner types, with files of one long token or JSX text under
limits of 25%, 50% and 75% of each file's own compile time:

| Where | Runs | Timer thread woke past the deadline: median | 90th percentile | Largest |
|---|---|---|---|---|
| Intel runner (`macos-15-intel`, 4 CPUs) | 149 | 58 ms | 137 ms | 150 ms |
| Apple silicon runner (`macos-latest`, 3 CPUs) | 150 | 42 ms | 75 ms | 139 ms |
| A desktop Mac (Apple silicon), from a terminal | 3 | 4 ms | | 5 ms |
| The same Mac under `taskpolicy -b` | 3 | 96 ms | | 99 ms |

In the median run on either runner the engine thread raised the stop 0.0 ms after the timer thread woke: the wait
for that thread was the lateness. The other thing that could delay a stop, a stretch of the compile that takes no
look, added at most 32 ms for the failing file at its limit. The 5 ms cap matches the desktop figures and the 100 ms
cap the background ones. On the Apple silicon runner the figures bunch just below the 75 ms cap, but 5 of its 150
runs woke more than 100 ms late, and 42 of the Intel runner's 149 did, up to twice the 75 ms window. Why a wake-up on
the hosted runners exceeds the kernel's caps is not established. Linux and Windows were not measured.

## Decision

- **The compile's look reads the clock.** `CompileStopDue`, which every look of a compile reaches through
  `CompileLimitHook`, first fires a deadline that has passed by the clock (`FireLimitTimerIfDue`): it sets `Interrupt`
  and drops the frame bound, in the timer thread's order, on the engine's own thread. The stop then goes on as ADR
  0277 describes. This is the routine a host without threads already used for its deadline (`PollLimitTimer`), now
  shared with the hosts that have a timer thread.
- **One record of what fired.** The engine thread records the deadline it fired in the timer's `Fired`, as the timer
  thread does. A timer thread that wakes later finds the deadline fired and waits for the next one, so it does not
  fire the same deadline into what runs next. Every path that clears a timeout's abort after such a stop joins the
  timer thread first (`LimitsDropTimer` in `deadline.callWithin`, `LimitsDisarm` at the end of a run).
- **A run without a deadline reads no clock.** With no timer armed the look returns before the clock read, as before.
- **Running code is unchanged.** A back edge and a call still read only `Interrupt` and the frame bound, so running
  code under a deadline still stops when the timer thread wakes.
  [#3018](https://github.com/frostney/GocciaScript/issues/3018) keeps that part open.
- **A switch for tests.** `GOCCIA_LIMIT_TIMER_LAG_MS=<ms>` (tests only) holds every timer thread back that long past
  its deadline, a day at most, as a system that delays the wait does. A test can then tell a stop the engine thread
  makes by the clock from one that waits for the timer thread, on every platform and however busy the machine is. A
  host without threads has no timer thread and does not read it.

## Consequences

- A compile past its deadline stops at its next look, whenever the timer thread wakes. On the desktop Mac the
  16-million-character string under `--timeout=80ms` ended 6 to 19 ms past the limit before the change and 2 to 4 ms
  after; under `taskpolicy -b`, 72 to 107 ms before and 6 to 8 ms after (five runs each).
- With the timer thread held back ten minutes, a string token, JSX text and statements compiled many times each
  stopped 2 to 3 ms past limits of a third of their compile time. A build without the clock read ran each file to its
  end and exited 0. `scripts/test-cli-apps.ts` holds the three cases that way.
- The cost is one clock read per look of a compile that has a deadline. Timed in 15 alternating pairs of runs under
  `--timeout=600s`, it was not visible beside the spread from run to run: 200,000 statements took 401.9 ms before and
  401.0 ms after in the median run, a block comment of 48 MB 277.1 and 284.4 ms (the fastest runs 268.7 and 265.2 ms),
  and a string of 16 MB 163.5 and 165.7 ms (the fastest 158.7 and 157.4 ms).
- The spans of a compile that look at nothing, which
  [ADR 0277](0277-a-runs-deadline-covers-its-compile.md#consequences) lists, are as long as before: a deadline that
  passes inside one is seen at the first look after it. On the Intel runner the 16-million-character string showed one
  late in its compile, 75 and 87 ms in two runs without a limit (about 20 ms on the Apple silicon runner), and the
  engine thread raised a stop up to 96 ms after the timer thread woke.
- Running code under a deadline is still as late as the timer thread: on the Intel runner a loop under
  `--timeout=100ms` ran for 125 to 249 ms in nine runs.
- The measurement on the hosted runners predates the change. Whether the compile's stops there now come within a few
  milliseconds of the limit is for the pull request's own run on those runners to show.
