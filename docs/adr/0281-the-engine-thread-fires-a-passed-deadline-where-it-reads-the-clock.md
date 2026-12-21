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
shifted by the tier's scale and capped at 1 ms, 5 ms, 20 ms or 75 ms in the first four tiers (the last two are
capped at 1 ms on Apple silicon and at 10 s on Intel), and at 100 ms for a background process. The kernel then
scales the leeway by the user idle level (`machdep.user_idle_level`, 0 to 128, set from user space): it adds that
many 128ths of the leeway, so at 128 the leeway is doubled, and with it each cap.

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
runs woke more than 100 ms late, and 42 of the Intel runner's 149 did, up to twice the 75 ms cap.

A probe on the hosted runners then timed plain waits of 60 and 200 ms (a condition variable with a deadline,
`nanosleep`, `mach_wait_until` and a kqueue timer) at the user idle level the job found and at the level the probe
then set. Where the level read 128, waits woke more than 100 ms late on both runner types; where it read 0 at the
start and the end of the set, none did:

| Where | User idle level | Waits | Woke past the deadline: median | 90th percentile | Largest | Later than 100 ms |
|---|---|---|---|---|---|---|
| Apple silicon runner | 0, as the job found it | 360 | 59 ms | 74 ms | 98 ms | 0 |
| Apple silicon runner | 128, set by the probe | 360 | 102 ms | 147 ms | 160 ms | 185 |
| Intel runner | 128, as the job found it | 360 | 43 ms | 130 ms | 147 ms | 78 |
| Intel runner | 0, set by the probe | 360 | 32 ms | 65 ms | 77 ms | 0 |

The leeway as read above does not account for every late wake-up: at level 0 the latest wait on the Apple silicon
runner woke 98 ms late, past the 75 ms cap, and at level 128 the latest woke 160 ms late, past twice that cap. The
probe read the level only at the start and the end of each set of waits, and the level is the system's to move: on
the Apple silicon runner it read 128 again 81 seconds after the probe had set it back to 0, and the waits just
before that reading returned up to 155 ms late. Which level the runs of the first table met was not recorded.

A wait the kernel exempts from the leeway was on time at either level: a kqueue timer marked critical
(`NOTE_CRITICAL`) woke at most 13 ms late in 240 waits on the two runners, and a median 0.5 ms or less in each set
of 40. Linux and Windows were not measured.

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
  [#3018](https://github.com/frostney/GocciaScript/issues/3018) keeps that part open. A compile that running code
  starts (the `Function` constructor, a dynamic `import()`) takes the compile's looks and stops by the clock.
- **A setting for tests that nothing outside a host's code reaches.** `LimitTimerHoldBackMs` (`Goccia.VM`) holds
  every timer thread back that many milliseconds past its deadline, as a system that delays the wait does. A test
  can then tell a stop the engine thread makes by the clock from one that waits for the timer thread, on every
  platform and however busy the machine is. A host sets it in its own code before any engine starts. No program
  takes it from its command line or the process environment: a value set ambiently would hold running code past the
  deadline that `--timeout` and `TimeoutMs` give, which is why the trust store has no environment variable either
  ([Permissions](../permissions.md#trusting-listing-and-removing)). A host without threads has no timer thread and
  ignores it.

## Consequences

- A compile past its deadline stops at its next look, whenever the timer thread wakes. On the desktop Mac the
  16-million-character string under `--timeout=80ms` ended 6 to 19 ms past the limit before the change and 2 to 4 ms
  after; under `taskpolicy -b`, 72 to 107 ms before and 6 to 8 ms after (five runs each).
- `scripts/engine/compile-deadline-clock-test.pas` holds the timer thread back ten minutes and runs a string token
  of 16 million characters, statements compiled many times and a `Function` constructor call, each under a deadline
  a quarter into its own time. Each must end as a timeout before half of the remaining time has passed (three
  attempts), the engine's next run under a new deadline must end normally, and the source must then stop again.
  Under a deadline for each test (the test runner's `--test-timeout`), a test whose compile passes it must fail as a
  timeout and the next test pass, with a deadline on the file and without one (three attempts as well). An engine
  built without the clock read runs every source to its end and fails each of the five cases. Measured apart from that test, on the desktop Mac
  the runner stopped the string token, JSX text and statements 2 to 3 ms past limits of a third of their compile
  time.
- The cost is one clock read per look of a compile that has a deadline. Timed in 15 alternating pairs of runs under
  `--timeout=600s`, it was not visible beside the spread from run to run: 200,000 statements took 401.9 ms before and
  401.0 ms after in the median run, a block comment of 48 MB 277.1 and 284.4 ms (the fastest runs 268.7 and 265.2 ms),
  and a string of 16 MB 163.5 and 165.7 ms (the fastest 158.7 and 157.4 ms).
- The spans of a compile that look at nothing, which
  [ADR 0277](0277-a-runs-deadline-covers-its-compile.md#consequences) lists, are as long as before: a deadline that
  passes inside one is seen at the first look after it. On the Intel runner the 16-million-character string showed a
  span with no look late in its compile: 75 and 87 ms in two runs without a limit, and 528 ms in a third that took
  twice as long overall (about 20 ms on the Apple silicon runner). There the engine thread raised a stop up to 96 ms
  after the timer thread woke.
- Running code under a deadline is still as late as the timer thread, except at a compile it starts: on the Intel
  runner a loop under `--timeout=100ms` ran for 125 to 249 ms in nine runs.
- On the hosted runners the change was measured against itself: one build with a switch that turns the clock read
  off ran six files of one long token or JSX text turn about, 162 runs each way on each runner type, under limits of
  25%, 50% and 75% of each file's compile time. The whole run's time past its limit includes the process's start and
  end (a median 17 ms on the Intel runner and 6 ms on the Apple silicon one):

  | Where | Clock read | Ended as a timeout | Past the limit: median | 90th percentile | Largest |
  |---|---|---|---|---|---|
  | Intel runner | off | 144 of 162 | 92 ms | 162 ms | 205 ms |
  | Intel runner | on | 161 of 162 | 17 ms | 29 ms | 135 ms |
  | Apple silicon runner | off | 137 of 162 | 100 ms | 151 ms | 166 ms |
  | Apple silicon runner | on | 159 of 162 | 5 ms | 11 ms | 30 ms |

  With the clock read, 299 of the 320 stops were raised within 5 ms of the deadline. The other 21 came 6 to 57 ms
  after it, each at the first look after a span of 10 to 83 ms that takes none. The 4 runs that did not end as a
  timeout finished on their own between 5 ms before and 13 ms after the deadline; without the clock read 43 runs
  finished on their own, up to 141 ms after it. Outside the stop itself, 4 of the Intel runner's 161 stopped runs then
  took 27 to 50 ms to return where the median is 3 ms, and 5 of its 351 processes took 37 to 99 ms to arm the deadline
  where the median is 13 ms; what delayed those was not looked for.
- The CLI checks that failed on `main` ([#3018](https://github.com/frostney/GocciaScript/issues/3018)) ran in the
  same job with the clock read and without, turn about. On the Apple silicon runner 15 of 15 runs passed with it and
  5 of 15 without. On the Intel runner the job reached its time limit after 9 runs with it, all of which passed, and
  8 without, of which 4 passed. With the clock read every one of the 504 timed stops on the two runners came inside
  its bound at the first attempt, at most 38% into the time the bound allows; without it 90 of 505 fell outside.
