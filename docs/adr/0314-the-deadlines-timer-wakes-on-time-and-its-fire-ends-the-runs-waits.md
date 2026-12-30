# The deadline's timer wakes on time on macOS, and its fire ends the run's waits

**Date:** 2026-12-23
**Area:** `engine`, `embedding`, `cli`, `testing`
**Supersedes in part:** [ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md)'s
"Running code is unchanged": running code still stops when the timer thread fires, but that thread now wakes on time
on macOS, and its fire ends a wait the engine's thread is in. ADR 0281's other decisions stand.
**Related:** [ADR 0277](0277-a-runs-deadline-covers-its-compile.md),
[ADR 0285](0285-a-test-s-deadline-ends-by-stopping-its-timer-before-its-abort-is-cleared.md),
[#3018](https://github.com/frostney/GocciaScript/issues/3018),
[Embedding: Timeout](../embedding.md#timeout), [Engine: Execution limits](../engine/README.md#execution-limits)

## Context

A run under a deadline has a timer thread (`TLimitTimer` in `Goccia.VM`). It sleeps until the deadline, then sets the
engine thread's `Interrupt` and drops its frame bound to 0. Running code sees that at its next back edge or call.

On macOS that thread woke late. It slept in a plain timed wait, and the kernel gives such a wait a leeway on purpose:
up to 75 ms for an ordinary process, 100 ms at background priority, and twice that when the user idle level is high
([ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md) has the kernel's rule). ADR
0281 made a compile read the clock itself, but running code still waited for the timer thread. On 23 December 2026
`main`'s CI failed on it: a TOML import on the hosted Intel runner ended past its bound
([#3018](https://github.com/frostney/GocciaScript/issues/3018)).

The engine's thread also waits on its own: for a fetch or an `Atomics.waitAsync` timeout in slices of up to 50 ms,
for a host's work in the slices the host's code chooses, and in `Atomics.wait` in pieces of 10 ms. Each slice is a
plain timed wait too. The timer's fire did not
end it, so a run that was waiting when its deadline passed stopped at the end of the slice, as late as the system
woke that.

A build with trace marks ran each kind of work on both hosted macOS runner types, with this change and with `main`'s
way of waiting, turn about. Each workload ran under limits of a quarter and three quarters of its own time, or a fixed
limit for the endless ones. The figures are how long after the deadline the timer thread woke, over every run that
ended as a timeout:

| Where | Priority | `main`: median | 90th percentile | Largest | This change: median | 90th percentile | Largest |
|---|---|---|---|---|---|---|---|
| Intel runner (`macos-15-intel`) | normal | 51 ms | 140 ms | 150 ms | 0.3 ms | 0.8 ms | 6.7 ms |
| Intel runner | background (`setpriority`) | 72 ms | 179 ms | 197 ms | 0.3 ms | 1.1 ms | 11 ms |
| Apple silicon runner (`macos-latest`) | normal | 31 ms | 72 ms | 77 ms | 0.2 ms | 2.3 ms | 145 ms |
| Apple silicon runner | background | 81 ms | 205 ms | 688 ms | 0.4 ms | 7.3 ms | 675 ms |

About 80 runs each way at normal priority and 30 at background priority on each runner. The two late figures with
this change came during the largest parses, a YAML import and a `JSON.parse` of 2 million values. In each the engine's
thread went at least as long without a look at its limit (161 and 768 ms), which points to the whole process being
held up rather than the timer. `main`'s largest figure on that runner (688 ms) came the same way.

How long after the deadline the engine's thread stopped, for each kind of work, at normal priority (median and
largest):

| Work | Intel runner, `main` | This change | Apple silicon runner, `main` | This change |
|---|---|---|---|---|
| A plain loop | 70 / 150 ms | 0.5 / 1.0 ms | 18 / 73 ms | 0.3 / 3.6 ms |
| A YAML import | 36 / 136 ms | 0.3 / 6.9 ms | 32 / 66 ms | 0.5 / 146 ms |
| A TOML import | 112 / 259 ms | 0.4 / 508 ms | 31 / 75 ms | 0.1 / 0.5 ms |
| A sandbox `grep` | 34 / 141 ms | 0.9 / 2.9 ms | 45 / 74 ms | 0.5 / 4.9 ms |
| A wait for a fetch | 70 / 249 ms | 0.4 / 0.6 ms | 47 / 185 ms | 0.9 / 8.3 ms |
| An `Atomics.wait` | 85 / 169 ms | 0.7 ms at most | 36 / 58 ms | 0.3 / 2.4 ms |
| A test under `--test-timeout`, its file under `--timeout` | 9 / 142 ms | 0.2 / 0.5 ms | 37 / 74 ms | 0.1 / 1.6 ms |
| A test under `--test-timeout` alone | 55 / 147 ms | 0.5 / 2.0 ms | 7.6 / 58 ms | 0.2 ms at most |
| A loop of calls | 108 / 145 ms | 0.5 / 1.0 ms | 78 / 149 ms | 0.4 / 1.6 ms |
| An `Atomics.waitAsync` timeout | 75 / 124 ms | 0.9 ms at most | 55 / 75 ms | 0.9 / 4.1 ms |

Ten runs of each, five of the tests and of the calls. The calls ran in a later job, because the first job's script
did not compile.

At background priority, six runs of each and three of the test:

| Work | Intel runner, `main` | This change | Apple silicon runner, `main` | This change |
|---|---|---|---|---|
| A plain loop | 44 / 155 ms | 0.0 / 11 ms | 79 / 98 ms | 0.2 / 3.7 ms |
| A TOML import | 8.1 / 183 ms | 0.3 / 0.7 ms | 70 / 344 ms | 0.1 / 0.9 ms |
| A wait for a fetch | 184 / 312 ms | 0.5 / 0.7 ms | 257 / 283 ms | 0.6 / 1.3 ms |
| An `Atomics.wait` | 144 / 225 ms | 0.5 / 1.3 ms | 206 / 283 ms | 0.4 / 1.8 ms |
| A test under `--test-timeout`, its file under `--timeout` | 146 / 165 ms | 0.3 ms at most | 163 / 202 ms | 0.6 / 79 ms |

Two causes are left, and neither is the timer. On the Intel runner a `JSON.parse` of 2 million values and the TOML
import have stretches of about 170 to 1,200 ms in which the engine's thread does not look at its limit. There the
timer fired within 1.4 ms, and the stop still came up to 481 ms (`JSON.parse`) and 508 ms (TOML) later; on the Apple
silicon runner at background priority a `JSON.parse` stopped 335 ms late the same way. A regular expression's match
also looks at its limit seldom. A `test` that scans 50 million characters, in the later job, looked at its limit about
350 ms into the run on the Intel runner and next about 1.9 s later. With this change it stopped at that first look
under limits of 150 and 300 ms alike. With `main`'s way of waiting under 300 ms the timer fired 47 to 133 ms late in 6
of 8 runs, after that look, and the run went on for 2.2 to 2.4 s. On the Apple silicon runner this change stopped 590
to 810 ms past the deadline in 8 of 10 runs (the other two within 23 ms), the timer on time in each. `main` has the
same stretches. In the first job a shorter match stopped on time on the Intel runner and met the matcher's step cap
before any limit on the Apple silicon one.

On Linux every stop came within 3.6 ms with either way of waiting. On Windows the timer thread woke a median of 2 to
6 ms late with either, and up to 27 ms, at the system's timer tick; ending the waits at the fire took a fetch wait's
median from 21 ms to 1.3 ms there.

The other ways considered:

- **Count instructions under a deadline, and read the clock every so many.** Under an instruction budget `Execute`
  counts every instruction itself. On a host with threads it then skips `FastLoop` (the counting copy serves hosts
  without threads: [ADR 0309](0309-counted-runs-take-a-fast-loop-on-hosts-without-threads.md)), and a counted run
  never enters the optimizing tier. A run with a deadline would pay that, and a wait would still be as late as its
  slice.
- **Read the clock where native work looks at its limit** (`PollInstructionUnits`). That covers native work only, not
  a loop, a call or a wait.
- **Make the timer thread a real-time thread.** At normal priority it woke on time. At background priority the kernel
  demotes it: in a probe it woke 188 to 868 ms late, later than the plain wait.

## Decision

- **On macOS the timer thread sleeps on a critical kqueue timer.** Each timer has a kqueue of its own. The thread sleeps
  in `kevent` on a one-shot `EVFILT_TIMER` marked `NOTE_CRITICAL`, which the kernel coalesces as little as it can
  (`<sys/event.h>`: "minimal timer coalescing"), whatever the thread's priority or the user idle level. A user event
  (`EVFILT_USER`) in the same kqueue wakes it when the deadline moves or the timer stops.
- **The fire ends the wait the engine's thread is in.** While the engine's thread waits for an event (`WaitForRunEvent`:
  a fetch, an `Atomics.waitAsync` timeout, a host's work, and now `Atomics.wait` too, through `SharedWait`), it
  registers that event with its timer (`RunWait`). The timer thread sets it as it fires, with its lock held. The
  registration takes the same lock: once the deadline has fired, a wait asks for at most a millisecond, and a fire
  that comes later sets the event. The millisecond keeps a caller that goes on waiting without looking at the
  interrupt (a provider's download, which only its own deadline or a host's abort ends) from spinning. This holds on
  every platform with threads. It covers the waits the engine makes and those a host's code makes through
  `WaitForNativeEvent` (`Goccia.NativeLimits`); a wait a host's code makes on its own is not ended.
- **A timer naps a day at most.** A deadline further off is looked at again after a day. Before, the plain timed wait
  took the nap's length cut to 32 bits: under a `TimeoutMs` of 2,147,483,648 ms a run on `main` never ended on a
  desktop Mac, while 2,147,483,647 and 4,294,967,296 ms ended at once. macOS also refuses a kqueue timer of about
  2e13 ms. A nap that its kqueue refuses waits on the timer's event instead, which every wake sets too.
- **Without a kqueue the timer still keeps its deadline.** When the system makes no kqueue (no file descriptor left),
  the timer naps on its event as before, as late as the system wakes that, and nothing fails. Other platforms keep
  their timed wait. A host without threads keeps its way (it has no timer thread).
- **The kqueue is the timer's alone.** It is marked close-on-exec, so a child process that `exec`s does not inherit it,
  and a child made by `fork` does not inherit a kqueue at all. It is closed when the timer stops (`StopLimitTimer`),
  after the thread has ended, on every path that ends a timer. Each engine in a process has its own timer and kqueue.
- **A setting for tests.** `LimitTimerPlainWait` (`Goccia.VM`) makes every timer thread sleep in the plain timed wait,
  as it does where no kqueue can be made. Like `LimitTimerHoldBackMs`, only a host's own code sets it.
- **The timer's earlier promises hold.** A moved deadline is never fired, an old fire never reaches the next run
  ([ADR 0285](0285-a-test-s-deadline-ends-by-stopping-its-timer-before-its-abort-is-cleared.md)), a host's abort still
  wakes and ends every wait, a timer that cannot be made fails its run and leaves nothing behind, and stopping a timer
  does not wait for its deadline.

## Consequences

- `scripts/engine/limit-timer-on-time-test.pas` runs in CI on Linux and on both macOS runner types. On every platform
  with threads it runs a native wait of 20 s under a deadline of 200 ms: the run must end within 2 s, as a timeout. A
  native that goes on waiting past the deadline, in slices of 50 ms and then in one long wait, must still sleep, not
  spin, and the long wait must be cut short. A run of 300 ms under a deadline of 2e13 ms must leave the timer thread
  asleep. On macOS the run must hold one kqueue more than the process held before it, that kqueue must close on exec,
  and it must be closed when the run ends. A run that starts with no file descriptor left must still end as a timeout,
  with no kqueue more. A loop, calls, native work, `Atomics.wait` and the native wait then run under 200 ms: each
  attempt must end as a timeout, and the timer must fire within 20 ms of the deadline in three of five attempts
  (`LimitTimerFiredLateMs`, a value for tests that the timer thread writes as it fires). The macOS step also runs
  `scripts/engine/test-deadline-end-test.pas`, which moves a timer's deadline and so wakes its kqueue. Windows has no
  step: its engine is cross-compiled on another runner, and the test program would have to be built and carried there;
  its timer was measured once instead (above).
- The rule for the timed cases came from runs of the test on both hosted macOS runner types, ten each way per runner
  at the end. The first rules ran the cases at background priority and timed the run's end. With one or two of three
  attempts within 60 ms of the deadline, `--plain-wait` passed some runs on the Intel runner. With two of three within
  30 ms this change passed 11 of 12 runs, and with three of five 18 of 20. Timing the timer's fire instead, within 20
  ms in three of five, it passed 10 of 10 on the Intel runner but 8 of 10 on the Apple silicon one: there, at
  background priority, the critical timer itself fired 23 to 117 ms late in six attempts of the two runs it failed.
  The system ran the thread late, which no timer setting prevents. At normal priority the critical timer woke more
  than 20 ms late in 1 of 169 attempts on the hosted runners, the plain wait in about two of three. So the cases run
  at normal priority. With the last rule this change passed 10 of 10 runs on each runner, and the same test at
  background priority 10 of 10 on the Intel runner and 7 of 10 on the Apple silicon one. From the 30 ms rule on,
  `--plain-wait` failed every run, 72 in all.
- The test fails without each part of the change that it covers, as these builds showed. With `main`'s way of waiting
  (a switch in a measurement build that takes out the critical timer and the fire's wake) the native wait held each
  attempt for its whole length, in each of six runs on the hosted runners. A copy of the test built against `main`'s
  engine failed the same way on a desktop Mac, and so did a build of this change without the fire's wake. Without the
  millisecond's wait after the fire, the native that goes on waiting made 13.7 million waits in 500 ms; without the
  kqueue's close, the test failed on its count. Without the 1 ms cap the long wait held each attempt 20.5 s. Without
  the day's limit the run under a deadline of 2e13 ms did not end. With that limit on the plain wait only, the kqueue
  refused the timer and the fallback kept the thread asleep; without the fallback too, the process used 305 ms of
  processor time in the 300 ms run. `Atomics.wait` hands its event to the timer too, but no case fails without that:
  with threads it waits in slices of 10 ms that look at the interrupt, so it ends at the next slice either way. That
  wake was measured instead: on the Linux runner the fire woke the wait in 6 of 6 runs, and the stop came a median of
  0.1 ms after the deadline, against 0.8 ms without the wake.
- The CLI checks of `scripts/test-cli-apps.ts` that look at `--timeout` and `--test-timeout` ran turn about with this
  change and with `main`:

  | Where | This change passed | `main` passed |
  |---|---|---|
  | Apple silicon runner | 6 of 6 | 5 of 6 |
  | Intel runner | 6 of 6 | 6 of 6 |
  | A desktop Mac (Apple silicon) | 4 of 4 | 4 of 4 |
  | The same Mac under `taskpolicy -b` | 3 of 3 | 0 of 3 |

  On the hosted runners the checks were the five whose names the failing runs had (the parse and import ones of
  [#2993](https://github.com/frostney/GocciaScript/issues/2993) and the compile ones of
  [#2965](https://github.com/frostney/GocciaScript/issues/2965)), on the desktop Mac the 21 that
  `--section=--timeout --section=#2993 --section=Atomics.wait --section=--test-timeout` selects. Under
  `taskpolicy -b`, `main` failed the `JSON.parse` and JSON, YAML and TOML import checks, 11 to 127 ms past their
  bounds; this change passed every check.

- Each timer on macOS costs one file descriptor while it lives, a `kevent` call for each nap, and for each wake a
  `kevent` call and the event's set. A run without a deadline has no timer, and its waits read one more variable.
  Eight benchmark files (`atomics`, `async-await`, `promises`, `closures`, `fibonacci`, `arrays`, `json`, `regexp`; 98
  benchmarks) ran with `main` and this change turn about, five times each, on a desktop Mac (Apple silicon), on this
  change's final code. Without a limit this change ran at 1.000 times `main`'s speed in the geometric mean (0.975 to
  1.021 by file), and with `--timeout=600s` at 1.000 too (0.991 to 1.013). No benchmark differed by more than the
  spread between its own repetitions.
- A stop is still as late as the next look at the limit. The `JSON.parse` and TOML stretches above are left as they
  were, and so are the regular expression calls that look at no limit: on the desktop Mac, with either engine, a
  `replace` or `match` with a global regular expression over 20 million characters, and a `test` that scans 50
  million, ran to their end, 500 to 800 ms, under a limit of 150 or 200 ms.
- On Windows the timer thread still wakes at the system's tick, up to about 27 ms late.

**Superseded in part by [ADR 0327](0327-a-deadlines-timer-waits-for-the-next-run.md):** a timer does
not end with its run but waits for the next one in the process. It still ends with its run on macOS, when 32 timers
wait already, and on a thread that captures an engine image.
