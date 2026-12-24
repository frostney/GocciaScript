# A deadline's timer waits for the next run instead of ending with its own

**Date:** 2026-12-24
**Area:** `engine`, `embedding`
**Supersedes in part:** [ADR 0314](0314-the-deadlines-timer-wakes-on-time-and-its-fire-ends-the-runs-waits.md)'s
statement that each engine in a process has a timer of its own that ends with the run, and
[ADR 0285](0285-a-test-s-deadline-ends-by-stopping-its-timer-before-its-abort-is-cleared.md)'s that a file with no
deadline has the timer thread joined before a timeout's abort is cleared: the stop now takes the deadline under the
timer's lock instead. Both still hold on macOS, for a timer that would be the 33rd to wait, and on a thread that
captures an engine image, and the two ADRs' other decisions stand. Also
[ADR 0324](0324-the-deadlines-timer-thread-is-joined.md)'s that the engine joins the timer's thread as the run ends: a
timer that ends is still joined that way.
**Related:** [ADR 0274](0274-engine-clone-from-a-verified-image.md),
[#3426](https://github.com/frostney/GocciaScript/issues/3426),
[Engine: Execution limits](../engine/README.md#execution-limits)

## Context

A run under a deadline has a timer thread (`TLimitTimer` in `Goccia.VM`), started when the run's limits are armed and
joined when they are disarmed. A host that gives each short script a run of its own, with a deadline on each, starts
and joins a thread for each of them. The system maps the thread's stack and zeroes its copy of the threadvars before
the thread's first instruction, and the engine's thread waits for its end.

An embedder's run that prints one line from a cloned engine, one after another on an 8-core x86_64 Linux machine
(medians of seven rounds of three seconds, builds turn about, 24 December 2026):

| Build | Elapsed in the run | Processor time, user and system | Page faults |
|---|---|---|---|
| `main` | 6.33 ms | 2.71 + 4.45 ms | 1,032 |
| `main` with the timers kept | 5.37 ms | 2.32 + 3.57 ms | 889 |

## Decision

- **A timer whose run has ended waits for the next run.** `StopLimitTimer` takes the deadline from the timer and puts
  it in a list the whole process shares (`IdleLimitTimers`). `StartLimitTimer` takes one from the list, or starts a
  thread when the list is empty.
- **The deadline is taken in one step.** With the timer's lock held, the stop clears the deadline, the note that it
  fired and the pointers to the engine thread's interrupt and frame bound. The timer thread makes its stores under the
  same lock, and only for the deadline it saw pass. So a fire for the ended run has landed before the stop returns,
  where the engine clears it, or is never made. It cannot reach the engine that takes the timer next.
- **A deadline that moves to a later time wakes nobody.** The timer writes down when it will next look at the deadline
  (`LooksAt`). A new deadline wakes the thread only when it comes sooner than that. A kept timer therefore sleeps on
  until its last run's deadline and looks once.
- **At most 32 timers wait.** A timer that would be the 33rd ends with its run, as all did before. Those that wait are
  joined when the process ends.
- **Not on macOS.** Each timer there holds a kqueue, which is a file descriptor
  ([ADR 0314](0314-the-deadlines-timer-wakes-on-time-and-its-fire-ends-the-runs-waits.md)), and a kept one would hold it
  between runs. Timers there still end with their runs.
- **Not on a thread that captures an engine image.** What such a thread allocates goes to the image's arena
  ([ADR 0274](0274-engine-clone-from-a-verified-image.md)) and has to be freed before the capture ends
  (`LimitTimersEnd`).
- **A forked child starts its own.** A child made by a plain `fork` inherits the list and none of its threads. The list
  names the process it belongs to, and a child drops it.

## Consequences

- A process that runs scripts under deadlines keeps as many sleeping threads as it had such runs at one time, up to
  32. A host that counts its threads sees them.
- ADR 0285's promises hold: a moved deadline is never fired, and an old fire never reaches the next run.
- `scripts/engine/limit-timer-kept-test.pas` runs in CI on Linux and Windows. A run ends with its timer thread held at
  its fire, once after its look at the clock and once before its stores, and the next run must not be stopped by it. A
  run that never ends by itself must be stopped at its own deadline after a run whose deadline was far off, after one
  whose deadline was sooner and still to come, and after one whose deadline had fired. The next run is on the same
  thread, then on another. On Linux, runs one after another must leave one thread and 40 at once must leave 32, and a
  run in a forked child must be stopped at its deadline.
