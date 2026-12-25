# The deadline's timer thread is joined, and its end is not waited for with yields

**Date:** 2026-12-24
**Area:** `engine`, `embedding`, `cli`
**Refines:** [ADR 0285](0285-a-test-s-deadline-ends-by-stopping-its-timer-before-its-abort-is-cleared.md), which
stops the timer thread before a run's limits are given up. When the thread is stopped has not changed, only how the
engine waits for its end.
**Related:** [ADR 0314](0314-the-deadlines-timer-wakes-on-time-and-its-fire-ends-the-runs-waits.md),
[#3408](https://github.com/frostney/GocciaScript/issues/3408)

## Context

Every run with a deadline has a timer thread, and the engine stops it as the run ends. The thread was a `TThread`. On
the main thread `TThread.WaitFor` looks for the end only every 100 ms, so the engine first called `ThreadSwitch` until
the thread had finished, and then `WaitFor`.

On macOS `ThreadSwitch` is `sched_yield`: the caller gives the processor to any other thread that wants it, and gets
it back late. A trace of 10,060 runs on a hosted Intel Mac runner put this wait at more than 30 ms in 89 of the 5,030
runs that yielded, and in none of the 5,030 that slept until an event was set instead. A join sleeps in the same way.

## Decision

- **The timer is a plain thread of the system unit's.** `BeginThread` starts it and `WaitForThreadTerminate` joins it.
  The join sleeps until the thread has ended.
- **The engine holds a timer only once its thread exists.** A thread that cannot be made fails the run as a missing
  event or lock does. `LimitTimerFailsStart` at 3 lets a test see it.

## Consequences

- A run ends sooner after its limit on a busy Mac. Both builds ran turn about on a hosted Intel runner with four CPUs.
  The figures are the time a run took beyond its limit, its start included:

  | Other busy processes | Before: median | 99th percentile | After: median | 99th percentile |
  |---|---|---|---|---|
  | none | 16 ms | 122 ms | 16 ms | 79 ms |
  | 3 | 19 ms | 68 ms | 18 ms | 60 ms |
  | 8 | 121 ms | 201 ms | 18 ms | 166 ms |

- A run can still end late while more processes want the CPUs than there are.
- With the CPUs free, 4 of 794 runs of a `split` still ended more than 25 ms after the timer had fired. A trace showed the program
  itself busy in the system: 416 of 472 ms in one of them, with hundreds to thousands of page faults and no collection
  to speak of. The limit had come while `String.prototype.repeat` wrote a text of up to 20 MB into fresh memory, each
  new page of which cost about 0.1 ms on that virtual machine. `repeat` and the two pads now look at the limits every
  65,536 code units, for one step of an instruction limit each.
- A run that ends before its limit gets the same join. In 300 pairs of short runs on an Apple silicon desktop the
  median stayed at 9.7 to 9.9 ms.

**Superseded in part by [ADR 0327](0327-a-deadlines-timer-waits-for-the-next-run.md):** a timer does not end with its
run but waits for the next one in the process. One that still ends, as every timer does on macOS, is joined as here.
