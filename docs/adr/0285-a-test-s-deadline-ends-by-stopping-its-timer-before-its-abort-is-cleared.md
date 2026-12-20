# A test's deadline ends by stopping its timer before its abort is cleared

**Date:** 2026-12-20
**Area:** `engine`, `testing`
**Related:** [ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md),
[ADR 0185](0185-g2-refuses-memory-at-the-next-safe-point.md),
[#3024](https://github.com/frostney/GocciaScript/issues/3024),
[Engine: Execution limits](../engine/README.md#execution-limits),
[Engine: GocciaTestRunner](../engine/README.md#gocciatestrunner)

## Context

Under `--test-timeout` and `--describe-timeout` the test runner runs each test body and each describe callback inside
a native, `deadline.callWithin` (`Test_CallWithin` in `Goccia.HostAPI`), under a deadline of its own. That deadline is
the run's timer (`TLimitTimer` in `Goccia.VM`) set to fire that many milliseconds on: a file with no deadline gets a
timer for the test, and a file with one has its timer moved to the test's deadline when that comes sooner. A timer
that fires sets the engine thread's `Interrupt` and drops its frame bound to 0, and the next back edge or call records
the timeout.

The native ends the deadline in one of three ways, and each did it differently:

| The body | What the native did |
|---|---|
| ran out of time | stopped the timer, then cleared the timeout's abort |
| ended in time | cleared the abort, then stopped the timer, or moved it to what was left of the file's deadline |
| threw | stopped or moved the timer, and cleared nothing |

A timer thread can fire until it is stopped: between its look at the clock and its two stores the system can suspend
it, and the stores land when it runs again. After a body that ended in time, a fire could land after the clear. After
a body that threw, a fire at any time was never cleared. Either way the interrupt was set with no test left to end,
the next back edge or call aborted, and the whole file ended as a run timeout with no test results
([#3024](https://github.com/frostney/GocciaScript/issues/3024)). Moving the timer does not close the gap: a thread
that has seen the old deadline pass fires for it after the move. The path for a body that ran out of time already
stopped the timer first
([ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md#decision)).

The gap is a few instructions wide and has not been seen in a run. A setting for tests (below) puts the fire there
every time: with the old order, a first test whose body ended as its timer came due took the next test and the
file's results with it in each of four cases, a body that returns and one that throws, with a deadline on the file
and without one.

The interrupt has a second user. A collection that leaves the heap over the memory limit does not throw where it is:
it marks a refusal as waiting and sets `Interrupt` and the frame bound, and the next back edge or call throws the
`RangeError` the script can catch ([ADR 0185](0185-g2-refuses-memory-at-the-next-safe-point.md)). `ClearTimeoutAbort`
reset both without looking. On the path for a body that ended in time the native runs the event loop after the body,
and in each case tried there (test bodies and describe callbacks that kept more than the limit) the refusal was
delivered at a call before the clear. A body that throws skips the event loop. Clearing on that path too would lose
a refusal a describe callback left waiting: it never reaches the script, and while it stays marked as waiting a
later collection over the limit asks for nothing.

## Decision

- **Stop, then clear, on every path.** Whenever the body ran under a deadline of its own, the native stops the timer
  thread and joins it (`LimitsDropTimer`), and only then clears a timeout's abort (`ClearTimeoutAbort`): after a body
  that ran out of time as before, and now after one that ended in time and after one that threw. A fire lands no
  later than the join, so the clear takes it.
- **The file's deadline gets a timer of its own.** When the file has a deadline, the native starts a new timer for
  what is left of it (`LimitsSetDeadline`, at least 1 ms) where it used to move the test's timer back. The timer is
  still moved when the next test's deadline starts, to a sooner time, and a fire for the file's deadline is the
  timeout the file is due.
- **A waiting memory refusal keeps the interrupt.** `ClearTimeoutAbort` ends the abort and leaves `Interrupt` and the
  frame bound set while a memory refusal waits. The refusal's delivery at the next back edge or call resets both
  (`DeliverMemoryRefusal`), and with them a fire that landed before the timer stopped.
- **A second setting for tests.** `LimitTimerHoldsFire` (`Goccia.VM`) makes every timer thread whose deadline has come
  hold its fire until it is stopped or its deadline moves, and fire then: the latest a fire can land.
  `LimitTimerHolding` is 1 while a thread waits there, so a test's body can end at that moment. It is set as
  `LimitTimerHoldBackMs` is
  ([ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md#decision)): by a host's own
  code before any engine starts, and by nothing on a command line or in the process environment. A host without
  threads has no timer thread and ignores it.

## Consequences

- A deadline's fire does not outlive its test. `scripts/engine/test-deadline-end-test.pas` runs the four cases above
  with the fire held to the last moment, and the next test must run and pass. With the native's old order each of the
  four ends the file as a run timeout with no results.
- The same test keeps more than a memory limit of 8 MiB in a describe callback that takes no back edge and makes no
  call, then throws a number, under a describe deadline. The file must fail to load with the memory limit's error.
  With stop-then-clear on the throwing path and `ClearTimeoutAbort` as it was, the file loads.
- A test with a deadline of its own, in a file that has one too, costs one stop and one start of the timer thread
  where it cost a move: 21 µs against 0.05 µs, measured on a desktop Mac (Apple silicon), 20,000 of each, three
  times. A file with no deadline already stopped the timer after every test.
