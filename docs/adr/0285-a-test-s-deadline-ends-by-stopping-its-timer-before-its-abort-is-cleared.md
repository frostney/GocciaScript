# A test's deadline ends at its timer first, and a moved deadline is never fired

**Date:** 2026-12-20
**Area:** `engine`, `testing`
**Supersedes in part:** [ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md)'s
"joins the timer thread first", for a test's deadline in a file that has a deadline too: the timer is moved there, not
joined. ADR 0281's other decisions stand.
**Related:** [ADR 0185](0185-g2-refuses-memory-at-the-next-safe-point.md),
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
([#3024](https://github.com/frostney/GocciaScript/issues/3024)). Moving the timer did not close the gap: a thread
that had seen the old deadline pass fired for it after the move.

The gap is a few instructions wide and has not been seen in a run. A setting for tests (below) puts the timer thread
there every time: with the old code, a first test whose body ended as its timer came due took the next test and the
file's results with it in each of four cases, a body that returns and one that throws, with a deadline on the file
and without one.

Stopping the timer on every path, and starting a new one for the file's deadline, closes the gap and was the first
version of this change. It costs a stop and a start of a thread for each test, and that cost grows with the number of
threads doing it at once, as the test runner's workers do:

| Threads stopping and starting a waiting thread at once | One stop and start |
|---|---|
| 1 | 28 to 42 µs |
| 6 | 71 µs |
| 18 | 242 µs |

Measured on a desktop Mac (Apple silicon, 18 CPUs), 20,000 of each in every thread. The test runner shows the same
cost. One file of 20,000 tests that take no time, run by one worker under `--timeout=600000 --test-timeout=30000`,
five times with each engine turn about (the runner's test duration):

| Engine | 20,000 tests |
|---|---|
| the old code | 225 to 246 ms |
| the first version | 1,007 to 1,088 ms, 40 µs more for each test |
| this change | 231 to 240 ms |

The whole suite under the same two deadlines took 2% to 36% longer with the first version than with the old code in
six alternating pairs of runs (the runner's summed test duration, 40.6 to 55.3 s with the old code).

The interrupt has a second user. A collection that leaves the heap over the memory limit does not throw where it is:
it marks a refusal as waiting and sets `Interrupt` and the frame bound, and the next back edge or call throws the
`RangeError` the script can catch ([ADR 0185](0185-g2-refuses-memory-at-the-next-safe-point.md)). `ClearTimeoutAbort`
reset both without looking. On the path for a body that ended in time the native runs the event loop after the body,
and in each case tried there (test bodies and describe callbacks that kept more than the limit) the refusal was
delivered at a call before the clear. A body that throws skips the event loop. Clearing on that path too would lose
a refusal a describe callback left waiting: it never reaches the script, and while it stays marked as waiting a
later collection over the limit asks for nothing.

## Decision

- **The timer first, then the clear, on every path.** Whenever the body ran under a deadline of its own, the native
  ends that deadline at the timer and only then clears a timeout's abort (`ClearTimeoutAbort`), in one routine that
  the three paths share. A file with no deadline has the timer thread stopped and joined (`LimitsDropTimer`), as
  before. A file with a deadline has the timer moved to what is left of it (`LimitsSetDeadline`), as before, and the
  move now ends the old deadline for good.
- **A moved deadline is never fired.** The timer thread makes its stores only with the timer's claim taken, and only
  for a deadline it then finds unchanged. The engine's thread writes a new deadline with the same claim taken
  (`MoveLimitTimer`). So once a move returns, a fire for the old deadline has either landed, and the clear that
  follows takes it, or will not be made, however late the timer thread runs. The claim is held for three stores by
  the timer thread and for one by the engine's. Every move goes through it: a test's deadline starting and ending,
  and a suspended deadline (`LimitsSuspend`, `LimitsResume`).
- **A waiting memory refusal keeps the interrupt.** `ClearTimeoutAbort` ends the abort and leaves `Interrupt` and the
  frame bound set while a memory refusal waits. The refusal's delivery at the next back edge or call resets both
  (`DeliverMemoryRefusal`), and with them a fire that landed before the timer was stopped or moved.
- **Two more settings for tests.** They put the timer thread at the two places where the system can suspend it
  between its look at the clock and its stores. `LimitTimerHoldsFire` (`Goccia.VM`) makes every timer thread whose
  deadline has come wait until it is stopped or its deadline moves before it goes on: the latest a thread can get to
  its look at the deadline. `LimitTimerKeepsClaimMs` makes a thread that has taken the claim and found its deadline
  unchanged keep the claim that long before its stores. `LimitTimerHolding` is 1 or 2 while a thread is at either
  place and 0 once it is past its stores, made or not, so a test's body can end at that moment and the next test can
  wait for the thread. They are set as `LimitTimerHoldBackMs` is
  ([ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md#decision)): by a host's own
  code before any engine starts, and by nothing on a command line or in the process environment. A host without
  threads has no timer thread and ignores them.

## Consequences

- A deadline's fire does not outlive its test. `scripts/engine/test-deadline-end-test.pas` runs the four cases above
  with the timer thread held until it is stopped or moved, and the two with a file deadline again with the thread
  keeping the claim before its stores. In each, the next test waits until the thread is past its stores, and must
  then run and pass. An engine with one part of the decision taken out fails these cases:

  | Taken out | Cases that fail |
  |---|---|
  | the native ends the timer before it clears | the two without a file deadline, and the two with the claim kept |
  | the timer thread looks at the deadline again | the two with a file deadline and the thread held |
  | a move waits for the claim | the two with the claim kept |
  | the timer thread takes the claim | the two with the claim kept |

- The same test keeps more than a memory limit of 8 MiB in a describe callback that takes no back edge and makes no
  call, then throws a number, under a describe deadline. The file must fail to load with the memory limit's error.
  With `ClearTimeoutAbort` as it was, the file loads.
- No path stops or starts a thread that did not before. A move takes two interlocked operations more than it did,
  which the table above does not show. The whole suite took 45.1 to 53.0 s with this change and 43.8 to 55.3 s with
  the old code in three alternating rounds, where runs of one engine differ by more than the two engines do.
- A file with no deadline still gets a timer thread for each test, as before: the same 20,000 tests under
  `--timeout=0 --test-timeout=30000` took 1,214 to 1,296 ms with the old code and with this change. The test
  runner gives a file 30 s unless `--timeout` says otherwise, so only `--timeout=0` and an embedder's engine with
  no `TimeoutMs` run that way.
- The timer thread no longer acts on its first read of the deadline alone. That read is two loads on a 32-bit
  target, where it can mix the halves of two deadlines
  ([#3024](https://github.com/frostney/GocciaScript/issues/3024), from reading the code; not reproduced): the thread
  now reads the deadline again with the claim taken, where the engine's thread does not write it, and is woken after
  every move.
