# A test's deadline ends in one step with its timer, and a moved deadline is never fired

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

- **The deadline ends with its timer, on every path.** Whenever the body ran under a deadline of its own, the native
  ends that deadline in one routine that the three paths share. A file with no deadline has the timer thread stopped
  and joined (`LimitsDropTimer`), as before, and a timeout's abort is cleared only after that (`ClearTimeoutAbort`).
  A file with a deadline has the timer moved back to what is left of it and the abort cleared in one step
  (`LimitsRestoreDeadline`), which the timer thread cannot fire into.
- **A moved deadline is never fired, and the fire of the deadline it moved to is never lost.** The timer has a lock,
  a critical section. The timer thread makes its stores only with the lock held, and only for a deadline it then
  finds unchanged. The engine's thread writes a new deadline with the lock held (`MoveLimitTimer`), and where the
  move ends a test's deadline it clears the timeout's abort before it lets the lock go. So a fire for the test's
  deadline has either landed before the move, and is cleared with the abort, or will never be made, however late
  the timer thread runs. And a fire for the file's deadline waits for the lock, so it comes after the clear.
  Clearing after the move, as a step of its own, would lose that fire: the timer thread can fire the file's deadline
  between the two, the clear takes the fire, and the thread fires a deadline once. Every move goes through the lock:
  a test's deadline starting and ending, and a suspended deadline (`LimitsSuspend`, `LimitsResume`). The timer
  thread holds it for three stores.
- **A lock, not a flag.** A flag that each thread takes and gives back with interlocked operations is cheaper, 2 ns
  for a move that finds it free against 8 ns for the lock (20 million moves of each, on the machine above). But it
  orders nothing on arm64: the compiler's interlocked exchange and compare-and-exchange are a plain `swp` and `cas`
  there, so the timer thread could take the flag after a move gave it back and still read the deadline from before
  the move. With the barriers that needs, the flag takes 5 ns. The lock orders the deadline, the stores and the clear
  on every target, with no argument to make for each processor.
- **The engine's thread holds a timer only once it is complete.** A timer needs an event and now a lock, and making
  either can fail: the system's thread library can refuse a mutex, and Windows gives nil for an event it could not
  make, with no error raised. A timer whose thread was never started does not finish, and the stop waits for that,
  so a timer held before it was complete made the run wait for ever as it gave its limits up. A thread that waits
  on nil does not sleep. `StartLimitTimer` builds the timer aside and takes an event that came back nil as a failed
  step. When a step fails it frees the timer, which ends its thread without running it, and the failure reaches the
  host as an exception, as a thread that cannot be created does.
- **`Interrupt` before the frame bound, with a barrier.** The timer thread sets `Interrupt` and then drops the frame
  bound, so that a call which finds the frame bound at 0 also finds `Interrupt` set and ends the run, where it would
  otherwise throw a `RangeError` the script can catch. The exchange that sets `Interrupt` orders nothing after it on
  arm64, so the thread now makes a write barrier between its two stores: the counterpart of the read barrier a call
  makes between its two reads (`XFrameOverflow`).
- **A waiting memory refusal keeps the interrupt.** `ClearTimeoutAbort` ends the abort and leaves `Interrupt` and the
  frame bound set while a memory refusal waits. The refusal's delivery at the next back edge or call resets both
  (`DeliverMemoryRefusal`), and with them a fire that landed before the timer was stopped or moved.
- **Settings for tests.** Three settings in `Goccia.VM` put a thread where the system can suspend it, and a fourth
  makes a timer's start fail.
  `LimitTimerHoldsFire` makes every timer thread whose deadline has come wait until it is stopped or its deadline
  moves before it goes on: the latest a thread can get to its look at the deadline. `LimitTimerKeepsLockMs` makes a
  timer thread that holds the lock and has found its deadline unchanged keep the lock, before its stores, until a
  move waits for it, and at most that many milliseconds; `LimitTimerMoveWaits` counts the moves that found the lock
  held. `LimitTimerHolding` is 1 or 2 while a timer thread is at either place and 0 once it is past its stores, made
  or not, so a test's body can end at that moment and the next test can wait for the thread.
  `LimitTimerMoveAwaitsFireMs` makes the engine's thread wait after a move, the lock given back, until the timer
  thread has fired the deadline it moved to, and at most that many milliseconds; `LimitTimerMoveSawFire` counts the
  moves that waited until that fire, and `LimitTimerMoveGaveUp` those whose time ran out first.
  `LimitTimerFailsStart` makes every timer fail to be made: at 1 its event comes back nil, at 2 its lock cannot be
  made. They are set as `LimitTimerHoldBackMs` is
  ([ADR 0281](0281-the-engine-thread-fires-a-passed-deadline-where-it-reads-the-clock.md#decision)): by a host's own
  code, and by nothing on a command line or in the process environment. A host without threads has no timer thread
  and ignores them.

## Consequences

- A deadline's fire does not outlive its test. `scripts/engine/test-deadline-end-test.pas` runs the four cases above
  with the timer thread held until it is stopped or moved, and the two with a file deadline again with the thread
  keeping the lock before its stores until the move that ends the test's deadline waits for it. In each, the next
  test waits until the thread is past its stores, and must then run and pass.
- A file's deadline that fires as a test's deadline ends still ends the file. The same test makes the engine's
  thread wait, right after the move back to the file's deadline, until the timer thread has fired that deadline:
  after a body that returns, and after one its own deadline ended. The file must end as a run timeout, and the next
  test must not run. The wait must have ended with that fire, once, and not by running out of time, so a file that
  timed out some other way does not pass.
- An engine with one part of the decision taken out fails these cases:

  | Taken out | Cases that fail |
  |---|---|
  | the native ends the timer before it clears | the two without a file deadline, and the two with the lock kept |
  | the timer thread looks at the deadline again | the two with a file deadline and the thread held |
  | a move waits for the lock | the two with the lock kept |
  | the timer thread takes the lock | the two with the lock kept |
  | the clear is part of the move back to the file's deadline | the two where the file's deadline fires right after the test's ends |
  | the engine's thread holds a timer only once it is complete | the runs whose timer cannot start: with no event an access violation as the run gives its limits up, with no lock it never comes back |
  | an event that came back nil is a failed start | the run whose timer's event comes back nil: on macOS an access violation |

  No test shows the write barrier between the timer thread's two stores. The order it gives is the processor's to
  keep, and was read from the compiled code: `swp`, a call of the barrier (`dmb ishst`), then the store.
- The same test keeps more than a memory limit of 8 MiB in a describe callback that takes no back edge and makes no
  call, then throws a number, under a describe deadline. The file must fail to load with the memory limit's error.
  With `ClearTimeoutAbort` as it was, the file loads.
- A run whose timer cannot start fails and comes back. The same test makes the event come back nil, and then the
  lock fail, for a run under a deadline: each run raises the failure, after the 100 ms in which the thread
  library's join looks for a thread that has ended, and a run on a new engine afterwards is ended by its deadline.
- No path stops or starts a thread that did not before. A move takes the timer's lock, 8 ns when it is free, and a
  test makes two moves. The file of 20,000 tests takes as long as with the old code: in 20 pairs of runs turn about,
  222 to 265 ms (median 244) with this change and 222 to 265 ms (median 245) with the old code, this change the
  slower of the pair in 11.
- A file with no deadline still gets a timer thread for each test, as before: the same 20,000 tests under
  `--timeout=0 --test-timeout=30000` took 1,032 to 1,258 ms (median 1,047) in 10 pairs of runs, and 1,017 to 1,126 ms
  (median 1,053) with the old code. The test runner gives a file 30 s unless `--timeout` says otherwise, so only
  `--timeout=0` and an embedder's engine with no `TimeoutMs` run that way.
- The timer thread no longer acts on its first read of the deadline alone. That read is two loads on a 32-bit
  target, where it can mix the halves of two deadlines
  ([#3024](https://github.com/frostney/GocciaScript/issues/3024), from reading the code; not reproduced): the thread
  now reads the deadline again with the lock held, where the engine's thread does not write it, and is woken after
  every move.

**Superseded in part by [ADR 0327](0327-a-deadlines-timer-waits-for-the-next-run.md):** the timer of a
file with no deadline is not joined; its deadline is taken from it under its lock before the abort is cleared. It is
still joined on macOS, when 32 timers wait already, and on a thread that captures an engine image.
