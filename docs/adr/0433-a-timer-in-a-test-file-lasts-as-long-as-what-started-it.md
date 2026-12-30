# A timer in a test file lasts as long as what started it: the test, its suite or the file

**Date:** 2026-12-30
**Area:** `testing`
**Refines:** what the drains of [ADR 0113](0113-deterministic-virtual-timer-queue.md) and
[ADR 0259](0259-idle-drains-run-intervals-while-another-timer-is-pending.md) wait for and drop;
[ADR 0347](0347-a-run-fires-at-most-10-000-of-the-virtual-timers-started-since-its-first.md)'s "every timer goes with
it" under `--test-timeout`;
[ADR 0353](0353-the-test-runner-gives-a-timer-s-exception-to-the-hook-test-or-file-that.md)'s "the timers it leaves
run with the first test after it", "run on a drain like the one after the body" and "A timer that `beforeAll` left is
still dropped when the first test ends"; and
[ADR 0393](0393-a-test-that-waits-while-timers-spend-the-limit-fails-alone.md)'s "the file's own are left to the next
drain". It extends the mark that
[ADR 0418](0418-what-a-failing-test-hook-left-pending-stays-until-the-hooks-that-follow.md) gives a hook's timers to a
test's function. Their other decisions stand.
**Related:** [#3961](https://github.com/frostney/GocciaScript/issues/3961),
[Testing API: Without fake timers](../testing-api.md#without-fake-timers)

## Context

The drain after a test's body ran every pending timer and dropped the rest. A hook's timers were among them, though the
hook's teardown had not run:

- An `afterEach` that waits for the next tick of an interval its `beforeEach` started failed, for the interval was
  gone. So did an `afterAll` with its `beforeAll`'s, and every test after the first that waits for an interval of
  `beforeAll` or of the file.
- A timeout that `beforeEach` sets as a watchdog, for `afterEach` to clear, fired at the end of each test: the drain
  moves the virtual clock to every pending timeout. The test failed though it was fast.
- A `beforeAll` that polls with a chain of timeouts spent the timer limit in the first test's drain.

Vitest 4.1.10 drops nothing before the file's end: whatever starts a timer, it goes on through every later test, hook
and suite.

## Decision

- **A timer lasts until what started it is over.** One of a test's function, its `beforeEach` and `afterEach` hooks,
  their cleanups or its `onTestFinished` callbacks ends with the test, one of a suite's `beforeAll` or `afterAll` or
  of their cleanups with the suite, and one of the file's own code or of a `describe` function with the file. A timer
  that a timer's callback or a promise reaction starts belongs with what started that.
- **A drain waits only for timeouts of what is over by then:** after the test's function for the function's, at the
  end of the test for those of the whole test, and at the end of a nested suite for its hooks'. The timers of others
  run with them in due order, and so does a timeout that is due already. The clock is not moved to a timeout of
  something else for its own sake, so a watchdog of a hook does not fire.
- **What is over by then can start more timeouts from the callbacks that the drain runs.** One due no later than the
  last timeout that was queued when the drain began runs in due order too. One due later runs unless a timeout of
  something else comes first. A chain of them that has to stop there goes on when a later wait or drain moves the
  clock. So one that never ends passes no watchdog.
- **The last two drains drop the intervals of what they are for,** and what is left of its timeouts once the drain has
  spent the timer limit. The drain after the function leaves its intervals to the teardown. No drain drops what others
  started.
- **A nested suite always ends with such a drain**, when one of its hooks threw too. The file's own hooks leave their
  timers to the drain after the report, as before.
- **A test that times out, that nothing can settle, or whose timers spend the timer limit loses its function's
  timers** before its teardown, under `--test-timeout` too. Its hooks' timers stay for the teardown.

Not chosen:

- **Ending a hook's chain with the timeouts that were queued.** A teardown that takes two timeouts would never end,
  and a later hook that awaits it would wait for good.
- **Running a chain to its end whatever comes first.** The clock would go as far as 10,000 steps of it take, past the
  watchdogs of the suites around it.
- **Keeping every timer to the end of the file, as Vitest does.** There, real time ends the file. Here the clock jumps
  to the next timer, so a test's leftover interval would tick through every later wait and spend its limit.
- **Leaving out the drain after the test's function.** ADR 0113 has a test's own timeouts run before the test ends,
  and suites rely on an exception or an expectation in one.

## Consequences

- A watchdog that a test's own function sets for its `onTestFinished` callback or an `afterEach` to clear still fires,
  as it runs with the function's timeouts.
- A chain of timeouts that never ends still costs the drain that ends it the timer limit, unless something else's
  timeout stops it first. It then goes on through later tests, as in Vitest, and an exception of it fails the file,
  not the test. It has used up the time until that timeout, so a teardown that waits can still reach a watchdog.
- The timers that `beforeAll` or the file left tick whenever a later test waits, and count toward that test's limit.
- A timeout that `beforeAll` leaves runs when the clock reaches it, at the latest at the end of its suite, instead of
  with the first test. When it throws, the file fails for it, as before.
- A timeout of the file's own code that a `describe` function starts runs while the suites are collected, as before.
- Under fake timers nothing changes: their queue is the suite's.
