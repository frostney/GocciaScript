# The test runner gives a timer's exception to the hook, test or file that started the timer

**Date:** 2026-12-25
**Area:** `testing`
**Refines:** [ADR 0214](0214-a-timer-callbacks-exception-outside-a-test-runner-fails-the-run.md)'s "keep failing the test
that scheduled the timer", and the drains
[ADR 0259](0259-idle-drains-run-intervals-while-another-timer-is-pending.md) and
[ADR 0347](0347-a-run-fires-at-most-10-000-of-the-virtual-timers-started-since-its-first.md) name; their other decisions
stand.
**Related:** [Testing API](../testing-api.md#without-fake-timers),
[#3544](https://github.com/frostney/GocciaScript/issues/3544)

## Context

The queue keeps the first exception a timer callback throws, and the test runner read it at one place only: the drain
after a test's body. An exception thrown while the file loaded or while a hook waited stayed there until the next
test's body had ended, and failed that test. After the file's last hook nothing read it, and the file passed. A timer
that `afterEach` left without waiting for it ran inside the next test for the same reason.

## Decision

- **An exception goes to what started the timer:** the `beforeAll` or `afterAll` hooks, the test, or the loading file
  that ran at that time, whatever waits when the timer fires. A timer that another timer's callback starts belongs with
  that one. One that a promise reaction starts belongs to what runs then, as a rejection a reaction leaves does.
- **One that no hook or test can take any more fails the file.** `beforeAll` does not drain, so the timers it leaves run
  with the first test after it, as before, and so does an interval the file's own code leaves. When one throws there,
  the hook has ended and the test did not start it, so it is a suite error, "Uncaught exception outside a test", once
  for a timer and those its callbacks started. The first exception thrown while the file loads is one too.
- **`afterEach` and `onTestFinished` are part of their test.** Once they have run, the timers they left run on a drain
  like the one after the body, before the next test starts, and one that throws fails the test.
- **A nested suite's `afterAll` drains too,** because tests can follow it. The file's own `afterAll` does not: what it
  leaves runs after the report, as before.
- **Each of these drains has a budget of its own,** as the one after the body.
- **A hook that throws or rejects gives up the timers it left,** as before. An `onTestFinished` callback that does
  gives up every timer and job the test's hooks have left by then.

## Consequences

- A teardown whose timer throws fails its own test or file. Suites that passed with such a teardown fail now.
- No test and no hook fails for a timer that an earlier hook, test or the loading file started, or that such a timer's
  callback started. The report of one that `beforeAll` left names no hook.
- A timer that `beforeAll` left is still dropped when the first test ends, as a leftover of that test is.
- An interval or a timer that `afterEach` starts for the next test no longer reaches it; `beforeEach` is the place
  for that.
