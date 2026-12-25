# The test runner gives a timer's exception to the hook, test or file that was running

**Date:** 2026-12-25
**Area:** `testing`
**Refines:** [ADR 0214](0214-a-timer-callbacks-exception-outside-a-test-runner-fails-the-run.md)'s "the queue parks the
exception as ADR 0113 describes", and the drains
[ADR 0259](0259-idle-drains-run-intervals-while-another-timer-is-pending.md) names; their other decisions stand.
**Related:** [Testing API](../testing-api.md#without-fake-timers),
[#3544](https://github.com/frostney/GocciaScript/issues/3544)

## Context

The queue keeps the first exception a timer callback throws, and the test runner read it at one place only: the drain
after a test's body. An exception thrown while the file loaded or while a hook waited stayed there until the next
test's body had ended, and failed that test. After the file's last hook nothing read it, and the file passed. A timer
that `afterEach` left without waiting for it ran inside the next test for the same reason.

## Decision

- **Each unit takes its own.** What a timer throws while `beforeAll` or `afterAll` waits fails that hook, and what one
  throws while the file loads is a suite error, "Uncaught exception outside a test", as a queued job's is.
- **`afterEach` and `onTestFinished` are part of their test.** Once they have run, the timers they left run on a drain
  like the one after the body, before the next test starts, and one that throws fails the test.
- **A nested suite's `afterAll` drains too,** because tests can follow it. The file's own `afterAll` does not: what it
  leaves runs after the report, as before.
- **Each of these drains has a budget of its own**
  ([ADR 0347](0347-a-run-fires-at-most-10-000-of-the-virtual-timers-started-since-its-first.md)), as the one after the body.
- **`beforeAll` does not drain.** What it starts, an interval for instance, is there for the tests, so a timer it
  leaves runs with the first test after it and fails that test when it throws.
- **A hook that fails gives up the timers it left,** as before.

## Consequences

- A teardown whose timer throws fails its own test or file. Suites that passed with such a teardown fail now.
- An interval or a timer that `afterEach` starts for the next test no longer reaches it; `beforeEach` is the place
  for that.
