# A test that waits while its timers spend the timer limit fails alone

**Date:** 2026-12-27
**Area:** `testing`, `engine`
**Refines:** [ADR 0347](0347-a-run-fires-at-most-10-000-of-the-virtual-timers-started-since-its-first.md)'s "Under a
test runner, a test that waits while its timers spend the budget fails with that error: alone when it runs under a
deadline of its own (`--test-timeout`), otherwise with its file". Its other decisions stand.
**Related:** [#3694](https://github.com/frostney/GocciaScript/issues/3694),
[#3675](https://github.com/frostney/GocciaScript/issues/3675),
[Testing API: Without fake timers](../testing-api.md#without-fake-timers)

## Context

A test that starts a `setInterval` and then waits on a promise nothing settles keeps the event loop busy: the interval
is always due. The check that fails a test nothing can settle (#3675) waits for an idle loop, so it never fired. The
interval spent the timer limit instead, whose error was thrown as an uncaught one, and the whole file failed with it,
the tests after the waiting one unrun. That happened under `--test-timeout` too, since no real time passes between
virtual timers and the test's deadline was never reached.

Vitest 4.1.10 fails such a test at its timeout and runs the next one.

## Decision

- **The limit ends the wait, not the run.** When the timers spend the limit while a test, its `beforeEach` hooks or a
  suite's callback waits, the event loop hands the limit's error to that wait, as it tells a wait that nothing can
  settle (`Goccia.HostAPI` `TimerBudgetStalls`). The test fails alone with the limit's error, with `--test-timeout` or
  without it; a suite's callback aborts its suite ([ADR 0392](0392-describe-callbacks-run-after-the-file-and-an-async-one-is-awaited.md)).
- **The timers the test started go with it**, so its interval neither fires in the next test's time nor spends its
  budget. The timers the file's own code started, an interval say, are not dropped with them but left to the drains,
  which drop what is left after a test's hooks or the next test, as after any test. Under `--test-timeout` a chain
  of timers that are no interval meets the limit inside the test's own deadline instead, which ends the test with
  the limit's error as ADR 0347 has it, every timer with it.
- **A wait outside the tests and the suites' callbacks is as ADR 0347 has it**: a test file's top-level `await` that
  waits while timers spend the limit still fails the file with the limit's error.

Not chosen:

- **Failing the file, as before, without `--test-timeout`.** One test would hide every result after it, and the report
  would name the file, not the test that waited.
- **Leaving the test's own timers queued.** Its interval would go on in the next test, and spend that test's budget.

## Consequences

- A test that awaits an interval's ticks and finishes passes as before: the limit is reached only by a wait that
  outlasts 10,000 timers.
