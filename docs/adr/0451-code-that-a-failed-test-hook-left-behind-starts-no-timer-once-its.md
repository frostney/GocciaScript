# Code that a failed test hook left behind starts no timer once its teardown has run

**Date:** 2027-01-01
**Area:** `testing`
**Issue:** [#4121](https://github.com/frostney/GocciaScript/issues/4121)
**Related:** extends [ADR 0418](0418-what-a-failing-test-hook-left-pending-stays-until-the-hooks-that-follow.md)

## Context

ADR 0418 drops the timers of a failed hook once its teardown has run, "so none reaches the next test or suite". That
took the timers queued by then. A promise reaction or an `await` that the hook left waiting can still go on later, when
another test settles what it waits for, and start a new timer. That timer ran in the other test, and failed it when its
callback threw.

Vitest 4.1.10 drops nothing. It runs the callback, lets the test pass and reports the error for the run.

## Decision

- **A failed hook's mark says that the hook is over** once nothing follows it: at once without a teardown, after the
  teardown and its drain otherwise. A timer started under such a mark gets its id and is not queued, also when the
  test that runs then has installed fake timers.
- **It holds for every kind of hook**: `beforeAll`, `beforeEach`, `afterEach`, `afterAll`, `onTestFinished` callbacks
  and returned cleanups. A `beforeEach` hook that the test's deadline ended has failed too.
- **Only for failed hooks.** Code that a passed hook left behind starts its timers as before. When what the hooks of a
  suite left behind fails them, an unhandled rejection say, it may be any one's, so all of them count as failed, as they
  do for the timers queued by then.
- **A test run has no mark of its own.** When such code calls `runTests()`, the describe bodies of that run start their
  timers.

Not chosen: cancelling the code itself. Dropping jobs by their hook would leave promises of passed hooks unsettled.

## Consequences

- An `await` in such code that only its own new timer would settle never goes on.
- Only timers are held back. Such code can still throw or reject in a later test, which fails then.
- A `fetch` that such code starts with `AbortSignal.timeout()` still ends at that time, and the signal aborts then: it is
  the request's own limit, without which the later test could wait for as long as the server takes.
