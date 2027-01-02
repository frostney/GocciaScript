# What a failing test hook left pending stays until the hooks that follow it have run, and a hook nothing can settle fails alone

**Date:** 2026-12-29
**Area:** `testing`
**Refines:** [ADR 0353](0353-the-test-runner-gives-a-timer-s-exception-to-the-hook-test-or-file-that.md)'s "A hook that
throws or rejects gives up the timers it left, as before. An `onTestFinished` callback that does gives up every timer and
job the test's hooks have left by then", and
[ADR 0393](0393-a-test-that-waits-while-timers-spend-the-limit-fails-alone.md)'s "The limit ends the wait, not the run",
which it extends to every hook. Their other decisions stand.
**Extended by:** [ADR 0451](0451-code-that-a-failed-test-hook-left-behind-starts-no-timer-once-its.md), for timers that a failed hook's code starts later
**Related:** [#3842](https://github.com/frostney/GocciaScript/issues/3842),
[#3843](https://github.com/frostney/GocciaScript/issues/3843),
[Testing API: Lifecycle hooks](../testing-api.md#lifecycle-hooks)

## Context

As in Vitest 4.1.10, a suite's `afterAll` hooks run after its `beforeAll` failed, and a test's `afterEach` hooks and
`onTestFinished` callbacks after one of its hooks failed. Such a teardown often awaits what the set-up started, a
server's start say. The runner dropped every pending timer and job as soon as a hook failed, those of earlier hooks and
of outer suites included, so nothing could settle that wait. A hook that nothing can settle stopped the file: one failed `beforeAll`
cost the results of every test in it, its own error included.

Vitest drops nothing when a hook fails, and ends a hook that never settles at its timeout, as a failure of that hook.

## Decision

- **A hook that fails gives up only what it started itself.** A timer belongs to the hook that started it, at once,
  after an `await` or from another timer's callback: the runner calls each hook with a mark in the async context, which
  promise reactions and timers keep. What an earlier hook or an outer suite started goes on, whenever its next step is
  queued.
- **It gives its timers up once the teardown has run.** While hooks, cleanups or `onTestFinished` callbacks of the same
  suite or test still follow, they stay for them. Those left after them, and after the drain that follows them, are
  dropped, so none reaches the next test or suite. What the hooks that passed left stays, as after any other hook.
- **With nothing to follow, it gives them up at once**, and when it threw before it returned, the jobs, fetch tasks and
  imports it queued go too, before any of them runs, as before. A hook that waited before it failed has had its jobs
  run, and what is queued then may be another hook's, so nothing else is dropped.
- **A test that fails by a rejection or a job it left drops nothing more.** It dropped every pending job and timer,
  those of the suites around it included.
- **A hook, cleanup or `onTestFinished` callback that nothing can settle fails as one that threw**, with
  `Hook did not finish: it waits on work that never comes`, and one that waits while timers spend the timer limit fails
  with the limit's error. The run goes on with what follows a hook that threw. A `beforeEach` hook that waits that way
  still fails its test as the test's own wait does.

Not chosen:

- **Telling work apart by when it was made.** While a failing hook waits, an earlier hook's promise chain queues its
  next step, which is then newer than the failing hook, and an outer `afterAll` that awaits the chain never ends.
- **Dropping the failing hook's timers before the teardown.** An async set-up that fails half-way is the one that
  started what its teardown awaits.
- **Keeping them for good, as Vitest does.** The next suite's tests would run a failed suite's timers.

## Consequences

- A timer of a failed hook can fire while the teardown runs. When it throws, it is reported as ADR 0353 has it: with the
  test it belongs to, or as "Uncaught exception outside a test" after a `beforeAll`.
- A hook of an outer or a later suite that awaits a timer of a failed hook fails, as one that nothing can settle, where
  Vitest's goes on.
- A file whose `beforeAll`, `afterAll`, `afterEach` or `onTestFinished` hook never settles still fails, and now reports
  its other tests.
