# A describe callback is called once the file's own code has run, and one that returns a promise is awaited

**Date:** 2026-12-27
**Area:** `testing`
**Refines:** [ADR 0286](0286-a-test-under-a-deadline-is-entered-as-a-job-of-the-file-s-event-loop.md)'s "A describe
callback is still called where `describe` is": the callback is now called later, still through the same native under
`--describe-timeout`. Its other decisions stand.
**Related:** [#3673](https://github.com/frostney/GocciaScript/issues/3673),
[#1278](https://github.com/frostney/GocciaScript/issues/1278),
[Testing API: Test file structure](../testing-api.md#test-file-structure)

## Context

`describe` called its callback where it was called, with the suite current while the callback ran. A callback that
awaited lost its suite at the first `await`: the tests it registered after it were registered when the job ran, under
whichever suite was current then, usually the file's root, and the report put them after the file's later tests.

Vitest 4.1.10 collects a file differently, which was run rather than recalled. `describe` registers the suite and keeps
its callback. Once the file's own code has run, the collector calls each callback in the order the suites were
registered, a nested suite's once its parent's callback has finished, and awaits each callback's result before it calls
the next. So the tests a callback registers after an `await` are its suite's, and the report lists every test in
registration order.

`--describe-timeout` ended the file when a callback met it, although `--help` says it "aborts the suite and continues"
(#1278).

## Decision

- **A suite's callback is called by the collection that starts the run**, once the file's own code and the jobs and
  timers its load ran have run, in Vitest's order. One suite is collected at a time, so the current suite stays right
  across an `await`. A callback that returns an object or a function is awaited before the next one is called; one
  that returns anything else but queued jobs is awaited for one turn, as Vitest's `await fn()` gives those jobs while
  the suite is current; one that queued none is not, so a file whose callbacks are synchronous is collected in one
  synchronous pass.
- **The work the callbacks leave runs before the first test**: the jobs they queued, then the fetch tasks and timers
  they started. An interval stays, as one the file's own code started does. A suite that work registers is collected
  in turn, and so on until a pass calls no callback. Vitest runs a callback's timers on the real clock, before or after
  the first test as their delays fall, and does not collect a suite one registers after the collection: here they run,
  and their suites are collected, before the first test, as what the file's load left ran while it loaded.
- **A callback that throws, or whose promise rejects, fails the file** and none of it runs, as a callback that threw
  did before and as Vitest discards the file. A job a callback queued that throws fails the file too, but the rest of
  what the callbacks left still runs before the first test, as Vitest runs the rest of the jobs; while the file
  loaded, such a job dropped it.
- **A callback that waits on work that never comes, or that `--describe-timeout` ends, aborts its suite**: its tests do
  not run, a suite error names it and fails the file on every `runTests()`, and the rest of the file runs, with the
  whole timer limit (an exception a timer of the suite threw is reported first). Vitest has no describe timeout and
  waits for ever on such a callback; `--help` says the timeout "aborts the suite and continues", and a callback that
  never settles is treated alike. A file that awaits its own `runTests()` while it loads gets the same: once nothing
  is left, the load's loop goes on as the runner's own pass does while a unit of that run waits (`RunToEnd` in
  `Goccia.Embed`), so such a suite, or a test that waits that way, no longer fails the whole file.
- **A `test` or `describe` registered once the tests run is refused**, since it could never run: inside a test or its
  `beforeEach` hook with Vitest's message, elsewhere with one that says why. Vitest ignores the second kind. A hook
  registered inside a test is accepted as before, as Vitest accepts it.

Not chosen:

- **Calling the callback where `describe` is and carrying the suite across its `await` in an async context**, as
  [ADR 0112](0112-native-async-local-storage.md)'s async-local storage carries a value. The tests would land in their
  suite, but the callbacks' code would run in another order than Vitest's: before the file's later top-level code, and
  interleaved where two callbacks await. A file that logs or counts there would differ between the two runners.
- **Awaiting a callback where `describe` is called.** `describe` returns nothing a file awaits, so the file's own code
  would go on while the callback waits, which is the defect itself.

## Consequences

- A callback reads the file's bindings when the collection calls it, so a `const` declared after the `describe` call
  is initialized by then, and top-level code no longer sees what a callback set, as under Vitest.
- A timer the file's own code started fires before the callbacks are called, since the file's load runs it. Under
  Vitest it fires after them: its collector calls them once the module's jobs have run, before a timer's turn. Matching
  that would mean collecting from inside the load's event loop, before its first timer.
- The collection is part of the run, so the run's duration (`Test Duration`, `runTests`' `duration`) now includes the
  callbacks, which the file's load counted before. The test report keeps its fields: a separate collection time would
  add one to the report `goccia --test` prints and an embedder reads.
- An aborted callback that resumes later, on a promise another suite's callback awaits say, still registers what it
  calls then, into the suite being collected: nothing of the aborted one is left to tell it apart.
- `--describe-timeout` does not time the rest of a callback's wait once that wait has run an interval, as
  `--test-timeout` does not a test's; the file's `--timeout` still ends it.
- A file's `runTests()` that is not awaited closes registration until it settles, so a `test` the file calls after it
  throws, or, while an `async` callback is collected, lands in that callback's suite. A second `runTests()` while a
  run goes on starts once that run has ended.
- The collection is a pass over the suites in the run itself. A file of synchronous callbacks takes as long to collect
  as before, measured on 9,000 suites.
