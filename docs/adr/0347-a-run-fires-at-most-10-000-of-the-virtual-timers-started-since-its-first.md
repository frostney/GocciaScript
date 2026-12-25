# A run fires at most 10,000 of the virtual timers started since its first one

**Date:** 2026-12-25
**Area:** `runtime`, `engine`, `testing`
**Refines:** [ADR 0113](0113-deterministic-virtual-timer-queue.md)'s "A self-rescheduling timer cannot hang the run":
whose budget its 10,000 timers are, which timers count and what spending them does. Its other decisions stand.
**Related:** [ADR 0214](0214-a-timer-callbacks-exception-outside-a-test-runner-fails-the-run.md),
[ADR 0259](0259-idle-drains-run-intervals-while-another-timer-is-pending.md),
[Errors](../errors.md#the-timer-limit), [#3509](https://github.com/frostney/GocciaScript/issues/3509),
[#3515](https://github.com/frostney/GocciaScript/issues/3515)

## Context

No time passes between virtual timers, so a timer that starts another one, or an interval, can keep the event loop
going for good. `prelude/timers.js` therefore counted the timers it fired down from 10,000 and stopped at zero.

That count belonged to the engine and only the test runner's drain after a test body set it back. On an engine a host
keeps, such as `GocciaREPL`'s or an embedder's, the 10,001st timer never fired, and neither did any later one, for the
rest of the engine's life. Nothing said so: `Run` returned `Ok`, and a timer a later run started just did not fire. A
Module or a test that waited for such a timer failed with "await: Promise did not settle" or "the test suites did not
finish", although ADR 0113 wanted a wait that spends the budget to say so.

The count also took in timers that cannot go on for good. A script that leaves 10,001 timers waiting, an
`AbortSignal.timeout` for each request for example, lost the last one, though each fires once.

## Decision

Johannes decided on 2026-12-25 ("Agreed") that the budget is refilled for each run, and that a run that spends it ends
with an error that names the limit.

- **Each run has the whole budget.** `StartRunTimers` in `Goccia.HostAPI` marks where one starts: `Run` and
  `RunArtifact`, the tests of a loaded file, and its benchmarks. Each test has its own too, `beforeEach` hooks included.
  So does the drain after its body, which counted every timer it ran before, and so do the hooks from there to the next
  test.
- **What costs is a timer started, or an interval started again, since the run's first timer fired.** What already
  waited then is finite, and each fires once at no cost, an interval's first tick included. So the budget bounds what
  can go on for good, and a script that only leaves many timers waiting does not newly fail.
- **A run that needs one timer more fails** with an uncaught `Error` that starts with "Timer limit reached: 10000
  timers". As after any uncaught error, the work still pending goes with the run, and the next run starts anew.
- **Under a test runner,** a test that waits while its timers spend the budget fails with that error: alone when it runs
  under a deadline of its own (`--test-timeout`), otherwise with its file. So does a test file whose top-level `await`
  still waits.
- **Where nothing waits, a test file's timers are left alone or dropped as before.** Once a file has loaded, what the
  load did not reach stays queued and goes on with the tests. The drain after a test body, and the one after the
  report, drop what they do not reach, as ADR 0113 and ADR 0259 have them. A test that its own deadline ends now drops
  its timers as well, with an exception one of them threw: they reached the next test, although ADR 0113 has none cross
  that boundary. A timer the drain after the report leaves ends with the file's tests: a later run on the engine, which
  now has a budget for it, would have fired it.

One function, `spend` in `prelude/timers.js`, decides what a timer costs. A mode in which a host paces the timers in
real time (#3515) has nothing to bound there, because time does pass between its timers.

## Alternatives

- **Count every timer a run fires.** It is simpler to say, but turns 10,001 waiting timers from a silent loss into a
  failed run, although nothing about them is endless.
- **No limit, and leave endless timers to the host's `TimeoutMs`.** A host that sets no timeout would hang on an
  uncleared chain, and a test file's drains, which end by the limit, would too.

## Consequences

- An embedder's `Run`, the REPL and `GocciaRunner` report an endless chain as an error, where they ended the run without
  a word before. A host that relied on that sees a failed run.
- A long-lived engine's timers keep firing however many it has fired.
- The event loop finds the next real timer in a heap ordered by due time instead of looking at every timer that waits,
  because a run now fires all of them: looking at each, 50,000 waiting timers took a minute and a half.
