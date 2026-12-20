# Under `--test-timeout` a test's body is entered as a job of the file's event loop

**Date:** 2026-12-20
**Area:** `engine`, `testing`
**Related:** [ADR 0285](0285-a-test-s-deadline-ends-by-stopping-its-timer-before-its-abort-is-cleared.md),
[#3031](https://github.com/frostney/GocciaScript/issues/3031),
[Engine: GocciaTestRunner](../engine/README.md#gocciatestrunner)

## Context

Under `--test-timeout` the test runner runs each test's body inside a native, `deadline.callWithin` (`Test_CallWithin`
in `Goccia.HostAPI`), under a deadline of its own. The native calls the body and then runs an event loop of its own
for the work the body waits for, so that a wait counts against the deadline.
[ADR 0285](0285-a-test-s-deadline-ends-by-stopping-its-timer-before-its-abort-is-cleared.md) has how that deadline
ends.

The testing library (`prelude/testing.js`) called the native from `runSuite`, the function that runs a suite's tests,
so `runSuite`'s frame stayed live below everything the native's loop ran. Without the option the file's own event loop
runs a test's jobs with no frame of the library live. A thread holds the frames of 200,000 nested calls (`FRAME_MAX`
in `Goccia.VM`), which is also the default bound, so the frame below took one nested call from that work. The nested
calls code could make, counted by a function that calls itself until the engine refuses the call:

| Where in a test | Default bound | With `--test-timeout=30000` | `--max-stack=1000` | With both |
|---|---|---|---|---|
| before its first `await` | 199,999 | 199,998 | 1,000 | 1,000 |
| after its first `await` | 200,000 | 199,999 | 1,000 | 999 |
| in a promise job it waits for | 200,000 | 199,999 | 1,000 | 999 |

How deep code could call depended on an option that is about time. The suite's own
`tests/language/modules/imported-module-stack-depth.js` passed without the option and failed with it
(`Expected 199999 to be 200000`), so the suite could not be run under a test deadline
([#3031](https://github.com/frostney/GocciaScript/issues/3031)).

## Decision

- **The library enters the native as a job.** `underDeadline` in `prelude/testing.js` queues the native, bound to its
  arguments, as a promise job of the file's event loop, and the library awaits that job's promise. Neither a bound
  function nor a native takes a frame, so no frame of the library is live below the native, and none below the work
  its loop runs for the test.
- **The body is called from one frame.** The native calls a function of the library that calls the body (`start`), as
  `runSuite` calls the body without the option. The code before a test's first `await`, a first `beforeEach` hook
  included, then counts the same as well.
- **The native hands its result over before it returns.** With a third argument, a function, `callWithin` calls it
  with its result (`['ok', value]`, `['threw', error]` or `['timeout']`) and returns what that function returns. A
  body the deadline ended leaves jobs, one of which reports the rejection of the promise the body returned, and the
  library, which awaits the job, goes on only after the jobs queued before the job returned. The library records the
  timeout inside that function, so `TIMEOUT after Nms` stays the test's first failure, the one a report keeps.
- **That function returns nothing.** A job's promise is resolved with what the job returns. Resolved with the result,
  an array, the promise would look up `then` on it and call a `then` a test left on `Array.prototype` or
  `Object.prototype`.
- **The job is queued without reading what a script can replace.** The library uses the `then` and the `bind` it
  captured when it was set up, on a fulfilled promise of its own whose own `constructor` is `undefined`. `then` takes
  the species of the promise it makes from that property, and for `undefined` the species is the default constructor
  (ES2026 §7.3.22 SpeciesConstructor(O, defaultConstructor), step 2), so nothing is read from
  `Promise.prototype.constructor` or `Promise[Symbol.species]`.
- **A describe callback is still called where `describe` is.** `--describe-timeout` bounds each describe callback
  through the same native, called directly, because the callback registers its tests before `describe` returns. What
  such a callback queues is outside this decision and as it was: a promise job it queues runs in the native's loop,
  before the rest of the file's top level, and can make 199,997 nested calls where it can make 200,000 without
  `--describe-timeout`.

## Consequences

- A test, its `beforeEach` hooks and the work they wait for can make as many nested calls under `--test-timeout` as
  without it. `scripts/test-cli-apps.ts` compares the counts at eight places (a test function that is not async, a
  test before and after its first `await`, a promise job and a timer callback the test waits for, the first
  `beforeEach` hook before and after its first `await`, and the second hook), at the default bound and under
  `--max-stack=1000`, and runs `imported-module-stack-depth.js` under the option.
- Under the option a test's body starts one job later, after the jobs queued before it.
- After a timeout, the jobs queued when the native returns run before the library goes on to the test's `afterEach`
  hooks; with the native called from `runSuite` the hooks ran first. A handler attached to the promise of the async
  function the deadline ended is such a job, and `scripts/test-cli-apps.ts` has a test whose `afterEach` records
  whether it has run. A job those jobs queue is behind the library in the queue: a handler on a promise one `async`
  function further out, which is rejected only by such a job, still runs after the first `afterEach` hook has
  started, as it did before.
- The library awaits one more promise for each test, and reads that promise's `constructor` as each of its awaits
  does. A test file that watches every property a script can replace sees that read and no other from the runner
  (`scripts/test-cli-apps.ts`, with `tests/built-ins/prelude-intrinsics/helpers/tripwire.js`), and files that leave a
  `then` on `Array.prototype` or `Object.prototype` pass with the option as without it.
- Each test takes two more jobs under the option: the one that enters the native, and the one that goes on after
  it. One file of 20,000 tests that do nothing, under `--test-timeout=30000`, took 128 to 152 ms before and 156 to
  180 ms after, 1.4 to 1.8 µs more for each test; with test functions that await once, 140 to 150 ms before and 167
  to 179 ms after. Without the option the times did not change (110 to 122 ms before, 106 to 120 ms after). These
  are the runner's test duration in seven runs of each build turn about, production builds on a desktop Mac (Apple
  silicon, 18 CPUs).
