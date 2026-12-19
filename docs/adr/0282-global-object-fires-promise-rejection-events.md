# The global object fires unhandledrejection and rejectionhandled, and a canceled unhandledrejection does not fail the run

**Date:** 2026-12-19
**Area:** `runtime`, `cli`, `testing`
**Refines:** [ADR 0124](0124-unhandled-rejections-fail-the-run.md): a promise still rejected with no handler fails the
run, or the test runner's unit, only when no `unhandledrejection` listener canceled its event.
**Completes:** [ADR 0260](0260-global-object-is-an-eventtarget-and-reports-exceptions.md), which left the promise
rejection events out.
**Related:** [Fetch — The global object's promise rejection events](../built-ins-fetch.md#the-global-objects-promise-rejection-events),
[Errors — Unhandled promise rejections](../errors.md#unhandled-promise-rejections),
[#2633](https://github.com/frostney/GocciaScript/issues/2633)

## Context

ADR 0124 made a promise left rejected with no handler fail the run, and the test runner fail the unit that left it.
ADR 0260 made the global object an `EventTarget` with HTML's error reporting, but the global object fired no
`unhandledrejection` or `rejectionhandled` events, and `PromiseRejectionEvent`, `onunhandledrejection` and
`onrejectionhandled` did not exist. Code written for workers and browsers listens to `unhandledrejection` on the global
scope to log, count or handle such a promise, and testharness.js listens to it to fail a file that leaves one.

WinterTC's Minimum Common Web API (Ecma, 2025 snapshot) lists `PromiseRejectionEvent` (§ 5.1) and
`globalThis.onunhandledrejection` and `globalThis.onrejectionhandled` (§ 5.2), and § 6 asks a web-interoperable runtime
to follow HTML's HostPromiseRejectionTracker, "firing the error, unhandledrejection and rejectionhandled events on the
global object".

HTML (Living Standard, 19 Dec 2026):

- § 8.1.6.4 HostPromiseRejectionTracker: on "reject" the promise is appended to the global's about-to-be-notified
  rejected promises list. On "handle", a promise still in that list is removed from it; one in the global's outstanding
  rejected promises weak set is removed from the set, and a task fires `rejectionhandled` at the global.
- § 8.1.7.3 "perform a microtask checkpoint" ends with "notify about rejected promises" (§ 8.1.4.7): the list is taken
  and emptied, and a task, for each promise in it that still has no handler, fires a cancelable `unhandledrejection`
  at the global; when it is not canceled "the user agent may report p.[[PromiseResult]] to a developer console", and a
  promise still without a handler joins the outstanding set.

ES2026 § 27.2.1.9 (clause `sec-host-promise-rejection-tracker`) leaves the tracking to the host; GocciaScript's
engine already calls it as ADR 0124 describes. Deno follows the same WinterTC section: it fires `unhandledrejection` at
the global and ends the process when no listener called `preventDefault()`.

## Decision

- `PromiseRejectionEvent` is a runtime global, an `Event` with `promise` and `reason`. Its constructor takes a type
  and a required `PromiseRejectionEventInit` whose required `promise` is an object, as HTML's IDL has it.
- The engine keeps HTML's two collections for the host: the about-to-be-notified list, and the outstanding set as a
  flag on each promise. Each microtask checkpoint the event loop makes after a task (a timer, a fetch, embedder work,
  an `Atomics.waitAsync` settlement) ends by notifying about what the list holds, and runs that notification, and
  each `rejectionhandled`, as a task of its own with a checkpoint after it. The
  notification fires a trusted, cancelable `PromiseRejectionEvent` named `unhandledrejection` at the global object for
  each promise that still has no handler; a promise handled later fires a trusted `rejectionhandled`.
- The developer console's report is the run's failure. A promise still rejected with no handler when the run has
  nothing left to do fails the run as ADR 0124 decided, unless the `unhandledrejection` fired for it was canceled. The
  failure stays at the end of the run rather than at the notification, so a handler attached in a later task still
  handles the rejection, fires `rejectionhandled`, and the run passes, as a browser's console withdraws such a report.
- The test runner notifies about what a unit left before it decides, at the end of each test and hook list, and,
  for the file's top level and describe bodies, before the first test runs: a unit that ends without a task in
  between would otherwise be decided before its `unhandledrejection` fired. While a rejection waits to be notified
  about, it notifies only once the unit's jobs are drained, as a checkpoint does, so a handler they attach fires
  nothing; with none waiting it drains nothing, so units decide as before. It runs the notification task by task and
  lets the jobs each queues run before the next, as the event loop's checkpoint does, so a listener's exception, a
  rejection it makes and a handler it attaches from a job count for that unit. A canceled one does not fail the
  unit.
- `onunhandledrejection` and `onrejectionhandled` are event handler attributes of the global object (HTML § 8.1.8.1),
  own accessors as `onerror` is: the handler is called with the event, and a return value of `false` cancels it.
- Nothing is made when the global object has no listener for the event's type, so a rejection costs a run without
  listeners no event object, and the deferred build of the event classes (ADR 0269) is not forced by it.
- The REPL keeps reporting a rejection nothing handled and goes on; an `unhandledrejection` listener a line added
  stays on the global object and can cancel a later line's report. `GocciaScriptLoaderBare` has no global events and
  is unchanged. The test262 runner, which ignores rejections (ADR 0124), has none either.

## Considered options

- **Fail the run at the notification**, as Deno and Node's default mode do, rather than at the end of the run. Rejected:
  it would break ADR 0124's promise that a handler attached before the run ends handles the rejection, which scripts
  and tests rely on (a `.catch` attached from a later task), for no gain in what HTML specifies; HTML only lets a user
  agent report to a console there.
- **Fire the events only when the run ends.** Rejected: listeners would see the events at none of the times HTML gives,
  and `rejectionhandled` could not follow `unhandledrejection` within a run.

## Consequences

- `addEventListener("unhandledrejection", (e) => e.preventDefault())` keeps a script's or a test's unhandled
  rejections from failing it, as it does in a worker or in Deno.
- The web-platform-tests adapter cancels each `unhandledrejection` once testharness.js has seen it, as it cancels each
  `error` (ADR 0260): before completion such a rejection makes the file's harness status ERROR, as in a browser, rather
  than failing the runner test that left it, and after completion it changes nothing, as a browser only writes it to
  its console. None of the committed web-platform-tests suites tests the events
  themselves: WPT's promise rejection tests are HTML pages and a dedicated-worker page that needs `MessageChannel`.
- `Object.keys(globalThis)` is unchanged; `PromiseRejectionEvent` joins `Goccia.runtimeGlobals`.
