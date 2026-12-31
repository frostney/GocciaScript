# A promise the host holds is not reported as unhandled

**Date:** 2026-12-31
**Area:** `embedding`, `runtime`
**Refines:** [ADR 0125](0125-unhandled-rejection-hook.md): which rejections a host is told of, and when.
**Related:** [#4076](https://github.com/frostney/GocciaScript/issues/4076),
[#823](https://github.com/frostney/GocciaScript/issues/823),
[ADR 0359](0359-pending-work-in-steps.md),
[Embedding: Promises and Pointers](../embedding.md#promises-and-pointers)

## Context

A host asks what became of a promise with `PromiseResult` (`goccia_promise_result` in the library), and asking counts as
handling a rejection. The host was told of unhandled rejections at the end of each microtask checkpoint, inside the
entry that rejected the promise, so it was told of every failure before it could ask. A host that awaits an async
function and logs unhandled rejections logged each failure twice. The report has only the reason, so the host could not
match the two.

## Decision

- **A promise that a handle holds is not unhandled yet.** Neither `OnUnhandledRejection` nor `FailOnUnhandledRejection`
  sees it while a handle holds it. The result that an entry is about to give as a handle counts as held, and so does
  what its script threw, since the checkpoint runs before the host has the handle. What a promise callback threw, or a
  module that waits failed with, counts as held until `RunPending` returns it.
- **Asking handles the rejection.** Letting go of the last handle without asking makes it an unhandled one: the host is
  told at the next checkpoint, in the engine's next entry. Another thread may let go of a handle, so letting go tells
  of nothing itself. `HasPending` is true until the host was told, so a host that runs until nothing is left hears of
  it.
- **A result that the host drops is held by nobody.** The library knows from a NULL `result` before the call runs, and
  the host is told inside that call.
- **The script's `unhandledrejection` event is as it was.** It fires at the checkpoint, whoever holds the promise, and a
  listener that cancels it keeps the host from being told. The two were separate steps already
  ([ADR 0282](0282-global-object-fires-promise-rejection-events.md)).
- **A limit or a stop drops the rejections of what it ends**, but not that of a promise that the host holds, or that it
  got from an earlier entry and let go of. The same goes for a `Run` that fails.
- **Freeing an engine tells of nothing.** It runs no script and calls no other callback about what was left. A host that
  wants to hear of the last promises it let go of runs its pending work once more before, without waiting.
- **`Run` with `FailOnUnhandledRejection` fails on its own result too.** Its result would only be a handle if it had not
  failed, and the run after it must not fail for it. A `Run` that fails otherwise gives no result either, and
  `OnUnhandledRejection` is told of it.

## Considered options

- **Pass the promise to the callback**, so that a host can match the two reports. Every host would have to do that, and
  a callback that fails the call would still do so for a failure that the host handles.
- **Tell at the end of each entry**, once the result has its handle. It is no simpler, since the promises of earlier
  entries that settle in a later one need the same look at the handles, and it moves the report behind work that an
  error of the callback ends today.
- **Say in the documentation that a script has to handle each promise.** The host then needs a function in the script
  for every call.

## Consequences

- A host that keeps every result and never asks hears of nothing until it lets go of them.
- `OnUnhandledRejection` was in releases before this. A Pascal host that keeps results as handles is told later than
  before, or not at all when it asks. One that lets go of a result and frees the engine at once no longer hears of it.
- `Run` with `FailOnUnhandledRejection` can fail for a promise of an earlier entry, when the host held it past that
  entry and let go of it since.
- A held promise stays in the list of rejections, and each checkpoint asks whether it is still held, so a host that keeps
  10,000 of them unasked adds about 0.1 ms to each entry. The promise's field for its reactions, which is free once
  it is rejected, remembers the slot of the handle, and a flag says whether the promise ever had one. All handles are
  searched only at the first checkpoint after the rejection, from the one found last, and for a promise that had
  several. A promise that the host let go of before it was rejected costs one whole search: about 13 µs beside 10,000
  handles.
- A rejection that the host was not told of, because its own callback raised an exception for one before it, is told in
  the next entry. It used to be forgotten.
