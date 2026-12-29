# A module the host loads before the entry waits for its network requests

**Date:** 2026-12-29
**Area:** `runtime`, `modules`
**Refines:** [ADR 0284](0284-a-data-urls-fetch-response-comes-in-a-fetch-task.md), [ADR 0198](0198-an-abort-handle-belongs-to-the-next-run.md)
**Related:** [ADR 0113](0113-deterministic-virtual-timer-queue.md), [ADR 0195](0195-the-event-loop-pumps-embedder-host-work-in-bounded-turns.md),
[ADR 0367](0367-every-step-before-the-entry-runs-under-the-runs-limits.md), [ADR 0411](0411-a-function-of-the-host-s-answers-fetch-on-the-engine-s-thread.md),
[Virtual modules](../virtual-modules.md#requests-at-the-top-level), [#3917](https://github.com/frostney/GocciaScript/issues/3917)

## Context

A globals module, a JavaScript or TypeScript manifest and a host environment module are evaluated before the entry,
outside the event loop. ADR 0284 let their top-level `await` settle through the microtasks and the fetch tasks, which
answer a `data:` URL. A network request is neither, so a module that awaited one failed with `did not finish
evaluating` while the request was in flight, although a script could import the same file. A manifest is where a host
names its modules, and one that can await a request can map names to modules it fetches.

## Decision

- While such a module is still evaluating, the host waits for the requests made since its load began, whoever answers
  them: the network, a fetch transport or a fetch function. The wait is the event loop's own (`FetchPump`), so a
  signal's deadline and the step's time limit end it as they end a script's.
- A request that an earlier step left under way is not waited for, so a module that awaits nothing cannot hold up or
  cancel it. Its answer may still arrive, and be delivered, during a wait for the module's own.
- A captured abort handle stops a step that loads modules, as it stops a use of `Values`, and stays for the entry it was
  captured for. Before, only the stop request of an outer engine reached a set-up step.
- An embedder's host work is pumped during that wait, because a transport's or a fetch function's answer can come
  from it. Host work alone, with no request in flight, is not waited for.
- Timers, `Atomics.waitAsync` waits and `FinalizationRegistry` cleanups stay the entry's. Running them would run the
  entry's virtual clock before the entry, and an interval would never let the load end.
- A manifest that a host function loads during a run does not wait. It is a part of that run, which would stand still
  inside a script's call.
- A module still waiting when no request can bring anything more fails with `did not finish evaluating`, as before.

## Consequences

- The file a script can `import()` for its fetched exports works as a globals module or a manifest too.
- A globals module or manifest that a config names still has no `fetch`: it runs in a realm without the web APIs.
- A module that never settles, and leaves a request in flight, fails once that request ends, not at once. An engine
  without a time limit waits as long as the request does, as it does for a script.
- A fetch function that needs a timer, an `Atomics.waitAsync` wait or a request that an earlier step made to answer
  cannot answer such a module.
- No `unhandledrejection` event fires during the wait, as none does while such a module's microtasks run.
