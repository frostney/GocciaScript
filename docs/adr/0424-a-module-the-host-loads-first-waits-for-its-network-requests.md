# A module the host loads before the entry waits for its network requests

**Date:** 2026-12-29
**Area:** `runtime`, `modules`
**Refines:** [ADR 0284](0284-a-data-urls-fetch-response-comes-in-a-fetch-task.md)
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

- While such a module is still evaluating, the host waits for every request in flight, whoever answers it: the
  network, a fetch transport or a fetch function. The wait is the event loop's own (`FetchPump`), so a signal's
  deadline, the step's time limit and a stop request end it as they end a script's.
- An embedder's host work is pumped during that wait, because a transport's or a fetch function's answer can come
  from it. Host work alone, with no request in flight, is not waited for.
- Timers, `Atomics.waitAsync` waits and `FinalizationRegistry` cleanups stay the entry's. Running them would run the
  entry's virtual clock before the entry, and an interval would never let the load end.
- A module still waiting when no request can bring anything more fails with `did not finish evaluating`, as before.

## Consequences

- The file a script can `import()` for its fetched exports works as a globals module or a manifest too.
- A module that never settles, and leaves a request in flight, fails once that request ends, not at once. An engine
  without a time limit waits as long as the request does, as it does for a script.
- A fetch function that needs a timer to answer cannot answer such a module.
