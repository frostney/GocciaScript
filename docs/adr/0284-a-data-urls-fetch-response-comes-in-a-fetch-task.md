# A data: URL's fetch response comes in a fetch task the event loop runs before it waits on host work

**Date:** 2026-12-19
**Area:** `runtime`
**Related:** [ADR 0113](0113-deterministic-virtual-timer-queue.md), [ADR 0195](0195-the-event-loop-pumps-embedder-host-work-in-bounded-turns.md),
[Fetch — data: URLs](../built-ins-fetch.md#data-urls), [Architecture — the event loop](../architecture.md#synchronous-microtask-queue),
[#2645](https://github.com/frostney/GocciaScript/issues/2645), [#2652](https://github.com/frostney/GocciaScript/issues/2652)

## Context

`fetch()` of a `data:` URL is answered without the network (#2645). It delivered its response in a microtask queued
at the call, so the code after `fetch()` could abort it only until its first `await`: a signal aborted after
`await null` no longer rejected the promise.

WHATWG Fetch delivers every response in a task. Fetch response handover "queue[s] a fetch task given fetchParams's
task destination to run fetchParams's process response given response", and to queue a fetch task is to "queue a
global task on the networking task source". The `fetch()` method's process response is what resolves its promise, so
the response comes after the caller's microtasks, every one they queue included, and an abort before that task runs
rejects the promise with the signal's reason. HTML's event loop takes the next task from "one such task queue, chosen
in an implementation-defined manner" (§ 8.1.7.3), so the standard does not order the networking task source against
the timer task source.

The timers' host task queue (`shared.timers.hostTasks`, served by `fireNext`) was no place for it:
`RunEventLoopIn` waits for the network requests in flight, for `Atomics.waitAsync` waits and for embedder work before
it reaches the timers (ADR 0113, ADR 0195), so a response that is ready at once would have waited on unrelated
requests.

## Decision

- A request answered without the network, a `data:` URL's, delivers its response from a **fetch task**: the fetch
  prelude keeps the tasks in a queue it registers with `Goccia.Fetch` (`fetchRegister`'s third argument), and the
  event loop runs them one at a time, each followed by the microtasks it queued.
- The event loop runs a waiting fetch task at the start of each turn, after the microtasks (and the re-arming of the
  intervals that ran) and before any other task source: embedder work, `Atomics.waitAsync` waits, FinalizationRegistry
  cleanups, network fetches and timers. Every wait in the loop returns to the start of the turn once a fetch task is
  queued, the waits of `Atomics.waitAsync` included; an embedder pump that runs script itself returns after its
  bounded wait (ADR 0195). So it waits on no network request or other host work, and like a network fetch that has
  finished it comes before the timers.
- The order of timers against host work stays as ADR 0113 has it: while a network request or another host wait is
  outstanding, no timer moves the virtual clock, whether or not fetch tasks ran meanwhile.
- A run that fails or is aborted drops the fetch tasks it left, as it drops its requests, and a test unit that fails
  drops them with its queued jobs and timers, so none of them runs in the next unit.
- The test runner keeps a test's fetch tasks with that test, as it keeps its timers: after the body, the timer drain
  (`drainTest`) first runs the fetch tasks waiting, through a task queued behind them, so it waits on no network
  request; a test that times out drops the fetch tasks it queued, as it lets go of its requests.
- A module the host evaluates before its entry (a `--globals` module) settles its top-level await through the
  microtasks and the fetch tasks, so it can still await a `data:` fetch (`ModuleHostTaskHook`).

## Consequences

- The abort a script makes after yielding to the microtasks reaches a `data:` request, as it does in a browser.
- A zero-delay timer started before a `data:` fetch runs after its response. The standard leaves that order to the
  implementation; this one is deterministic and is the order a finished network fetch already had.
- An unbounded chain of `data:` fetches, each made from the last one's response, holds up every other task source
  until it ends: embedder work, `Atomics.waitAsync` waits, FinalizationRegistry cleanups, network answers and timers.
  An unbounded chain of network fetches already holds up timers.
- The fetch tasks are a networking task source the event loop serves; a later response answered without the network
  (a `blob:` URL, say) can take the same queue.
