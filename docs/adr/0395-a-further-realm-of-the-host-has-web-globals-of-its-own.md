# A further realm of the host has web globals of its own

**Date:** 2026-12-27
**Area:** `engine`, `runtime`, `embedding`
**Related:** [ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md),
[ADR 0269](0269-the-web-platform-is-set-up-on-its-first-use.md),
[Raw engine values — Further realms](../raw-values.md#further-realms)

## Context

An embedder that runs documents beside each other in one engine, as a browser runs a page and its frames, needs a global
object for each: scripts of one document find their own `Array`, `URL` and `Response`, and what one changes on them does
not reach the other. `CreateRealm` makes such a realm, but only with the language's intrinsics. The host's preludes run in
the host's own realm, so `URL`, `TextDecoder`, `DOMException`, `structuredClone`, `console`, `performance`, events, `Blob`
and `Response` were missing. Copying the first realm's classes into another realm gives its scripts the first realm's
prototypes to change.

## Decision

`CreateHostRealm(R)` (`Goccia.HostAPI`) makes a realm and runs the host's web preludes in it.

- **The classes are the realm's own; their internal slots are shared.** A `Blob` of one realm is a `Blob` to another's
  `Response`, as a prelude's private names are the same in every realm.
- **No timers, `fetch` or `Goccia` object.** The engine has one queue of timers and one of requests, which settle through
  the first realm's functions. The embedder decides what those globals do in a further realm and defines them itself.
  `AbortSignal.timeout` works, since it waits in the engine's timers without a global.
- **Rejected promises stay the engine's.** Its one list reports to the first realm's events, as it does for a `ShadowRealm`'s.
  A further realm therefore has no `onunhandledrejection` or `onrejectionhandled`, which nothing would call.
- **Not for a bare host.** Its first realm has no web globals, so a further one would have more than it.
- **Only when asked for.** A realm that `CreateRealm` makes for a `ShadowRealm`, a config's module or the conformance host
  stays as it was.
- **A set-up, not a script's work.** It runs as a deferred build does (`RunSetup`): no instruction is charged, the
  deadline waits, and the memory limit is held back until it ends. A realm that then does not fit is dropped again and the
  call throws the limit's `RangeError`. Without that check realms made one after another passed the limit unseen, since
  the limit is met where the heap collects. The templates of its preludes stay with the engine, so once one was refused
  the next is set up only when there is room for as much as that one took.

Not chosen:

- **The host's globals in every new realm.** A `ShadowRealm` would gain globals its specification leaves to the host, and
  every one would pay for them.
- **Timers and `fetch` per realm.** Each needs a queue of its own in the event loop, and an embedder with documents has
  its own rules for both, such as which document a request comes from.

## Consequences

- A further realm costs about 1 MiB at first, half of it the layouts of its objects, and is not freed before its engine. There
  can be 127 of them.
- A web prelude runs more than once in an engine. State that belongs to the engine, as `fetch.js`'s settle function does,
  is registered by the first realm only (`shared.furtherRealm`), and a further realm's natives leave it as it is.
