# A function of the host's answers fetch on the engine's thread

**Date:** 2026-12-28
**Area:** `runtime`, `embedding`
**Issue:** [#865](https://github.com/frostney/GocciaScript/issues/865)
**Related:** refines [ADR 0146](0146-embedder-fetch-transport.md); [ADR 0359](0359-pending-work-in-steps.md), [ADR 0380](0380-the-c-interface-is-generated-from-one-definition-and-has-its-own-number.md)

## Context

A host written in Pascal answers `fetch()` through a transport ([ADR 0146](0146-embedder-fetch-transport.md)),
an interface whose responder any thread may call. The C interface has no
interfaces and no thread but the engine's: `goccia_set_fetch` takes a function
value, which can be a function of the host's or of a script, and which may
answer with a promise.

Such a function is script. It cannot run inside `fetch()`, whose caller expects
a promise and no other effect, and it cannot run on a worker thread.

A transport also vouches for where its answer came from: the engine reports the
final address and does not judge it. That fits a host that replays recordings.
It does not fit a host whose HTTP client follows redirects by itself, because
the script then gets an answer from a place that its `net` capability refuses.

## Decision

**The function is asked when the engine's pending work runs**
(`TGocciaEngine.SetFetchFunction`, unit `Goccia.FetchHandler`). `fetch()` makes
every check it makes for a transport and queues the request. The next turn calls
the function with the request as an object, and its answer or its promise goes to
the request's responder. What a transport's answer has to meet, this one has to
meet as well. A request that waits for the function is pending work with no time
of its own, so a host sees that the engine waits for something from outside.

**The `net` capability judges the final address.** When the answer's `url` is not
the request's, the capability decides on it as it does for the fetch device, and
the script's `fetch()` rejects when it refuses. An answer without a `url` came
from the request's.

**A name that only `private` allows is refused before the function is called.**
That scope is for private addresses, and nothing in the engine sees the address
that the host's client connects to.

**A host asks the capability itself.** The engine does not see a redirect or an
address that the host's client meets on the way, and a host that matched names,
ports, methods, private ranges and denies by its own rules would sooner or later
allow what the engine refuses. `TGocciaEngine.NetAllows` and
`goccia_net_allows` answer for a URL, a method and an address, with the checks
the engine's own client makes and the rule for `private` above. It is for `net`
alone: the engine judges a file also by the module graph, and a library name
without a path by whether `ffi` is granted without a scope.

**The function gets a signal of its own.** It aborts when the script stops
waiting, and when a limit or a stop drops the engine's work. Then it aborts in
the next turn, because the entry that was stopped runs no more script.

**A failure is an ordinary network error.** What the function throws, or rejects
its promise with, becomes the `TypeError` that `fetch()` rejects with, with its
text in the message, as in `fetch failed: RangeError: no luck`. The script does
not get the host's own error object.

**Considered:**

- *A callback of its own in the C interface*, with the request in a struct and a function to answer it. It needs a second way to wait, to stop waiting and to hold bytes, all of which promises and values have.
- *Judging the final address for transports too.* Hosts that exist replay responses from addresses their capability set does not name. The interface that says otherwise is new.
- *Checking redirects one by one.* The engine does not see them. The host asks about each one with `goccia_net_allows`, and about each address.

## Consequences

- A host in any language answers `fetch()` with what it already uses for the script's other calls, and a script can answer it too.
- The judgement of the final address keeps the script from an answer it may not have, as long as the host has not yet made a value of it. The engine calls no `then` that a script changed, but it reads the properties an answer leaves out through the prototypes, which are the script's. A host that must keep such an answer secret checks the address first, and the interface says so.
- Nothing in the event loop may wait for these requests alone, because the function may need a timer or a promise callback first. Requests that wait for one of the 16 slots count the same way.
- The function runs on the engine's thread, so one that blocks holds up the script. A host with a slow client answers with a promise.
