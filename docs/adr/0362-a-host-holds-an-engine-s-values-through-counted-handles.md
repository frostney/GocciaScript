# A host holds an engine's values through counted handles

**Date:** 2026-12-26
**Area:** `engine`, `embedding`
**Related:** [Values](../embedding.md#values), [Raw engine values](../raw-values.md),
[ADR 0198](0198-an-abort-handle-belongs-to-the-next-run.md), [ADR 0359](0359-pending-work-in-steps.md),
[#2053](https://github.com/frostney/GocciaScript/issues/2053), [#823](https://github.com/frostney/GocciaScript/issues/823),
[#864](https://github.com/frostney/GocciaScript/issues/864), [#3513](https://github.com/frostney/GocciaScript/issues/3513)

**Refined by [ADR 0387](0387-a-thread-holds-several-engines-and-a-call-makes-its-own-current.md):** a thread can have several engines. A use of a handle makes its engine current, and a use
through another engine of the same thread is refused as `gvsOtherEngine`.

## Context

A host got a script's values as text, or worked on the engine's own `TValue`. A `TValue` is a word that is right until
the next allocation: a collection moves what is young and frees what no root holds. A host therefore had to know the
root stack, and a mistake read freed or foreign memory, often much later. Nothing checked that a value belonged to the
engine it was used with, or that the calling thread was that engine's. A script function that a host called between two
runs had no limits.

The C interface (#864) needs an answer to all of that before it can exist, because its callers are written in languages
whose runtimes hold references for as long as they like and drop them on any thread.

## Decision

`Goccia.Handles` gives a host counted handles, and `TGocciaEngine.Values` is the way to them.

- **A handle is three numbers**: the engine's, a slot's in that engine's table, and the turn of the slot it was given
  for. It is a record of 16 bytes that a C caller can pass by value. A slot counts its holds. When the last one goes the
  slot begins its next turn, so a stale handle never names what the slot holds next. A slot that has used up its turns is
  not given again.
- **Slots never move and outlive the engine.** The table grows in blocks, and lives as long as the host's
  `IGocciaValues`. So a late use can be answered at all, and another thread can release while the engine's thread takes.
  Taking and releasing touch one slot each, whatever the number held.
- **Every build checks every use.** Another thread's use, one after the engine ended, a released handle and another
  engine's each have a status of their own, with fixed numbers a C caller can rely on. The check is a few comparisons.
  The engine itself knows its thread: its methods, its settings that reach the engine's state and its end refuse another
  one.
- **Release works from any thread.** It lowers the count and begins the slot's next turn at once, by one
  compare-and-swap, so a double release is an error on whichever thread it happens. The slot goes on a list that the
  engine's thread takes over. It uses one of them for each handle it takes, however many wait, and its next collection
  empties the rest. After the engine ended a release does nothing: a finalizer that comes late has done nothing wrong.
- **A scope releases what was taken in it**, unless the host keeps a hold of its own or hands one handle on as it closes
  the scope. A host function's call is such a scope, and the function can close none around it. Closing a scope closes the
  ones inside it.
- **Errors are exceptions**, because every Pascal caller has them and forgets fewer of them than Boolean results. One
  class carries the status, and for a script's exception a handle on what was thrown. The C interface turns them into
  statuses.
- **A use that can run script is an entry.** A getter, a `valueOf` or a trap is the script's code, so from outside an
  entry such a use arms the limits, runs the promise callbacks that are ready and drops the work of an aborted one, as
  `TGocciaEngine.Call` does. Inside an entry it is part of that entry. A captured abort handle stops it, before
  anything runs when the request is already there, and stays for the entry it was captured for, since a host captures it
  before it makes that entry's arguments. A use that only allocates is bound by the memory limit alone. While a test
  file's limits are its suites', they bind the uses too, and a request that stops a use there stops the suites. A limit
  that ended what a use ran is the use's error, though the script answered: an async function answers with a promise.
- **An exception of the host's own travels as an abort.** The engine keeps the exception, ends the script as a stop
  request does, and raises it again from the call of the host's that ran the script. So no `catch` or `finally` sees it,
  each built-in it passes undoes what it had begun, a promise it passes stays pending, and a module whose evaluation it
  ended loads again when it is next imported. A host's function may catch what another one raised through script between
  them, and go on. `OnConsole` is treated in the same way.
- **A host's function has data and a clean-up.** The clean-up runs once. It never runs inside a collection, where the
  engine's values cannot be used: it waits for the next use or the end of an entry, and for the engine's end at the
  latest. It may release handles and use nothing else of the engine, so that nothing the host did not ask for runs between
  an entry's end and its report.
- **The collector looks at the table through `HostRootScanner`**, which was there and unused. A minor collection visits
  the slots that were given a young value since the last one, and no other, because it moves nothing else. An engine
  without handles pays one look at a threadvar in each collection.

The raw routines stay for the built-ins and for hosts that need them, on [a page of their own](../raw-values.md).

## Alternatives

- **A list of roots that the host owns** (each handle a node linked into it) also has a constant cost, but a stale node
  is freed memory, which is what a handle has to detect.
- **An interface object for each value** releases itself in Pascal, but costs an allocation and an atomic count on every
  copy, and a C caller cannot pass it by value.
- **Checks in development builds only** would leave a production host with the errors that are hardest to find.
- **Letting a Pascal exception unwind the engine's own frames** needs a `try` around everything those frames change (the
  arrays a `join` is in, a sort's comparator, a proxy's depth), now and in every built-in to come. An abort already has a
  way back through all of them.
- **Queueing a release from another thread whole**, and lowering the count later, would report a double release from
  there on a thread that did not make it.

## Consequences

- Whether the calling thread's engine is a table's own is one comparison with a piece of engine state, which goes with
  the engine's other state when several engines share a thread (#3513). Nothing in the interface assumes one engine for
  each thread.
- A value held is not collected, so a host that forgets a release keeps it until the engine ends. `HeldCount` finds it.
- A use from outside an entry costs an entry: some hundred nanoseconds, more with a time limit. A host that reads many
  properties at once reads them in a function of its own, or takes `ToJSON` or `ToBytes`.
