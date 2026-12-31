# A collection that the system refuses memory leaves young cells where they are

**Date:** 2026-12-31
**Area:** `engine`, `garbage collector`, `embedding`
**Related:** [#4029](https://github.com/frostney/GocciaScript/issues/4029),
[#4026](https://github.com/frostney/GocciaScript/issues/4026)

## Context

A collection needs memory itself: pages to move young cells to, and lists of the cells it still has to scan, of the old
cells that point to young ones and of what waits for a weak collection's key. When the system refused it, the
exception left the collection where it was. Some cells had moved, others had not, and the engine went on as if the
collection still ran. The run ended as out of memory, as it should, but the next run in the same engine read wrong
values, without an error.

Taking the memory beforehand is no way out: a minor collection may move the whole nursery, 8 MiB, and nobody knows how
much of it lives before it has run.

## Decision

**A collection always goes to its end, whatever it is refused. What it cannot do, it leaves for a later one.**

- **No page for a young cell:** the cell stays in the nursery, marked, and is scanned like one that moved. The nursery
  then does not start over: new cells go behind those that are there. The collection raises `EOutOfMemory` at its end,
  where the heap is whole again, and the run ends.
- **No room on a list:** the collection notes that a list is not complete and finds the missing cells by looking at every
  cell instead. That costs time and no memory. It holds for the gray stack, for the remembered set, whose cells the next
  minor collection looks for, and for the keys that weak collections wait for: then every entry stays, and a later
  collection drops what nothing uses.
- **Work after the marking** (retired shapes, compiled patterns, the host's objects, gaps in a weak table) either uses
  memory that was taken when its list grew, or is left for the next collection.
- **No room to work out which registers a frame still needs, or to rebuild the JIT's table of shapes that held doubles:**
  the collection keeps every register of that frame, and the table starts over. The JIT, which asks about registers
  too, then counts them as not kept, since a later collection can have the memory to clear them.
- Once a minor collection has been refused a page, it does not ask for another.
- An engine that is collected while it waits, for another one under the same memory limit, keeps its state as that
  collection left it. The refusal is not the other engine's: its own limit says whether it goes on.

`scripts/engine/collection-no-memory-test.pas` holds this. Its memory manager refuses each of a collection's allocations
in turn, one for each engine, and checks every value of the script and the host after it. Then it refuses everything
from that allocation on, through the next run's first collection.

Alternatives considered:

- **End the engine.** The host would lose every value it holds over a shortage that may be over a moment later.
- **Undo the collection.** Moved cells would have to move back, which needs a record of what pointed to them.
- **A second memory reserve for the collector.** It would be as large as the nursery and would count for every engine.

## Consequences

- A collection that is refused nothing takes the same path as before. A young cell's flags are looked at once more as it
  moves.
- The nursery can hold cells that lived through a collection. `GCYoungKept` says so to the hooks that keep lists of young
  cells.
- A hook that runs in a collection must not let `EOutOfMemory` out: the collection would stop halfway, as before.
