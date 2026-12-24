# A clone's arena is kept for the next clone of its image

**Date:** 2026-12-24
**Area:** `engine`, `embedding`
**Refines:** [ADR 0274](0274-engine-clone-from-a-verified-image.md), "An arena goes back when its last block is freed":
on Linux, up to eight emptied arenas are now kept. ADR 0274's other decisions stand.
**Related:** [#3427](https://github.com/frostney/GocciaScript/issues/3427),
[Embedding: Engine Templates](../embedding.md#engine-templates)

## Context

A clone copies its image into an arena, a range of fresh pages, and the pages go back to the system when the engine
has ended. The system maps and zeroes a fresh page when it is first written, so each clone paid for every page of its
copy, and for the nursery its script filled, one fault at a time.

An embedder's run that prints one line from a cloned engine, one after another on an 8-core x86_64 Linux machine
(medians of seven rounds of three seconds, builds turn about, 24 December 2026):

| Build | Elapsed in the run | Processor time, user and system | Page faults |
|---|---|---|---|
| `main` | 5.75 ms | 2.45 + 3.90 ms | 1,031 |
| `main` with the arenas kept | 3.52 ms | 2.22 + 1.89 ms | 370 |

## Decision

- **An emptied arena is kept with its pages.** When the last block of a clone's arena is freed, the arena waits for the
  next clone of the same image (`RetireSlot`, `TakeKeptSlot` in `Goccia.Clone`) instead of being released.
- **A clone in a kept arena starts from the same bytes as one in a fresh arena.** `Clone` copies the image's nonzero
  runs, as before, and zeroes what lies between them (`ZeroGap`). A stretch of 64 KB or more goes back to the system,
  which hands out zeros again; one the system does not take back is filled with zeros.
- **Of the nursery's free room, a kept arena holds 256 KB.** A short script uses no more. The rest goes back to the
  system when the arena is kept, and the 256 KB are zeroed with the other gaps when the next clone takes it.
- **At most eight arenas are kept in a process.** One that would be the ninth is released, as all were before.
- **Only on Linux.** The gain was measured there, and one `madvise` call gives a range of pages back and leaves zeros.
  On macOS that call does not promise zeros, so a kept arena would have to hold every page of the nursery its clones
  used, or map the range anew. Arenas are released there as before.
- **A freed image keeps nothing.** `TEngineImage.Destroy` releases its kept arenas. An arena whose clone still runs is
  released when that clone ends.
- **Runs of the image end at 512 zero bytes, not at 32.** A shorter gap costs less to copy than to end one run and begin
  the next.

## Consequences

- On Linux, a process holds the pages of up to eight emptied arenas, about 2 MB each for an engine with its host
  installed.
- What a script left in its engine's arena stays in the process until the next clone of the image starts there, or
  until the image is freed. The same is true of memory freed to the ordinary heap, which a built engine uses. No script
  can read it, because the next clone's copy and zeros cover the whole arena.
- `scripts/engine/engine-image-test.pas` runs in CI on Linux. It makes clones one after another on one thread: each must
  take the arena the one before it left, start from an arena that hashes the same as the first clone's fresh one, and
  print what the first one printed. An image freed while its clone runs must keep no arena, nine clones alive at once
  must leave eight, and a clone must not take an arena another image keeps.
