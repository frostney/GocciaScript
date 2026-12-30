# The memory limit counts a refusal by what the script still holds

**Date:** 2026-12-29
**Area:** `gc`, `engine`
**Supersedes:** in [ADR 0210](0210-a-refused-reservation-counts-toward-the-memory-limits-end.md) and
[ADR 0185](0185-g2-refuses-memory-at-the-next-safe-point.md), how a refusal is compared with the one before it and
which collection resets the count; the eight refusals, which refusals count and the errors stand.
**Related:** [Garbage Collector](../garbage-collector.md#the-row-of-refusals),
[#3915](https://github.com/frostney/GocciaScript/issues/3915)

## Context

A script that catches every refusal of the memory limit and keeps what it holds must end at the eighth in a row.
ADR 0210 counts a refusal when its collection left no less than the last refusal's did, and resets the count at any
other collection that ends within the limit and leaves less.

Both figures come from inside the built-in that was refused, so they include what it holds itself: a buffer, a
half-built result. Measured with 24 calls that a script repeats while it keeps the heap near a limit of 16 and 32 MiB:

- With `Goccia.gc()` in the `catch`, 23 of the 24 ran on for ever. The collection finds the built-in's memory gone, or
  only the small function the call was made in, and that is less.
- Without it, 11 ran on, `map`, `concat`, `JSON.parse`, `split`, `structuredClone` and `console.log` among them: a
  built-in that allocates cells collects on its way to the next refusal, before it holds much.
- Two built-ins refused in turn left more and less in turn, and each time it was less the count began again.

ADR 0210's text says that `Goccia.gc()` in the `catch`, "which frees nothing, does not undo the row". Its rule could
not tell what the script freed from what a built-in did.

A program that embeds the engine and charges its own memory had one more way out. The refused reservation is kept in a
variable of the thread until the error reaches the script, and the next reservation that fits clears it. A callback
that made a string or bytes for the script before it let the error out gave the script its `RangeError` and counted
nothing. One that handled the refusal itself left it behind for a later error to count.

Five answers were weighed:

- **Leave the count alone at every collection between refusals.** A script that builds a list, is refused, drops it and
  starts again has let go of everything, and would end at the eighth round.
- **Reset only when the refused request would fit now.** Once the built-in's own memory is gone its last small step
  always fits, so the row would never end; and a script that gives back a little at each refusal would end.
- **Tell a built-in's memory from the script's while marking.** Every native would have to say what it holds, in the
  heap and outside it, and one that did not would bring the defect back.
- **Measure after the built-in has returned, and compare the totals.** Nothing has to be declared, at the price of one
  more full collection for a refusal, which has just run one. But a total says little about small amounts: the closure
  that each round makes and drops is as large as a cache's small entry. A floor of 4 KiB under what counts as letting go
  keeps the closure out and ends a cache of 100-byte entries that evicts one at each refusal, though each of its requests
  is then met.
- **Measure there, and follow which cells die.** The closure was made since the last refusal; the entry had been held at
  several.

## Decision

The last one.

- **What the script holds is measured where the refusal's error reaches one of its frames**, in the interpreter's one
  place for a thrown error, before any handler runs. The built-ins in between are gone, and the frame still has what
  the script was building, so a list it fills in the `try` counts as held. An error that leaves a callback goes on
  through the built-in that called it, so it is measured again at the next frame outside, up to eight times and
  where it is caught.
- **The engine's own JavaScript is a built-in.** `console.log`, `toArray` of an iterator and others run as JavaScript
  frames, which the error would end anyway. They are ended before the measurement, with what they were building. The
  registers of the call that threw go too, where those frames and the call's arguments were.
- **A refusal that reaches no frame is measured before the next job starts.** One that only rejects a promise, such as a
  refused `fetch`'s or a reaction's that is itself a built-in, has left its built-in by then. The callback that hears of
  it runs after that, so what the callback lets go of counts.
- **That collection marks the cells the script holds.** Two more bits for each cell of a heap page count the refusals it was
  held at, up to three. They are made at the first refusal and dropped with the run. A sweep adds up the marked cells
  that die. The error of a refusal is left out at the first three marks, with its message and stack: each refusal makes
  one, and a script that keeps the last one lets go of the one before.
- **A new row starts when what died is at least what the last request lacked**: that request, or another like it, could
  have been met. Cells held at three refusals or longer count whatever their size. Younger ones, and shared buffers,
  whose age is not known, count from 1 KiB on. A script that holds more than before, and more than the limit, has let go
  of nothing: a list that grows drops its old elements each time.
- **At a safe point any amount may have been enough.** The heap is measured there only when a collection runs, so how far
  it is over the limit is mostly what was allocated since the collection before, not what the request lacked.
- **It also starts one when the script holds less than at every refusal of the row before it**, by however little.
  Compared with the least and not with the last, built-ins that are called with different temporaries cannot undo the
  row in turn. A refusal measured at more than one frame is compared at each with those measured as often.
- **Less than at each of the last three refusals starts one too**, when some of what died had been held at three. A
  script that keeps an error from the row's first refusals on holds that much more from then, which can hide a queue
  that gives up one entry at a time from the row's least. Three, so that an error text of two or three lengths in turn
  is not taken for progress.
- **A refusal while code compiles is a refusal like any other.** `new Function`, `ShadowRealm.prototype.evaluate`
  and the first call of a function compile regular expressions, which reserve memory. A refused one was a `SyntaxError`
  in the first two, and counted in none; it is the limit's `RangeError` now.
- **Every other refusal is one more, and the eighth ends the run where it is measured**, not inside the built-in. One
  that a built-in keeps to itself, so that it was never measured when the next comes, is one more as well.
- **A host's refusal travels in its exception.** `EHeapExternalMemoryLimit` carries what was refused, and by which engine's
  heap; the thread's variable is cleared when it is raised. The handle layer counts it when it turns the exception into
  the script's error. A host that throws an error of its own instead counts it with `CountHostRefusal`.
- **A row belongs to one run of one engine.** It is part of the engine's state, which moves with it when another engine
  runs on the same thread, and the next run starts without it.

## Consequences

- The eighth refusal in a row ends the run whichever built-in refuses, with and without `Goccia.gc()`, with the JIT on
  and off, through a promise or a callback, and when two built-ins take turns, which may take one refusal more.
  `scripts/test-cli.ts` has cases for each, for scripts that let go, and for caches with entries of 100 bytes, 1 KiB
  and 3 KiB that evict one at each refusal.
- **The memory limit is not the end of every loop.** A script runs on when it makes 1 KiB or more itself in each round
  and drops it, or drops anything, however small, that it had held at three refusals. What it holds does not tell it from
  a cache that evicts and refills. That covers a list it builds in the `try`, an array literal of a call's arguments that
  is still being filled, a short log of the last messages, and the promises of several async functions awaited together,
  or of `Array.fromAsync`. It also covers an ordinary retry loop, `for (const attempt of [1, 2, 3])` around the refused
  call: its array and iterator live for three refusals. At a safe point this is always so; a refused reservation must
  also find that what was dropped covers what it lacked, so the same loop around `join` ends. Such a script's memory
  stays within the limit, and the time and instruction limits end it.
- A script that at each refusal swaps an old entry for a new one, and lacked more than the entry's size, ends at the
  eighth. One that only lets go runs on, by however little.
- A refusal costs one more full collection, and one more again for each built-in with a script callback that its error
  passes. Measured on x86-64 Linux: 0.47 ms before and 1.02 ms after with 20,000 objects held, 6.3 ms and 13.3 ms with
  200,000, and 21.7 ms and 75.8 ms with those through six nested callbacks. A thrown error that is no refusal tests one
  flag.
- The marks take at most 4 KiB for each 256 KiB of heap from the first refusal to the end of the run, and nothing before.
- A host's refused charge counts whatever its callback did before it let the error out. One that the callback handles
  counts nothing, then or later. A value that the engine refuses to make for the callback is a refusal like any other,
  and counts even when the callback drops the error.
