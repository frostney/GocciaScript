# A collection drops a register's old value while its instruction runs

**Date:** 2026-12-29
**Area:** `gc`, `vm`, `jit`
**Related:** [Garbage Collector](../garbage-collector.md#collections), [ADR 0394](0394-a-collection-keeps-only-the-registers-a-frame-still-reads.md) (refined), [ADR 0385](0385-a-discarded-expression-leaves-no-value-it-made-in-a-register.md), [#3733](https://github.com/frostney/GocciaScript/issues/3733)

## Context

[ADR 0394](0394-a-collection-keeps-only-the-registers-a-frame-still-reads.md) makes a collection keep only the
registers a frame may still read. For the instruction that is running it kept the registers the instruction writes too,
since a few write a register and allocate afterwards. The register then still holds the value being replaced, which
nothing reads again: in `for (const _ of turns) { const joined = text + "!"; }` the last turn's string. Under
`--max-memory` the join was refused on every turn although it fits alone.

Leaving a write out is right only when the instruction writes the register after the last point where a collection can
run, in the interpreter, FastLoop, the baseline JIT with its helpers, and the optimizing tier. Otherwise the collection
clears the new value. Two ways to get there:

- **Clear the register before the instruction allocates.** An instruction that throws leaves the old value for the
  handler (`try { value = f.x; } catch { use(value); }`), and one that reads its own target (`s = s + "!"`) needs it.
  Every tier would also pay for a store on every such instruction.
- **Tell the collector which writes come last.** It costs nothing while no collection runs, and the liveness already
  knows what the instruction and its handlers read.

## Decision

This refines [ADR 0394](0394-a-collection-keeps-only-the-registers-a-frame-still-reads.md).

- **`GCInsRegs` marks the writes that are an instruction's last step** (`WLast`, `Goccia.GCLive.inc`), and a frame's row
  leaves such a register out while the instruction runs. The row still names it when the instruction reads it, when a
  handler that covers the instruction reads it, when it is one of the registers that always count as read, and, for an
  iterator's step, when it is read where a finished iterator jumps to: that step writes no item.
- **Marked:** arithmetic, comparison and conversion, `in`, `instanceof` and `delete`, property, element, private,
  `super`, `with` and global reads, a method read's function (not its receiver, which it writes first), object, array,
  closure and regular expression literals, `import()` and `import.meta`, the intrinsics, a `for…of` or `for…in` head and
  the step of a synchronous iterator or an asynchronous iterator's `next` call.
- **Not marked:** calls, whose registers are the callee's; `await`, `yield` and `yield*`, which a resumption writes; an
  asynchronous iterator's head; and the instructions that write only sometimes. A write of a value that takes no
  allocation needs no mark.
- **The row before a `yield*` keeps every write.** A generator resumed at a `yield*` runs that instruction again with
  the frame's PC on it, and its restored registers include what the instruction before it wrote.
- **A closure's captures are rooted apart from its register.** The interpreter kept the new closure's capture array in
  the closure's own register while it opened the captured variables. `XFastClosure` now holds it as a temporary root,
  and is the one implementation of `opClosure` for every tier.

## Consequences

- A loop that gives a binding a new value by one of the marked instructions needs memory for one value at a time, in
  every tier and for code loaded from a bytecode file.
- A new instruction starts as `W`. It takes `WLast` once every tier is known to write the register after its last
  allocation or call. A change that makes a tier write earlier has to take the mark away. `--gc-stress` turns a wrong
  mark into an `undefined` result; `live-registers-across-collections.js` runs the marked kinds under it in each tier.
- The values ADR 0394 lists as outliving their use still do, but for its first one: that now holds only for the
  instructions that are not marked.
