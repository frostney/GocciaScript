# A collection drops a register's old value while its instruction runs

**Date:** 2026-12-29
**Area:** `gc`, `vm`, `jit`
**Related:** [Garbage Collector](../garbage-collector.md#collections), [ADR 0394](0394-a-collection-keeps-only-the-registers-a-frame-still-reads.md) (refined), [ADR 0385](0385-a-discarded-expression-leaves-no-value-it-made-in-a-register.md), [#3733](https://github.com/frostney/GocciaScript/issues/3733)

## Context

[ADR 0394](0394-a-collection-keeps-only-the-registers-a-frame-still-reads.md) makes a collection keep only the
registers a frame may still read. For the instruction that is running it kept the registers the instruction writes too,
since a few write a register and allocate afterwards. The register then still holds the value being replaced, which
nothing reads again: in `for (const _ of turns) { const joined = text + "!"; }` the last turn's string. Under
`--max-memory` the join was refused on every second turn although it fits alone.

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
- **Marked:** arithmetic, comparison and conversion (a property key's included), `!`, `typeof`, `in`, `instanceof` and
  `delete`, property, element, private, `super`, `with`, import binding and global reads, a method read's function (not its
  receiver, which it writes first), object, array, closure and regular expression literals, a private name's creation,
  `import()` and `import.meta`, the intrinsics, a `for…of` or `for…in` head and the step of a synchronous iterator or an
  asynchronous iterator's `next` call.
- **Not marked:** calls, whose registers are the callee's; `await`, `yield` and `yield*`, which a resumption writes; an
  asynchronous iterator's head; and most instructions that write only sometimes, the read of a compound assignment to a
  `super` property among them. A write of a value that takes no allocation needs no mark.
- **A frame that goes on from the instruction its PC names allocates no cell before that instruction does.** The row
  then leaves out what the instruction before it has just written. Entering and leaving compiled code or a region, a
  deoptimization and a compiled generator's bail are such moments, and none of them allocates one. Two others do:
  - A generator resumed at a `yield*` runs that instruction again with the PC on it, and its resumption can allocate, so
    the row before a `yield*` keeps every write.
  - A loop's back edge that finds the memory limit spent makes the `RangeError` with the PC on the loop's head. It
    throws, so only handlers read the frame: the row has what the handlers that cover the head read.
- **A closure's captures are rooted apart from its register.** The new closure's capture array was kept in the closure's
  own register while the captured variables were opened. `XFastClosure` now holds it as a temporary root, and is the one
  implementation of `opClosure` for every tier; the interpreter had a copy.

## Consequences

- A loop that gives a binding a new value by one of the marked instructions needs memory for one value at a time, in
  every tier and for code loaded from a bytecode file. That holds for a binding whose register is not one ADR 0394
  always keeps: a parameter, a Script's global `let`, `const` or `class`, a module's exported binding, or a register a
  closure of the function captures still holds the old value. A captured register is kept for the whole function, so a
  loop's binding that shares it is held too.
- A new instruction starts as `W`. It takes `WLast` once every tier is known to write the register after its last
  allocation or call. A change that makes a tier write earlier has to take the mark away. `--gc-stress` turns a wrong
  mark into an `undefined` result: `live-registers-across-collections.js` runs marked instructions that give a string, a
  BigInt or an object under it in each tier, but has no case for `import()`, `import.meta`, an import binding, the
  intrinsics, a converted property key or a private name's creation, whose register is always captured. A number or a
  boolean is no pointer, so no collection clears it.
- The values ADR 0394 lists as outliving their use still do, but for its first one: that now holds only for the
  instructions that are not marked.
