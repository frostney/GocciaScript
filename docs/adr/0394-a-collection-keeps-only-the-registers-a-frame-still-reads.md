# A collection keeps only the registers a frame still reads

**Date:** 2026-12-27
**Area:** `gc`, `vm`, `jit`
**Related:** [Garbage Collector](../garbage-collector.md#collections), [ADR 0385](0385-a-discarded-expression-leaves-no-value-it-made-in-a-register.md), [ADR 0209](0209-a-collection-clears-the-dead-pointers-past-the-stack-top.md), [#3692](https://github.com/frostney/GocciaScript/issues/3692), [#3695](https://github.com/frostney/GocciaScript/issues/3695), [#3697](https://github.com/frostney/GocciaScript/issues/3697), [#3704](https://github.com/frostney/GocciaScript/issues/3704)

## Context

[ADR 0385](0385-a-discarded-expression-leaves-no-value-it-made-in-a-register.md) clears the registers a discarded
expression made values in, and lists the values that registers still kept after a script dropped them. Under
`--max-memory` the issues' programs had their next allocation refused in nearly every turn on `main`, in every
tier:

- an assignment's temporaries and a register that copied a binding ([#3692](https://github.com/frostney/GocciaScript/issues/3692));
- the registers a returned call used inside its caller's frame ([#3695](https://github.com/frostney/GocciaScript/issues/3695));
- the temporaries of a condition, an initializer or a `switch` head ([#3697](https://github.com/frostney/GocciaScript/issues/3697));
- the argument of a script function called through a bound `Function.prototype.call` that reads a native getter
  of it ([#3704](https://github.com/frostney/GocciaScript/issues/3704)).

Each value was traced to the register that holds it. They fall into four places:

- **`new` of a native or bound constructor.** `opNew` has the constructor in its A register, the `this` slot at
  A + 1 and the arguments from A + 2. A script constructor's frame takes the `this` slot over; a native's
  `[[Construct]]` leaves it as it was, holding whatever the register held last. The stack top also stayed at the end
  of the caller's registers, so every register past the arguments was scanned while the native ran, which a native
  call does not allow: it lowers the top to its last argument, and `ClearDeadAfterNative` clears what is past it
  after a collection. In #3704 the previous turn's buffer lay in such a register, where the bound call's callee had
  passed it to the native `byteLength` getter, while the next turn's `new ArrayBuffer` allocated.
- **A register that a later instruction would overwrite.** An assignment's intermediate value, a copy of the
  assigned binding, an array literal's element, a condition's or initializer's temporary: each stays until the
  register is written again.
- **A returned call's registers inside the caller's frame.** They stay until the caller writes them.
- **The script's own registers after it ends.** `RunScript` left the stack top at the end of the script frame's
  registers, so they stayed roots while the host ran the jobs and, in GocciaTestRunner, every test's body.

The first and the last are fixed where they happen. For the middle two there were two ways:

- **Clear at each site.** Extend 0385's clears to an assignment's temporaries after the store, to each condition,
  initializer and `switch` head after its value is taken, and to the callee's registers inside the caller's frame
  at each return. 0385 measured a clear at 2 instructions a turn in either JIT and about 10 in the interpreter. Its
  clears alone, measured here by leaving them out, cost up to 3.5% in the JIT tiers and 4.3% in the interpreter on
  statement loops (table below). The new sites are on every loop condition and every return.
  The return clear would not cover an allocation that is no call after a call returned (`make(); text + "!";`),
  nor the value a register holds while the instruction overwriting it runs.
- **Let the collector skip the registers no instruction will read.** 0385 rejected this because FastLoop did not
  keep the current instruction of a frame, and a mistake frees a live value.

## Decision

This refines [ADR 0385](0385-a-discarded-expression-leaves-no-value-it-made-in-a-register.md): it takes the
liveness 0385 rejected and keeps 0385's clears.

- **A collection keeps only the registers each frame may still read.** Before `ScanRoots` scans the stack,
  `GCClearDead` (`Goccia.GCLive.inc`) sets every pointer register of each bytecode frame that its row of the
  template's liveness does not name to `undefined`. The liveness is a backward dataflow over the template's
  bytecode, computed the first time a collection meets a frame of the template and kept with it
  (`TFuncTemplate.GCLive`): for each value of the frame's PC, the registers the frame may still read. A row
  holds what the instruction before that PC reads and writes while it runs, as several instructions write and then
  allocate (`opGetIter`, `opForIn`, an iterator step), together with what is read from the PC on, from where the
  instruction goes on and from each handler of the `try` blocks that cover it (an inner `try`'s handler
  runs inside the outer one, so the outer handler covers it too). A frame's `this`, its parameters and
  the registers of its `arguments` object, rest parameter, home object, `new.target` and async promise, the
  registers a closure captures and those a global lexical or module binding lives in are always read. An iterator
  step (`opIterNext`, `opIterCallNext`, `opIterUnpack`) writes its item register on the edge into the loop's body
  only, so the write ends the previous item there and nowhere else. An instruction the table does not describe counts
  as reading every register. The liveness is computed inside a collection, so its size is bounded: a template whose
  rows would take more than 16 MiB, whose `try` blocks times its code length pass 2 Mi (`GCLIVE_MAX_COVER`; 4,000
  one-line `for…of` loops in one function took 3.1 s per first collection without it), or whose fixpoint visits
  more than 64 Mi row words, handlers' included (`GCLIVE_MAX_WORK`: its passes grow with loop nesting), keeps
  every register. A local a closure captures lives in its frame's register until the frame ends, past its block.
- **A deep stack is cleared once, not at every collection.** `GCClearDead` marks each frame it has cleared
  (`FRAME_CLEARED` in `TFrame.Argc`) and goes from the top of the stack down to the first frame an earlier collection
  marked, that one included. A frame runs only once every frame above it is gone, and each way to push a frame, in
  every tier, writes `Argc` whole, which takes the slot's mark away: a call, a tail call in its caller's slot, a
  construction, a generator's or an async function's resumption, and the optimizing tier's fallback out of an inlined
  callee. So a marked frame has not been popped since, and the frames below it have not run and are as that collection
  left them. The marked frame itself can have run, by a return or a caught exception, so it is cleared again.
  Nothing else gives a waiting frame's register a pointer a collection would clear: a return value is written once the
  callee is popped, and an inner function writes only captured variables, whose registers always count as read. A
  frame that keeps every register does so until it runs again: its template has a direct `eval` or is past the size
  bounds, or it has an inlined callee running. A function whose body is not read yet
  ([ADR 0404](0404-lazy-bytecode-bodies.md)) has no frame: the call reads the body before it pushes one. Heap verification (`GOCCIA_GC_VERIFY=1`) does walk every
  frame, and stops the program when one below a marked frame has a register to clear.
- **While an instruction calls, the call's registers are the callee's.** For a call, `new`, `super()` and their
  spread forms the frame's clearing stops at the instruction's A register, at the next frame's base and at the stack
  top. The caller's registers past the last one the callee reaches are not cleared either: once the callee has
  lowered the stack top to its own end, a native it calls puts the arguments of its own call there (`Construct`
  does for the callee's `super()`), which the caller's liveness cannot see. Clearing them, as a version of this
  change did after the first review round, took the argument of the `super()` that brands a `Blob` in a
  `structuredClone` under `--gc-stress` in the baseline JIT. What they keep is a caller's temporaries from an
  earlier call while the stack top stays above them, and a native constructor lowers the stack top to its last
  argument before it allocates. A spread call reads its callee, `this` and the arguments array, not every register
  from A on.
- **Compiled code reads a register only where its bytecode does, or where a collection keeps it.** The optimizing
  tier reads an element's receiver from the register it was moved from, which its entry checked, rather than from
  the move's target. Where the bytecode no longer reads that register, a collection while the index is computed set
  it to `undefined`, and the read faulted (`table[f()]` after a loop over `table`). It now takes that register only
  where a collection keeps it until the element instruction has run (`GCKeepsReg`), as in a loop that moves it
  again, or where it is an inlined callee's.
- **`super()` leaves nothing past its register for the field initializers.** The field initializers run inside the
  `super()` instruction, after the parent has constructed `this`. The registers past the call's are the call's own
  temporaries and the parent's frame, which nothing reads again (a call's register is the top one in use), so they are
  set to `undefined` before the initializers run, in each tier's path (`SuperCallDone`).
- **Every tier stores the PC before anything that can collect.** A frame's `PC` is the instruction after the one
  running. The interpreter stores it at each dispatch. FastLoop keeps every value in the stack's registers and no
  heap pointer in a local across an instruction. It already stored the PC before its calls, and now also before
  its six other helpers that allocate: a closure, a property definition, an object literal, a generator's yield, a
  for-of generator's completion and `super()`'s return. The baseline JIT already stored it before each helper that
  can collect; a derived constructor's return, whose helper throws a new error, and a compiled generator's yield
  now do too. `SaveSuspension` stores the resumption PC itself before it grows the generator's state, which can
  collect. The optimizing tier's
  frame carries its virtual PC, which is the template's PC for the frame's own code. The frame of a function it
  inlined a callee into is skipped while the callee's code runs (`Fr^.Inl`), and the callee's registers, past the
  frame's own, are never cleared.
- **A native or bound constructor runs as a native call does.** `ConstructInPlace` sets the `this` slot below the
  arguments to `undefined`, lowers the stack top to the last argument for the construction, and clears what lies
  past it after a collection, in the interpreter, FastLoop and the baseline JIT, the JIT's shortcut for a derived
  class's implicit constructor included. The JIT's `new` runs a class's field initializers before it pushes the
  constructor's frame, so it first sets the registers that frame will take past its arguments to `undefined`, as the
  interpreter's frame entry does before the fields run, and puts the stack top back where it found it afterwards.
- **A script's registers are dead once it ends.** `RunScript` and `RunScriptRes` lower the stack top to the
  bottom when the script frame has returned or thrown.
- **0385's clears stay.** Without them the optimizing tier no longer removes the allocation of `new P(i);` in a
  function's loop: the object stays in the register, so it escapes (`GOCCIA_OPTLOG=1` shows 0 virtual objects where
  it showed 1), and that loop takes 55% more instructions. That is the untested explanation 0385 gave for its 35%
  gain. A register also keeps its old value while the instruction overwriting it runs, so without the clears two of
  0385's cases are refused again: a binary expression and a global getter's value as a statement.
- **`GOCCIA_GC_LIVENESS=0` turns the clearing off,** to compare a run with and without it.

Instruction counts (callgrind, production `GocciaRunner`, millions, for 1,000,000 loop turns at the top level unless
noted; `await` 200,000), `main` → this change, both at the commit of `main` this change was last merged with. The columns
are the default tiers, the baseline JIT alone (`GOCCIA_OPT=0`) and the interpreter and FastLoop alone
(`GOCCIA_JIT=0`). The last two columns are this change with 0385's clears left out, against this change, in the
default tiers and in the interpreter, measured against the change's first version (before review, on an older
`main`): a build without the clears exists only as that measurement aid.

| Loop body | Default | `GOCCIA_OPT=0` | `GOCCIA_JIT=0` | Without 0385's clears | Without them, `GOCCIA_JIT=0` |
| --- | ---: | ---: | ---: | ---: | ---: |
| `f(i); s++;` | 197.09 → 197.12 (0%) | 197.09 → 197.10 (0%) | 404.93 → 404.96 (0%) | −1.0% | −2.5% |
| `f(i); s++;` in a function | 60.56 → 60.60 (+0.1%) | 209.16 → 209.19 (0%) | 423.03 → 422.97 (0%) | −3.3% | −2.4% |
| `[i, i]; s++;` | 115.75 → 115.80 (0%) | 115.74 → 115.80 (0%) | 586.74 → 589.74 (+0.5%) | −3.5% | −3.4% |
| `new P(i); s++;` | 339.89 → 339.95 (0%) | 339.89 → 339.94 (0%) | 704.73 → 703.79 (−0.1%) | −1.8% | −4.3% |
| `new P(i); s++;` in a function | 64.88 → 64.91 (+0.1%) | 351.93 → 352.02 (0%) | 722.85 → 721.92 (−0.1%) | +54.9% | −4.2% |
| `if (g(i)) s++; if (o.x) s++;` | 291.36 → 291.38 (0%) | 277.27 → 277.42 (+0.1%) | 534.60 → 534.62 (0%) | 0% | 0% |
| `const a = f(i); const b = [a, i].length;` | 270.96 → 271.02 (0%) | 270.98 → 271.02 (0%) | 956.91 → 960.98 (+0.4%) | 0% | 0% |
| `const o = { a: i, b: [i, i] };` (2,000,000) | 478.07 → 478.14 (0%) | 478.06 → 478.14 (0%) | 2502.59 → 2534.64 (+1.3%) | 0% | 0% |
| recursion 200 deep, allocating at the bottom | 101.57 → 100.53 (−1.0%) | 129.94 → 128.89 (−0.8%) | 557.72 → 565.79 (+1.4%) | 0% | 0% |
| `s += o.x + o.y;` | 136.12 → 136.13 (0%) | 136.10 → 136.13 (0%) | 285.93 → 287.96 (+0.7%) | 0% | 0% |
| `[a, b] = pair; s += a;` | 849.72 → 849.80 (0%) | 849.74 → 849.82 (0%) | 1224.62 → 1236.69 (+1.0%) | 0% | 0% |
| `f(x); s += x;` (`for…of`) | 227.89 → 227.94 (0%) | 227.89 → 227.91 (0%) | 430.25 → 431.28 (+0.2%) | −0.9% | −2.3% |
| `await null; s++;` | 384.73 → 386.15 (+0.4%) | 384.72 → 386.14 (+0.4%) | 382.32 → 383.73 (+0.4%) | −0.5% | −0.5% |

On these programs, at most 200 calls deep, the cost is the interpreter's PC store at each dispatch: one instruction for
each instruction the interpreter runs outside FastLoop. FastLoop's store, three instructions before an allocating
helper, shows in the array literal's 3 instructions a turn. With the clearing turned off (`GOCCIA_GC_LIVENESS=0`) each
row costs the same within 0.1%, but the recursion, which the clearing makes 1% cheaper with the JIT, as a collection no
longer copies the dead registers' values. The interpreter column of the object literal and of the recursion
varies between runs of one build, so eight runs each were taken: medians of 2,503 (`main`), 2,535 (this change) and 2,535
(clearing off) million for the object literal, and 558 (558 to 569), 566 (563 to 581) and 565 (565 to 576) for the
recursion. Under either JIT the change costs these programs at most 0.4%, a suspension's PC store in the `await` loop,
and in the interpreter at most 1.4%, the recursion.

These counts say nothing of a deep stack, where walking the frames at each collection is work that grows with the depth
while a minor collection's own does not. This change's first version walked every frame at every collection, and a stack
100,000 calls deep took up to twice as long with a small nursery. Marking the cleared frames brings the cost back within
what the runs vary by. CPU seconds of `GocciaTestRunner` on a script that allocates while that many calls wait, with the
nursery size given, median and range of seven interleaved runs on a busy machine:

| Calls that wait, nursery | `main` | This change | Clearing off |
| --- | ---: | ---: | ---: |
| 1,000, 8 MiB | 0.72 (0.71–0.76) | 0.75 (0.72–0.79) | 0.73 (0.70–0.77) |
| 100,000, 8 MiB | 0.91 (0.85–0.94) | 0.93 (0.89–0.97) | 0.90 (0.87–0.97) |
| 100,000, 1 MiB (WebAssembly's default) | 1.80 (1.73–1.89) | 1.89 (1.63–2.02) | 1.79 (1.74–1.98) |
| 100,000, 256 KiB | 4.68 (4.67–4.99) | 4.61 (4.54–5.27) | 4.77 (4.68–4.94) |
| `tests/built-ins/Goccia/expect/toEqual.js`, 16 KiB | 5.52 (5.46–5.65) | 5.38 (5.09–5.61) | 5.52 (5.32–5.60) |

What is left is one walk of the whole stack, the first time a collection meets it, and after that the frames pushed
since the last collection and one more. Two other ways to make the walk cheaper were measured, alone and with it: testing
64 registers' liveness at once, and clearing a frame in the pass that scans the stack for roots rather than before it.
Median CPU seconds of five runs, one build with a switch for each way, on the `main` before the last merge:

| Calls that wait, nursery | Clearing off | Every frame | 64 registers at once | One pass | Marking | Marking and 64 at once |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 1,000, 8 MiB | 0.70 | 0.71 | 0.69 | 0.70 | 0.70 | 0.70 |
| 100,000, 8 MiB | 0.90 | 1.04 | 1.00 | 1.08 | 0.88 | 0.90 |
| 100,000, 1 MiB | 1.88 | 2.99 | 2.64 | 3.09 | 1.74 | 1.76 |
| 100,000, 256 KiB | 4.71 | 9.29 | 8.19 | 9.98 | 4.67 | 4.81 |
| `toEqual.js`, 16 KiB | 5.45 | 10.61 | 11.10 | 10.95 | 5.32 | 5.25 |

Only marking takes the depth out of the cost, and testing 64 registers at once adds nothing to it.

Compared in one tier: in the interpreter this change costs at most 1.4%, while leaving 0385's clears out saves up to
4.3% on the statements they touch (the `new P(i);` rows); under the JIT this change costs at most 0.4%, and leaving
the clears out saves up to 3.5% (the array literal) where the optimizing tier does not need them. Clears at the new
sites would add to each loop condition, initializer and return what 0385's add to a statement, and would still miss
a value an allocation that is no call meets after a call returned. So the
collector's liveness was chosen, and 0385's clears were kept for the optimizing tier.

## Consequences

- Once no instruction of a frame reads a register again, a collection no longer keeps its value, in every tier
  and for code loaded from a bytecode file. The programs of #3692, #3695, #3697 and #3704 have none of their
  allocations refused, and a program that keeps its values is still refused.
- A local of a function, a block or a module that no instruction reads again no longer holds its value, although it is
  in scope. A program that fills the heap to have a later allocation refused must read what it filled afterwards; the
  limit tests' programs now do. A script's top-level `let` and `const` are not registers and hold their values as
  before.
- Code that pushes a frame writes `Argc` whole, and code that reads the number of arguments masks it with
  `FRAME_ARGC`. A push that kept the mark would keep dropped values in the frames below; the regression script
  `cleared-frame-marks.js` pushes a frame in each of these ways where a marked one was, and heap verification stops it.
- An instruction that can collect must have its frame's PC stored first, in every tier. A new helper that
  allocates without it can have a live register cleared. A new instruction is described in `GCInsRegs`, and in
  `GCJumps` and `GCFallsThrough` where it branches or does not go on; one `GCInsRegs` does not describe counts as
  reading every register. Compiled code that reads a register where its bytecode does not asks `GCKeepsReg` first.
  The regression script `live-registers-across-collections.js` runs the
  shapes that depend on this under `--gc-stress`.
- These values still outlive their use:
  - A register keeps its old value while the instruction that writes it runs, as the row of an instruction
    includes its writes ([#3733](https://github.com/frostney/GocciaScript/issues/3733)).
  - A parameter, `this`, and the registers listed as always read, a local a closure captures among them.
  - A suspended generator or async function's registers, which live in its object rather than on the stack, and
    which a bytecode file's suspension keeps in full (`RECLAIM` in `scripts/engine/artifact-roundtrip-tests.py`).
  - The registers of a callee the optimizing tier inlined, and its caller's while the callee runs.
  - A caller's registers past the last one its callee reaches, while the callee runs with the stack top above them.
  - The script's completion value where eval code or the host keeps it.
  - Every register of a template past the size bounds above.
