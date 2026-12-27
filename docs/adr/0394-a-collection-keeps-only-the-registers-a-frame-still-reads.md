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
  rows would take more than 16 MiB, or whose `try` blocks times its code length pass 2 Mi (`GCLIVE_MAX_COVER`; 4,000
  one-line `for…of` loops in one function took 3.1 s per first collection without it), keeps every register.
- **While an instruction calls, the call's registers are the callee's.** For a call, `new`, `super()` and their
  spread forms the frame's clearing stops at the instruction's A register, at the next frame's base and at the stack
  top. It goes on past the last register the next frame reaches (its own or what the optimizing tier covers), to the
  frame's last register short of any frame further up: compiled code calls a small callee with the stack top at the
  caller's end, so the caller's registers past the callee were scanned and never cleared. A spread call reads its
  callee, `this` and the arguments array, not every register from A on.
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
noted; `await` 200,000), `main` → this change. The columns are the default tiers, the baseline JIT alone
(`GOCCIA_OPT=0`) and the interpreter and FastLoop alone (`GOCCIA_JIT=0`). The last column is this change with 0385's
clears left out, in the default tiers:

| Loop body | Default | `GOCCIA_OPT=0` | `GOCCIA_JIT=0` | Without 0385's clears |
| --- | ---: | ---: | ---: | ---: |
| `f(i); s++;` | 196.63 → 196.67 (0%) | 196.64 → 196.67 (0%) | 404.48 → 404.50 (0%) | 194.66 (−1.0%) |
| `f(i); s++;` in a function | 60.10 → 60.13 (0%) | 208.72 → 208.75 (0%) | 422.58 → 422.62 (0%) | 58.13 (−3.3%) |
| `[i, i]; s++;` | 115.30 → 115.35 (0%) | 115.30 → 115.35 (0%) | 587.24 → 590.29 (+0.5%) | 111.35 (−3.5%) |
| `new P(i); s++;` | 339.44 → 339.51 (0%) | 339.45 → 339.51 (0%) | 704.29 → 703.35 (−0.1%) | 333.50 (−1.8%) |
| `new P(i); s++;` in a function | 64.43 → 64.46 (0%) | 351.52 → 351.58 (0%) | 722.40 → 721.47 (−0.1%) | 99.85 (+54.9%) |
| `if (g(i)) s++; if (o.x) s++;` (500,000 turns) | 290.90 → 290.93 (0%) | 276.81 → 276.84 (0%) | 534.15 → 534.18 (0%) | 290.93 (0%) |
| `const a = f(i); const b = [a, i].length;` (2,000,000) | 270.52 → 270.58 (0%) | 270.52 → 270.58 (0%) | 957.47 → 961.53 (+0.4%) | 270.58 (0%) |
| `const o = { a: i, b: [i, i] };` (2,000,000) | 477.62 → 477.69 (0%) | 477.62 → 477.69 (0%) | 2504.13 → 2536.20 (+1.3%) | 477.69 (0%) |
| recursion 200 deep, allocating at the bottom | 101.12 → 100.04 (−1.1%) | 129.49 → 128.42 (−0.8%) | 557.70 → 563.51 (+1.0%) | 100.04 (0%) |
| `s += o.x + o.y;` | 135.66 → 135.69 (0%) | 135.66 → 135.69 (0%) | 285.49 → 287.51 (+0.7%) | 135.69 (0%) |
| `[a, b] = pair; s += a;` | 849.28 → 849.36 (0%) | 849.29 → 849.36 (0%) | 1227.17 → 1240.25 (+1.1%) | 849.36 (0%) |
| `f(x); s += x;` (`for…of`) | 227.44 → 227.46 (0%) | 227.43 → 227.46 (0%) | 429.80 → 430.84 (+0.2%) | 225.46 (−0.9%) |
| `await null; s++;` | 387.88 → 388.51 (+0.2%) | 387.88 → 388.51 (+0.2%) | 385.46 → 386.10 (+0.2%) | 386.51 (−0.5%) |

The cost is the interpreter's PC store at each dispatch: one instruction for each instruction the interpreter runs
outside FastLoop. With the clearing turned off it costs the same, within 0.2%, so the liveness and the clearing at a
collection cost no more than the values they let go save. FastLoop's store, three instructions before an allocating
helper, shows in the array literal's 3 instructions a turn. Under either JIT the change costs at most 0.2%. The deep
recursion gets cheaper, since a collection no longer copies the dead registers' values.

Site clears would have cost more on each statement they touch than this change costs anywhere, and would still miss
the cases above. So the collector's liveness was chosen, and 0385's clears were kept for the optimizing tier.

## Consequences

- Once no instruction of a frame reads a register again, a collection no longer keeps its value, in every tier
  and for code loaded from a bytecode file. The programs of #3692, #3695, #3697 and #3704 have none of their
  allocations refused, and a program that keeps its values is still refused.
- An instruction that can collect must have its frame's PC stored first, in every tier. A new helper that
  allocates without it can have a live register cleared. A new instruction is described in `GCInsRegs`; one that is
  not counts as reading every register. The regression script `live-registers-across-collections.js` runs the
  shapes that depend on this under `--gc-stress`.
- These values still outlive their use:
  - A register keeps its old value while the instruction that writes it runs, as the row of an instruction
    includes its writes ([#3733](https://github.com/frostney/GocciaScript/issues/3733)).
  - A parameter, `this`, and the registers listed as always read.
  - A suspended generator or async function's registers, which live in its object rather than on the stack, and
    which a bytecode file's suspension keeps in full (`RECLAIM` in `scripts/engine/artifact-roundtrip-tests.py`).
  - The registers of a callee the optimizing tier inlined, and its caller's while the callee runs.
  - The script's completion value where eval code or the host keeps it.
  - Every register of a template past the size bounds above.
