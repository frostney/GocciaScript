# A discarded expression leaves no value it made in a register

**Date:** 2026-12-27
**Area:** `compiler`, `gc`, `bytecode`
**Related:** [Garbage Collector](../garbage-collector.md#collections), [ADR 0209](0209-a-collection-clears-the-dead-pointers-past-the-stack-top.md), [#3687](https://github.com/frostney/GocciaScript/issues/3687), [#3692](https://github.com/frostney/GocciaScript/issues/3692)

## Context

A collection treats every register of a live frame below `StackTop` as a root, the temporaries an expression has
finished with included. An expression evaluated only for its effects (an expression statement, a `for` head's init
or update, a comma's left operand) still writes its result, and the temporaries it built that result in, to
registers, and nothing reads them again. The value stays alive until a later instruction happens to write the same
register. In a loop that is the next turn's write, so under `--max-memory` a loop of `new URL(big)` or
`big.repeat(9) + x` held two results at once and every other allocation was refused (1000 of 2000).

What writes a register last depends on the expression's shape: `new X()` builds the object at a base past the result
register and moves it back; an array or object literal builds in a temporary and moves it; a call statement
already reuses the result register as its base, so the callee load overwrites it first, but the result then stays.
Clearing only the result register left an array literal's elements alive in theirs.

The array and call registers are on every hot path, so the clear has to cost as little as possible in each tier: the
interpreter, FastLoop, the baseline JIT and the optimizing tier. The opcode set and the bytecode format stay as they
are.

Other places were weighed:

- **A discard flag on the call.** The callee's return would skip writing its result. That is a new operand meaning,
  so a new bytecode format; every return path in every tier would test it; and literals, `new`, binary expressions
  and `await` would still need a clear of their own.
- **`opClose` over the range.** It clears a range in one instruction, but the baseline JIT runs it through a helper
  call and FastLoop does not run it at all, so each loop turn would leave FastLoop or pay a call.
- **Clear at the start of the next statement.** A loop's own machinery (the iterator's `next`, the condition) runs
  between the end of one turn and the start of the next, with the value still alive.
- **Clear only inside loops.** Straight-line code that allocates twice would still hold the first result.
- **Let the collector skip dead registers by liveness.** It needs the current instruction of every frame, which
  FastLoop and the JIT do not keep up to date at an allocation; a mistake frees a live value.

## Decision

- **`ExprDiscard` clears after the expression.** The compiler compiles an expression statement, a `for` head's init
  and update, and a comma's left operands through `ExprDiscard`. After the expression it emits `opLoadUndef` into each
  register at or above the expression's first free register that the expression wrote with a value of its own
  making. The clear comes right after the expression, so it is on every path that follows it.
- **Loads are not cleared.** While a discarded expression compiles, `Emit` records for each register the strongest
  write: a load of a constant, a binding, an upvalue or a global (or a move of one) counts as a load; every other
  instruction makes a value. A register that only received loads holds nothing the program does not already hold,
  so a call statement costs one clear (its result), not two.
- **What needs no value writes none.** An assignment or update evaluated for its effects compiles as before, without
  copying its value; so does a literal.
- **`new` builds in place.** As `CompileCall` does, `CompileNew` uses a destination that is the newest temporary as
  its base, so the object lands in the result register without a move.
- **`opLoadUndef` is the clear.** It is one store in the interpreter and FastLoop, two machine instructions in the
  baseline JIT, and a tag store in the optimizing tier, which keeps it for the frame's own registers.

Instruction counts (callgrind, production `GocciaRunner`, millions, for 1,000,000 loop turns; `await` 200,000) on
`main` and with this change. "JIT" is the default (the optimizing tier made no difference to these loops);
"no JIT" is `GOCCIA_JIT=0`, the interpreter and FastLoop:

| Loop body | JIT, main | JIT, change | No JIT, main | No JIT, change |
| --- | ---: | ---: | ---: | ---: |
| `f(i); s++;` | 194.60 | 196.63 (+1.0%) | 394.43 | 404.48 (+2.5%) |
| `o.m(i);` | 230.70 | 232.74 (+0.9%) | 464.48 | 474.53 (+2.2%) |
| `g(i); i++; s += i;` (`while`) | 210.81 | 212.84 (+1.0%) | 426.39 | 436.43 (+2.4%) |
| `f(x); s += x;` (`for…of`) | 225.40 | 227.44 (+0.9%) | 419.75 | 429.79 (+2.4%) |
| `[i, i]; s++;` | 111.27 | 115.29 (+3.6%) | 567.18 | 587.22 (+3.5%) |
| `s += use(new P(i));` | 499.78 | 497.81 (−0.4%) | 988.36 | 981.37 (−0.7%) |
| `i++, j += 2` (update) | 101.96 | 95.99 (−5.9%) | 237.91 | 217.94 (−8.4%) |
| `x = f(x);` | 207.70 | 207.73 (0%) | 394.42 | 394.46 (0%) |
| `await null; s++;` | 385.83 | 387.86 (+0.5%) | 383.42 | 385.45 (+0.5%) |

A call statement pays two instructions a turn in the JIT and ten in the interpreter: one store and its dispatch.
`new` in an argument gets cheaper, because the object no longer moves; a comma in a `for` update gets cheaper,
because its assignments no longer copy their value.

## Consequences

- An expression evaluated for its effects keeps nothing alive once it is done, in every tier.
- A call statement, and any other discarded expression that makes a value, costs one more store per register it
  made a value in.
- An assignment's temporaries are not cleared: they hold what the assigned binding holds, until the binding changes
  and they become the only reference. [#3692](https://github.com/frostney/GocciaScript/issues/3692) tracks that.
- `tests/built-ins/Goccia/gc/discarded-result/` runs each shape in a loop in one frame under a 64 MiB limit; on
  `main` all but the kept-result case are refused.
