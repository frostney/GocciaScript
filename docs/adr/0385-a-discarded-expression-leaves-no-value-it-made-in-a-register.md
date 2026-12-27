# A discarded expression leaves no value it made in a register

**Date:** 2026-12-27
**Area:** `compiler`, `gc`, `bytecode`
**Related:** [Garbage Collector](../garbage-collector.md#collections), [ADR 0209](0209-a-collection-clears-the-dead-pointers-past-the-stack-top.md), [#3687](https://github.com/frostney/GocciaScript/issues/3687), [#3692](https://github.com/frostney/GocciaScript/issues/3692), [#3695](https://github.com/frostney/GocciaScript/issues/3695), [#3697](https://github.com/frostney/GocciaScript/issues/3697), [#3704](https://github.com/frostney/GocciaScript/issues/3704)

## Context

A collection treats every register of a live frame below `StackTop` as a root, the temporaries an expression has
finished with included. An expression evaluated only for its effects (an expression statement, a `for` head's init
or update, a comma's left operand) still writes its result, and the temporaries it built that result in, to
registers, and nothing reads them again. The value stays alive until a later instruction happens to write the same
register. In a loop that is the next turn's write, so under `--max-memory` a loop of `new URL(big)` or
`big.repeat(9) + x` held two results at once and every other allocation was refused (1000 of 2000).

What writes a register last depends on the expression's shape: `new X()` builds the object at a base past the result
register, where the VM also writes it to the constructor's `this` one register up, and moves it back; an array or
object literal builds in a temporary and moves it; a call statement already reuses the result register as its base,
so the callee load overwrites it first, but the result then stays. Clearing only the result register left an array
literal's elements alive in theirs.

The array and call registers are on every hot path, so the clear has to cost as little as possible in each tier: the
interpreter, FastLoop, the baseline JIT and the optimizing tier. The opcode set and the bytecode format stay as they
are.

Other places were weighed:

- **A discard flag on the call.** The callee's return would write its result to a scratch slot instead. That is a
  new operand meaning, so a new bytecode format, and every tier's call would carry it; literals, `new`'s `this`,
  binary expressions and `await` would still need a clear of their own.
- **`opClose` over the range.** It clears a range in one instruction, but the baseline JIT runs it through a helper
  call and FastLoop does not run it at all, so each loop turn would leave FastLoop or pay a call.
- **Clear at the start of the next statement.** A loop's own machinery (the iterator's `next`, the condition) runs
  between the end of one turn and the start of the next, with the value still alive.
- **Clear only inside loops.** Straight-line code that allocates twice would still hold the first result.
- **Let the collector skip dead registers by liveness.** It needs the current instruction of every frame at a
  collection. The optimizing tier computes liveness already and the baseline JIT stores the instruction before each
  helper call, but FastLoop does not keep it; a mistake frees a live value.

## Decision

- **`ExprDiscard` clears after the expression.** The compiler compiles an expression statement, a `for` head's init
  and update, and a comma's left operands through `ExprDiscard`. After the expression it emits `opLoadUndef` into each
  register at or above the expression's first free register that the expression wrote with a value of its own
  making. The clear comes right after the expression, so it is on every path that follows it, and a clear inside a
  nested discarded expression, which may sit on a branch not taken, does not stand in for it.
- **What the VM writes past an instruction's register counts too.** `Emit` records the register in each
  instruction's `A` operand and, for the instructions the VM has write beside it, those registers: the object `opNew`
  constructs at `A + 1`, the receiver `opGetMethod` copies, what `opGetIter` and `opGetAsyncIter` keep, what `yield*`
  last received, and an argument a call through `Function.prototype.call`, bound or not, moves down a place. An
  instruction that only reads its `A` register (a store, a check, a jump) records nothing.
- **Loads of a binding or a constant are not cleared.** A load of a constant, or of a variable or an upvalue declared
  outside the expression, or a move of one, holds what the binding or the function's constants hold, so a call
  statement costs one clear (its result), not one per argument. A global's value counts as made, as a getter can make
  it, and so does a copy of a binding the expression declares itself (a `match` clause's or an `is` pattern's), as
  that binding ends with the expression.
- **An assignment that is the whole expression is left as it is.** An assignment or update that is a whole
  statement, `for` init or `for` update compiles as before: a simple one without copying its value, a compound
  property, private or destructuring one as when its value is used. Its temporaries are not cleared
  ([#3692](https://github.com/frostney/GocciaScript/issues/3692)). A simple assignment or update as a comma's left
  operand no longer copies its value, and one inside another discarded expression, such as `c && (o.n += 1);`, has
  its temporaries cleared with the rest, a store each. A literal compiles as before: its load holds a constant.
- **`opLoadUndef` is the clear.** It is one store in the interpreter and FastLoop, two machine instructions in the
  baseline JIT, and a tag store in the optimizing tier, which keeps it for the frame's own registers.

Instruction counts (callgrind, production `GocciaRunner`, millions, for 1,000,000 loop turns at the top level unless
noted; `await` 200,000), `main` → this change, in the default tiers, with the baseline JIT alone (`GOCCIA_OPT=0`) and
with the interpreter and FastLoop alone (`GOCCIA_JIT=0`):

| Loop body | Default | `GOCCIA_OPT=0` | `GOCCIA_JIT=0` |
| --- | ---: | ---: | ---: |
| `f(i); s++;` | 194.43 → 196.48 (+1.1%) | 194.43 → 196.48 (+1.1%) | 394.26 → 404.33 (+2.6%) |
| `f(i); s++;` in a function | 57.89 → 59.95 (+3.5%) | 206.51 → 208.56 (+1.0%) | 412.37 → 422.42 (+2.4%) |
| `o.m(i);` | 230.53 → 232.59 (+0.9%) | 230.53 → 232.59 (+0.9%) | 464.32 → 474.39 (+2.2%) |
| `a.push(i); …` | 261.83 → 263.88 (+0.8%) | 261.83 → 263.88 (+0.8%) | 646.47 → 656.54 (+1.6%) |
| `g(i); i++; s += i;` (`while`) | 210.65 → 212.70 (+1.0%) | 210.65 → 212.70 (+1.0%) | 426.22 → 436.29 (+2.4%) |
| `f(x); s += x;` (`for…of`) | 225.22 → 227.28 (+0.9%) | 225.23 → 227.28 (+0.9%) | 419.58 → 429.64 (+2.4%) |
| `[i, i]; s++;` | 111.09 → 115.14 (+3.6%) | 111.09 → 115.14 (+3.6%) | 567.01 → 587.07 (+3.5%) |
| `new P(i); s++;` | 333.23 → 339.29 (+1.8%) | 333.23 → 339.28 (+1.8%) | 674.04 → 704.14 (+4.5%) |
| `new P(i); s++;` in a function | 99.58 → 64.28 (−35.4%) | 345.31 → 351.36 (+1.8%) | 692.16 → 722.24 (+4.3%) |
| `s += use(new P(i));` | 499.61 → 499.65 (0%) | 499.61 → 499.66 (0%) | 988.21 → 988.25 (0%) |
| `const p = new P(i); s += p.x;` | 374.51 → 374.56 (0%) | 374.50 → 374.55 (0%) | 764.10 → 764.14 (0%) |
| `i++, j += 2` (`for` update) | 101.79 → 95.84 (−5.8%) | 101.80 → 95.84 (−5.9%) | 237.75 → 217.79 (−8.4%) |
| `x = f(x);` | 207.53 → 207.58 (0%) | 194.43 → 194.48 (0%) | 394.26 → 394.31 (0%) |
| `o.n += 1;` | 127.39 → 127.44 (0%) | 127.39 → 127.44 (0%) | 299.17 → 299.25 (0%) |
| `[a, b] = pair; s += a;` | 849.08 → 849.13 (0%) | 849.07 → 849.13 (0%) | 1226.96 → 1227.00 (0%) |
| `await null; s++;` | 385.66 → 387.72 (+0.5%) | 385.67 → 387.72 (+0.5%) | 383.25 → 385.31 (+0.5%) |

A clear costs two instructions a turn in either JIT and ten in the interpreter, with its dispatch; an `await`
statement's turn runs in the interpreter, so it pays about ten in every column. A call statement
clears one register, an array literal two, and `new` three: its result, its base and the constructor's `this`. An
assignment that is the whole statement, compound and destructuring ones included, compiles as before and costs
nothing more. The
comma in a `for` update gets cheaper because `i++` evaluated for its effects no longer converts and keeps its old
value. `new` in a function under the optimizing tier drops by a third; that was measured and not traced (one
explanation, untested, is that an object no register keeps no longer escapes).

## Consequences

- A discarded expression that is not itself an assignment keeps nothing it made alive in its frame's own registers
  once it is done, in every tier, apart from the cases below.
- A call statement, and any other discarded expression that makes a value, costs one more store per register it
  made a value in.
- These values can still outlive their use in a register:
  - A register that copied a binding keeps the value once the binding changes, and the temporaries of an assignment
    that is the whole expression keep what they held, its intermediate values included
    ([#3692](https://github.com/frostney/GocciaScript/issues/3692)).
  - A returned function's own registers lie inside its caller's frame, so its locals, and the arguments a spread call
    unpacks into them, stay until the caller writes those registers
    ([#3695](https://github.com/frostney/GocciaScript/issues/3695)).
  - The temporaries of an expression whose value is used, such as a condition, an initializer or a `switch` head
    ([#3697](https://github.com/frostney/GocciaScript/issues/3697)).
  - The argument of a script function called through a bound `Function.prototype.call` that reads a native getter of
    it; no register the caller wrote holds it
    ([#3704](https://github.com/frostney/GocciaScript/issues/3704)).
  - The script's completion value is not discarded where it is kept: in eval code and when a host asks for the
    script's result, such as `GocciaRunner --output=json`.
- `tests/built-ins/Goccia/gc/discarded-result/` runs each shape in a loop in one frame under a 64 MiB limit; on
  `main` all but the kept-result case are refused.
