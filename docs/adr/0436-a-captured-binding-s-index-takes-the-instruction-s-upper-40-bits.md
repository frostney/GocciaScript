# A captured binding's index takes the instruction's upper 40 bits

**Date:** 2026-12-30
**Area:** `engine`, `compiler`, `bytecode`, `jit`
**Refines:** [ADR 0295](0295-a-table-index-past-its-operand-stops-the-compile.md): that a function capturing more than
65,536 bindings is refused.
**Related:** [#3120](https://github.com/frostney/GocciaScript/issues/3120),
[#3000](https://github.com/frostney/GocciaScript/issues/3000),
[Bytecode VM: Instruction Format](../bytecode-vm.md#instruction-format),
[Language: Function Size](../language.md#function-size)

## Context

`opGetUpv` and `opSetUpv` kept the index of the captured binding (the upvalue) in the 16-bit operand B and left the
24-bit operand C at 0. A function that captured more than 65,536 bindings was therefore a `SyntaxError`, although the
program is valid and Node runs it. A captured binding's read is one of the most frequent instructions, so the wider
index must not cost ordinary closures anything.

## Decision

- **One operand from B and C.** B (bits 24 to 39) and C (bits 40 to 63) lie next to each other, so the index is written
  across both (`InsWithUpv`) and read as one number (`InsUpv`). An index below 65,536 gives the same 64 bits as before.
  The interpreter's fast loop reads 32 bits at the address where it read 16; those four bytes stay inside the
  instruction. Both JIT tiers read the index when they compile, and their code keeps it as a 32-bit displacement.
- **Rejected: a second pair of instructions for large indices.** Every tier, the garbage collector's liveness table, the
  verifier and the profiler would need both pairs, and the pair for large indices would run too rarely for a defect in
  it to be noticed.
- **The limit is 8,388,608 captured bindings** (`MAX_UPVALS`). `opSuperCallUp` keeps the index of `this` in C below a
  flag in bit 23, so this is the largest count every instruction can name; past it the function is a `SyntaxError`
  that names the limit. A function has at most 65,535 bindings of its own, so reaching it takes 129 nested functions.
- **An import's cached read keeps its layout.** `opModGetUC` holds a cache's upvalue in B beside a slot and the module
  table's upvalue in C. It is compiled only when each index fits, as it already was, and the read otherwise goes through
  `opGetUpv` of the table and `opModGet`. `opModGetU` is made only from it, so its index is below 4,096.
- **Files.** The bytecode format moves to version 213: an earlier engine would read a large index without its upper
  bits. The verifier compares all 40 bits with the function's captured bindings, so a damaged index the interpreter
  would cut to 32 bits is refused as well.

## Consequences

- Executed instructions for eight million captured reads and as many writes, counted with callgrind on Linux x86-64
  before and after, differ by less than 0.03 % in the interpreter, the baseline JIT and the optimizing tier, which is
  the difference between two runs: 1,723.8 and 1,723.7 million in the interpreter, 1,300.7 and 1,301.0 million with
  the JIT.
- An import read in a function that captured 65,536 or more bindings before it is not cached: each read goes to the
  exporter's cell.
- Making a closure still copies one pointer for each captured binding, so a function that captures 66,000 of them and
  is created in a loop is slow.
