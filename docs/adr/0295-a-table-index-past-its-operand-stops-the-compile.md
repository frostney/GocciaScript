# A table index past its operand stops the compile, and a regular expression literal keeps its flags in B

**Date:** 2026-12-22
**Area:** `engine`, `compiler`, `bytecode`
**Related:** [#3000](https://github.com/frostney/GocciaScript/issues/3000), [#3120](https://github.com/frostney/GocciaScript/issues/3120), [ADR 0278](0278-a-jump-too-long-for-its-offset-goes-through-islands-of-jumps.md), [Bytecode VM: Instruction Format](../bytecode-vm.md#instruction-format), [Language: Function Size](../language.md#function-size)

**Refined by [ADR 0436](0436-a-captured-binding-s-index-takes-the-instruction-s-upper-40-bits.md):** upvalues are
widened: a function may capture 8,388,608 bindings.

## Context

An instruction is 64 bits: an 8-bit opcode, two 16-bit operands (A and B) and a 24-bit one (C). `Ins` writes each
operand through a mask and compared none with its range, so an index too large for its operand named another entry
of its table and nothing reported it ([#3000](https://github.com/frostney/GocciaScript/issues/3000)):

- `opRegExp` kept a regular expression literal's pattern index in B. After 65,536 constants in one function the
  literal was built from another constant: after an object literal with 65,540 keys, `/needle/g` had the source `p5`.
- `opDefGetter`, `opDefSetter`, `opDefGetterC`, `opDefSetterC` and `opAddPriv` kept a flag in bit 15 of B, the
  register of the accessor's function. A function with 32,768 registers or more defined its accessors from the wrong
  register: an object's getter ended in an access violation, a static private accessor in a `TypeError`.
- `opGetUpv` and `opSetUpv` keep the upvalue's index in B. A function that captured more than 65,536 bindings read
  and wrote other ones.
- The constant, inline-cache, nested-function, module-cell and tagged-template indexes in C were not compared with
  C's range either; those tables had no limit of their own.

The issue asks that a literal is built from its own pattern, that no instruction is written with an index its operand
cannot hold, and that a case the bytecode cannot encode is refused at compile time with an error naming the limit:
"Running the program is the better result; refusing it is the least."

## Decision

- **`opRegExp`.** B holds the literal's flags as a bitmask of `dgimsuvy` (`REGEXP_FLAG_*`, `EncodeRegExpFlags` and
  `DecodeRegExpFlags` in `Goccia.Instructions`), and C the pattern's constant index. A literal is compiled and cached
  under its flags in that order, the order the `flags` getter gives. An invalid literal's early `SyntaxError` still
  names them in the source's order; an error thrown only when the literal is evaluated (a repetition count too large
  for the RegExp compiler) names them in the order `dgimsuvy`, as the instruction keeps no other. Apart from that
  message text, the order of a literal's flags is not observable: `[[OriginalFlags]]` is only searched for a flag
  (ECMA-262 ES2026, snapshot `0248456c`, 22.2.6.4.1 RegExpHasFlag, 22.2.7.2 RegExpBuiltinExec, 22.2.4.1 RegExp).
- **Accessor flags.** The flags of `opDefGetter` and `opDefSetter` move to bit 23 of C (`DEF_ACCESSOR_ENUM`, the name's
  index below it); those of `opDefGetterC`, `opDefSetterC` and `opAddPriv` to bit 16 of C (`DEF_ACCESSORC_ENUM`,
  `ADDPRIV_ACCESSOR`, the register below it). B keeps all 16 bits of its register.
- **Limits.** Every other table index is compared with the operand that carries it before it is written
  (`MAX_UPVALS`, `MAX_C_INDEX`, `MAX_C_SIGNED_INDEX`, `MAX_WITH_SET_CONST`), and one past it is a `SyntaxError` that
  names the limit, as a function with too many registers is: 65,536 upvalues; 16,777,216 constants, inline caches and
  nested functions, fewer for an index that shares C with a flag or a sign. Tagged-template sites are the thread's,
  and the compiler takes each from `ReserveTemplateSites`, as a bytecode file does. A global lexical binding whose
  index C cannot hold is read and written by name.
- **Upvalues are refused, not widened.** C of `opGetUpv` and `opSetUpv` is unused and could hold the index, so a
  function with more captures could run. That changes how every tier reads an upvalue: the interpreter, the baseline
  JIT's emitted code and the optimizing tier's, and `opModGetU` and `opModGetUC`, which keep an upvalue in B too. It is
  left to its own change ([#3120](https://github.com/frostney/GocciaScript/issues/3120)); until then such a
  function is refused.
- **Files.** The bytecode format moves to version 207, so a file with the old layout is refused with a message to
  recompile, and the verifier checks every flag bit and refuses a template with more upvalues than a compiled one has.

## Consequences

- A regular expression literal, an accessor and a private accessor behave the same wherever they stand in a function.
- Programs past a table's limit, which ran with wrong results, are refused. Node runs a function that captures more
  than 65,536 bindings; GocciaScript refuses it until upvalues are widened.
- The instruction's layout for these opcodes is defined once, in `Goccia.Instructions`; the compiler, the interpreter,
  the baseline JIT and the verifier read the same constants.
