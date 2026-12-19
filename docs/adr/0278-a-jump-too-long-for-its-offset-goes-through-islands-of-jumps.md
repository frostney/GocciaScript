# A jump too long for its offset goes through islands of jumps

**Date:** 2026-12-19
**Area:** `engine`, `compiler`, `bytecode`
**Related:** [#2995](https://github.com/frostney/GocciaScript/issues/2995), [#1918](https://github.com/frostney/GocciaScript/issues/1918), [Bytecode VM: Instruction Format](../bytecode-vm.md#instruction-format), [Language: Function Size](../language.md#function-size), [Bytecode loading: Validation](../bytecode-loading.md#validation)

## Context

An instruction is 64 bits: an 8-bit opcode, two 16-bit operands and a 24-bit one, C. A jump keeps its offset in C as
a signed number relative to the next instruction, so one jump reaches from 8,388,608 instructions back to 8,388,607
ahead.

The compiler wrote that offset without comparing it with the range. A forward jump over 8,388,608 instructions or
more read back as a backward one: an `if` whose condition is false, around an array literal of 4,195,000 elements
(two instructions an element), never finished, and a loop around such a block ran other code
([#2995](https://github.com/frostney/GocciaScript/issues/2995)). The programs are valid, and generated code reaches
these sizes.

Four answers were weighed:

- **Refuse the function**, as a function with too many registers is refused. It is the smallest change, but it turns
  a valid program away for a limit the language does not have, where nothing else about a literal's length is limited.
- **A wider operand.** The 64 bits are used up: a longer offset takes bits from the opcode or from the two register
  operands.
- **A wide jump instruction**, with its offset in a second word or in the constant table. No instruction has a second
  word today, so every reader of the code would learn one: the interpreter, both compiled tiers, the verifier of
  bytecode files and the file format's version. Each instruction that carries an offset would need its wide form.
- **Islands**, as assemblers and linkers use for branches of a fixed range: a long jump goes to a nearby
  unconditional jump, which goes on to the next one, until the target is in range.

## Decision

A jump whose offset C cannot hold goes through islands. The instruction set, the instruction format and the bytecode
file format do not change.

- **Recording.** `TCompiler.PatchTo` never writes an offset outside the range. It keeps the jump's target aside
  (`FarTarget`) and leaves the offset 0.
- **Layout.** When a function with such a jump is finished, `LayOutIslands` (called from `CompactNops`, which drops
  the unused no-ops for every function) places a group of plain `opJmp` before every 4,194,304th instruction
  (`ISLAND_SPACING`, half the range). A group starts with a jump over itself, which the code running into it takes.
  Then it holds one island for each chain that crosses it.
- **Chains.** The far jumps to one target from one direction form a chain and share its islands. The chain has an
  island in every group between the farthest of its jumps and the target. Each island jumps to the chain's island in
  the next group on the way, and the last one to the target. A far jump goes to its chain's island in the first group
  on its way, so no hop spans more than the spacing, one instruction more where a group moved behind the call of an
  `opEvalHint` (below), and the islands of the groups at its two ends.
- **Jumps the groups make too long.** A jump that fits while the groups are not counted can pass the range once they
  are. Such a jump becomes a far jump too, and the layout is worked out again until no jump changes. A jump only ever
  becomes far, so this ends.
- **What stays together.** A group never stands directly after `opEvalHint`, whose call must follow it: the group
  moves behind that call. Call sites and the line and column tables follow their instructions, and a group's own
  words take the position of the instruction the group stands before. A group with no island is not written.
- **Refusal.** Every offset is compared with the range when it is written. A hop that still does not fit, which takes
  millions of targets crossing one group, refuses the function with
  `SyntaxError: function is too large: a jump spans more instructions than the bytecode can encode`. An offset is
  never written wrapped.

## Consequences

- An island is an ordinary jump, so the interpreter, both compiled tiers and the verifier read it with the code they
  have. Running into a group costs one more instruction, and so does each hop of a far jump.
- A function with no far jump compiles to the same instructions as before: of the 2,497 sources under `tests/`,
  2,495 compile to byte-identical bytecode files before and after, and the other two do not compile either way.
- The spacing leaves half the range as headroom for islands: a hop from one group to the next crosses the 4,194,304
  instructions between them and the islands that stand between its two ends, of which about four million fit. Two
  neighbouring groups can hold more islands than that together. A function is refused only when an offset the layout
  would write does not fit, where before it ran with a wrong jump.
- **Bytecode files keep their own limit.** A file holds 16 bytes for each instruction with its line and column, and
  a file over 64 MiB is refused before it is read ([Bytecode loading](../bytecode-loading.md#validation)). A function
  of more than about 4,190,000 instructions therefore does not fit in a file the reader accepts, and a function long
  enough to need islands is at least twice that long. Islands change what a source program can do when it is
  compiled and run in one process, not what can be precompiled.
- A test at real size is several megabytes of generated source and about two seconds of compiling, so the regression
  tests are nine programs in the command-line test (`scripts/test-cli-apps.ts`), not one per layout case. The refusal
  has no test at real size. A scratch build with the range cut to 512 instructions and a group every 256 sends most
  functions of the test suite through islands and reaches the refusal with ordinary sources; it is how a change to
  the layout is checked beyond the nine programs.
