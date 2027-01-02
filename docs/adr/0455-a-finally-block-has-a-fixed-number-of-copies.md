# A finally block has a fixed number of copies, and jumps share one with a number that says where to go on

**Date:** 2027-01-02
**Area:** `compiler`, `memory`
**Issues:** [#4171](https://github.com/frostney/GocciaScript/issues/4171)

## Context

The compiler put a copy of a `finally` block at every way out of its `try` statement: the normal end, a throw, and each `return`, `break` and `continue`. A block inside another one was copied with each copy of the outer one, so every level of a nest at least doubled the code. 700 bytes of source with 25 levels made 200 million instructions, which took the machine's memory, and `--max-memory` did not count it.

A limit on nesting would refuse programs that Node runs, and would not help a large block that many `return`s leave through. QuickJS enters one copy with a return address (`gosub` and `ret`), which needs new instructions in the interpreter, both JIT tiers, the verifier and the liveness analysis. V8 enters one copy with a number that says where to go on, and compares it after the block. That needs only instructions the engine has.

## Decision

**The number of copies of a `finally` block is fixed.**

- A block with no other `finally` statement inside it, nested functions included, has a copy for the normal end, one for a throw, and one for each of the first two jumps that leave through it. All further jumps share one more copy.
- A block with another `finally` statement inside it has one copy, for every way out.

**A shared copy is entered with a number.** The jump puts its value into the statement's exception register and its number into the register above, and jumps to the copy. `undefined` there is the normal end and `null` a throw. A `return` is 0 and the `break` and `continue` of each enclosing loop, switch or label have a number of their own. Under strict types each `return` has one, since its check names its own place. After the block, a binary search finds the way.

**Ways that go through the next `finally` block as well go there together**, with their value and number, when there is more than one. So what follows the blocks of a nest grows with the number of jumps, not with that number times the depth.

**A compile whose code alone is larger than the memory limit ends in the out-of-memory error.** What counts is the instructions, not the room their arrays have left, and near the limit an array grows by what is left, not to twice its length. So code that fits is not refused. A `RangeError` is the answer to code that still grows too large, such as thousands of `return`s that each close a hundred iterators.

## Consequences

- An ordinary `try`/`finally` left by up to two jumps compiles to the same instructions as before. Each further jump runs 4 instructions more, and 2 for each comparison that finds its way: none when all these jumps go the same way.
- Where the block holds another `finally`, its normal end and a throw run up to 3 instructions more, and a jump 6 and the comparisons.
- The interpreter, the optimizer, the JIT, the verifier and the liveness analysis are unchanged, and the `.gbc` format version stays.
- Whether a block holds another `finally` statement is a scan of it that stops at the first one, so the scans of a nest read each node once.
- An error that an iterator's close or a disposal throws after a shared copy is located at the end of the block's code, as after any other copy.
- The instructions that close a `for-of` loop's iterator, dispose of a `using` block's resources or leave a `try` without a `finally` are still emitted at each jump out of them. Their size does not depend on the source, so this code grows with the number of jumps times the statements they leave, and the memory limit ends it.
