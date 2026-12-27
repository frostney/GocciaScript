# The pre-parser reads each cover grammar's first reading once

**Date:** 2026-12-27
**Area:** `engine`, `pre-parser`
**Related:** [#2857](https://github.com/frostney/GocciaScript/issues/2857),
[ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md) and
[ADR 0361](0361-the-arrow-probe-keeps-where-each-body-scan-ends.md), which keep what the parser's arrow probe read,
[Bytecode VM](../bytecode-vm.md#overview)

## Context

Where the engine compiles lazily, `Goccia.PreParse` reads the whole file before the parser and decides whether it is
refused. Five constructs of the grammar are covers, whose meaning is known only at the token after them:

- a parenthesized expression, which is an arrow function's parameters when `=>` follows;
- `async(...)`, which is an async arrow's parameters when `=>` follows;
- an array or object literal, which is an assignment pattern when `=` follows;
- an array or object literal at the start of a `for` head, which is a pattern when `in` or `of` follows;
- an array or object literal that is a target inside an assignment pattern, which is a pattern itself when `=`, `,`,
  `]` or `}` follows.

The pre-parser reads such a construct as an expression first and, when the token after it says otherwise, drops what
that reading recorded (references, function records, private names) and reads it again as what it is. A cover in a
default value or a target inside another cover is read in both readings of the one around it, and so on at every level,
so a chain `n` levels deep was read `2^n` times. The engine binary took 0.5 s for 20 nested arrow defaults, 18 s for 24
nested for-of and for-in heads and 16 s for 16 nested `[[a = ...]] = [[]]` on an x86_64 Linux machine, and a file of 40
levels did not finish (#2857). The parser has no such cost: it reads the same files in time that grows with their size
(ADR 0264, ADR 0361).

Three designs were compared.

- **Read each cover once.** Read the construct in a form that can be either, and decide at the token after it, as a
  parser that builds a cover tree does. The pre-parser records as it reads: a name is a reference in an expression and
  a binding in parameters, and early errors such as `yield` in a parameter default or a duplicate parameter depend on
  which it is. Every record would have to be held until the decision.
- **Remember where a reading ended.** As the parser's probe does (ADR 0361), keep the end of each first reading. The
  second reading still has to read the construct, so a nested cover is still read again by every reading around it.
- **Remember the first reading's outcome.** A first reading that ends in a second reading ends the same way whenever
  it is met at the same token in the same context, so it need not run again.

## Decision

The pre-parser remembers each first reading of a cover that ends in a second reading, when it is read inside another
first reading, whose second reading is where it is met again. Met again, the cover goes straight to its second reading.

- **The key.** A first reading is remembered by the offset of its first token, which of the five covers it is, and what
  of its context changes how it reads: whether `yield` and `await` are operators, strict mode, whether `await`,
  `arguments`, `super` and `new.target` are allowed, and for an assignment pattern whether `in` is an operator and a
  cover is allowed. Being inside parameters is left out. It refuses a `yield` or `await` expression at the context's own
  level only: a cover in an arrow's parameters is met first in the expression that the arrow's head is read as, whose
  second reading reads it as parameters too, and a pattern met again inside parameters still has its second reading,
  which meets the same `yield` or `await` and refuses it where the first reading would have.
- **What it leaves.** A skipped first reading leaves nothing that its second reading does not leave too, but for two
  things, which are kept with it and put back: the function flags it set in the function it is read in (such as a use of
  `arguments` or `super`), and the deepest level of nesting it reached. When the skipped reading would pass the nesting
  limit from where it is met, the cover is read in full, so that a file is refused where it was refused before, with the
  same message.
- **What it keeps.** A first reading inside no other is not remembered, and when no second reading follows it, what was
  remembered inside it is dropped, since nothing reads it again: an array or object literal that is no pattern, which
  most are, holds the arrow functions in it. The table is filled in the order the readings were remembered, so that
  taking the last ones out leaves it as it was. The readings under way are kept by the pre-parser, not in the native
  stack frames of the functions that read them, so that a native stack holds at least as many levels as it did before.
- **What it costs.** Where a chain's readings doubled with each cover around them, a cover is now read about once for
  each: a chain `n` levels deep costs in the order of `n²`, which the nesting limit of 1,024 levels bounds.

Measured on an x86_64 Linux machine: every cover, nested in a default or in a target, and mixtures of them run in at
most 7 ms at 40 levels and at most 80 ms at 320 levels, where three of the 13 forms measured pass the nesting limit and
are refused; a file of 800 chains 40 levels deep takes time in proportion to its size; 4.5 MB of the repository's tests
pre-parse in about 2% more time (61.5 ms against 60 ms, the median of 12 runs); with a native stack of 512 KiB or 1 MiB,
arrows and patterns nested in arrays and parentheses run to within three levels of the depth they reached before, about
140 and 290 levels, where one build's own depth differs by one or two from run to run.

The output stays the same: the same files are refused at the same offset, and the same function records and free names
are recorded. This was checked by comparing the whole output of the pre-parser before and after on the repository's
tests, benchmarks, examples and website and on the test262 suite, each in its own goal, and on generated programs, each
as a script, a strict script and a module: covers nested in each other in every context, chains up to 13 levels deep,
and chains placed so that the nesting limit falls in and around them. One kind of difference was found, in the message
only: a cover keeps the offset of a pending error across a first reading inside it but not its message, so where that
first reading held an error of its own, the old pre-parser gave that error's message at the offset of the error around
it. It now gives the message that belongs to the offset, which is the one the engine prints: `[{y = ([{__proto__: a,
__proto__: b}] = y)}.x = 1] = z;` gives `Invalid shorthand property initializer` where it gave the duplicate
`__proto__`, and `[{__proto__: a, __proto__: b}[([{q = 1}] = b)] = 1] = z;` the duplicate `__proto__` where it gave
`Invalid shorthand property initializer`.

## Consequences

- A program whose covers nest is read in time that the depth of the nesting multiplies at most, not doubles per level.
  `scripts/engine/limits-test.sh` runs each cover, nested in a default or in a target, and mixtures of them, nested 40
  levels deep under a time limit, and past the nesting limit for its message.
- A first and a second reading of a cover must stay the same reading wherever the cover is met in the same context. A
  new context flag that changes how a token reads goes into the key, or a remembered reading can stand for one that
  would have read differently.
- `preparse --dump` (`source/engine/tools/preparse.dpr`) prints the pre-parser's whole result for a list of files, so
  two builds of it can be compared the same way after a later change.
