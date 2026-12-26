# Warning mode reads a loop's head as the loop reads it

**Date:** 2026-12-25
**Area:** `parser`, `cli`
**Refines:** [ADR 0086](0086-parser-errors-for-unsupported-default-syntax.md), whose warning switch changes only the
diagnostics for syntax that is off. This ADR settles how that switch reads a `for` loop's head before it skips the
loop. The rest of ADR 0086 stands.
**Related:** [#3530](https://github.com/frostney/GocciaScript/issues/3530),
[#3532](https://github.com/frostney/GocciaScript/issues/3532),
[#3067](https://github.com/frostney/GocciaScript/issues/3067),
[#3091](https://github.com/frostney/GocciaScript/issues/3091),
[Warning mode and loop heads](../language.md#warning-mode-and-loop-heads)

## Context

`--warning-unsupported-features` is for reading code written for full JavaScript, to see what of it GocciaScript does
not support. A `for` loop has four kinds of head in the language (ES2026 §14.7.4, §14.7.5): a `for(;;)` head, whose
first part is an expression, a `var` declaration or a lexical declaration (`let` or `const`, and in the ES2027 draft
`using` or `await using`), and `for...in`, `for...of` and `for await...of` heads, which start with one of those
declarations or a target. A `for...in` head declares with no `using`.

With the switch on and a loop kind off, the parser read only as much of a head as it needed to tell that kind, and
then stepped over the rest token by token. Which kind a head was depended on which kinds were on, so the same head
read differently with the switch than with the loop's own option:

- A head that declares with `var` was read as an expression while `--compat-var` was off, so `for (var i = 0; …)`,
  `for (var x of xs)` and `for (var k in obj)` stopped the file with `Expected expression` at the `var` (#3530).
- A `for(;;)` head was read as a `for...in` or `for...of` target first while `--compat-traditional-for-loop` was off,
  so a head that starts with a prefix operator, `for (++i; …)` or `for (!x; …)`, stopped the file at that operator
  (#3532).
- A head of a loop that is off was not checked past where its kind was known: `for (const k in obj extra)` was
  skipped, while the same head with `--compat-for-in-loop` is a `SyntaxError` at `extra`.

So the switch refused code that the same parser reads with the compatibility options on, and skipped some code that
it refuses.

## Decision

- **With the switch on, a `for` loop's head is read as with `--compat-traditional-for-loop`, `--compat-for-in-loop`
  and `--compat-var` on**, whichever of them is set. That reading decides which loop the head is, once, the same for a
  loop that will be skipped and for one that runs, and a head it refuses is the `SyntaxError` it gives there. An early
  error that the compiler finds in the parsed loop, such as `yield` used as a name in strict code, is not given for a
  loop that is skipped: `for (yield; false;) {}` and `for (var yield of [])` are skipped with their warnings, and with
  the loop's own options they are `Unexpected reserved word 'yield'`.
- **A loop is skipped once its head is read** when its kind is off, with that kind's warning at `for`, or when its
  head declares with `var` while `--compat-var` is off, with the `var` warning at the `var`. When both are off, both
  warnings are given, the loop's first. The body is stepped over unread, as before, and the code after the loop runs.
- **Warnings from inside a skipped head are dropped.** A function, a nested loop or a `==` in a head adds no warning
  of its own: the loop's warning stands for it, as for anything in its body.
- **Without the switch nothing changes.** A loop whose kind is off gives that kind's `SyntaxError` at `for` when its
  head is read as that kind. Since the reading tries a target first in a head with no declaration, `for (++i; i < n;
  i++)` stays `Expected expression` at the `++`, as `var` heads stay at the `var` while `--compat-var` is off.

The alternative was to keep the partial reading and teach it each head it missed: `var` as one more first token, and
prefix operators as more. Each kind of head would still be told one way while its loop is off and another while it is
on, and the next head the partial reading misses would be another such defect.

## Consequences

- `for (var i = 0; i < n; i++)`, `for (var x of xs)`, `for (var k in obj)`, `for (++i; i < n; i++)`,
  `for (!x; …)` and `for (using of = null; ;)` are skipped with their warnings. A `for...of` loop with a `var` head,
  whose kind is always on, is skipped with the `var` warning alone, and so is a `for(;;)` loop with a `var` head while
  `--compat-traditional-for-loop` is on, which before ran with its declaration dropped.
- A malformed head is a `SyntaxError` at the token the loop's reading refuses, as with the loop options: `for (let i =
  0; i < ; i++)` at the second `;`, `for (const k in obj extra)` at `extra`, `for (var x = a b in obj)` at its `=` in
  non-strict code, and the heads of #3091 where the `for(;;)` loop's reading refuses them: `for (a b in c / d)` is
  `Expected ';' after for-init expression` at `b`. Before, these were skipped with a warning, the `var` head only
  while `--compat-var` was on.
- Early errors inside a head are reported: in non-strict code `for (var x = class { #a; #a; } in {}) {}` is a
  `SyntaxError` at the second `#a`, as with the loop options.
- A nest of loops in heads is read as the loop options read it. The for-in and for-of readings read a head once: a
  head they declined is read as a `for(;;)` head straight away when a loop around it is parsed again, where before a
  head that holds a function with loops in it took time that doubled with each level, with the loop options on too.
  Each head is still scanned again by every loop around it, so the time grows with the square of the nest's size, as
  with `--compat-traditional-for-loop` (#3595).
- While `--compat-traditional-for-loop` is off, one step of the loop options' reading is left out: the search for a
  head's `;` that reads past a `/`, which `--compat-traditional-for-loop` runs on a head that starts with no
  declaration, and which can leave the head (#3085). Warning mode reads such a head as with traditional loops off, as a
  target first and then as a `for(;;)` head, which the same `;` decides; a head that starts with a prefix operator or an
  `await` operator begins no target, so it is the `for(;;)` loop's unless the search that stops at a `/` finds where a
  `for...in` or `for...of` head ends.
