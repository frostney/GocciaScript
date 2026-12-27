# Warning mode reads a skipped statement as the parser reads it with its option on

**Date:** 2026-12-26
**Area:** `parser`, `cli`
**Refines:** [ADR 0086](0086-parser-errors-for-unsupported-default-syntax.md), whose warning switch changes only the
diagnostics for syntax that is off, and [ADR 0358](0358-warning-mode-reads-a-loop-head-as-the-loop-reads-it.md), which
read a skipped loop's head as the loop reads it and stepped over its body unread. This ADR settles how the switch reads
the rest of a statement it skips, and what becomes of a jump whose label it strips. The rest of both ADRs stands.
**Related:** [#3585](https://github.com/frostney/GocciaScript/issues/3585),
[#3589](https://github.com/frostney/GocciaScript/issues/3589),
[#3630](https://github.com/frostney/GocciaScript/issues/3630),
[#3637](https://github.com/frostney/GocciaScript/issues/3637),
[#3083](https://github.com/frostney/GocciaScript/issues/3083),
[Warning mode and loop heads](../language.md#warning-mode-and-loop-heads)

## Context

`--warning-unsupported-features` reads code written for full JavaScript to show what of it GocciaScript does not
support. It skips a statement whose syntax is off: a `var` declaration, a `function` declaration or expression, a
`while` or `do...while` loop, a `for(;;)` or `for...in` loop, a `with` statement. It keeps the statement under a label
and drops the label.

The parser did not read what it skipped. It stepped over the tokens of a skipped body, a `var` initializer and a
`function` with a walk of its own, which guessed at each token whether a `/` divides or starts a regular expression,
whether `await` and `yield` are names or operators, and where a statement ends. Each guess the walk got wrong was a
defect of its own, and each fix taught the walk one more of the parser's rules, as
[ADR 0332](0332-a-token-asked-for-by-name-is-read-as-an-operator-first.md), #3477, #3547 and others did. The issues this ADR settles are more of the same:

- a skipped function's parameter list was read as type syntax, so a `/` after a block in a default's arrow body
  divided (#3589), and in a skipped loop's body a `/` after a type's `>` began a regular expression, which stopped the
  file with `Unterminated regular expression literal` (#3083);
- a regular expression after an `if (...)` head in a skipped `var` was read as a division, so a `}` in it ended the
  function around it and the code after it ran as other code (#3630, which a later rule of the walk mended for that
  head);
- a skipped `for(;;)`, `for...in` or `with` body that begins no statement, `for (;;) ) {}`, was accepted (#3637);
- and `break label` or `continue label` after a label that warning mode strips stopped the file with `Expected ";"`
  at the label (#3585).

## Decision

- **A skipped statement is read by the parser, with the option that would run it on**, and then dropped with what it
  declared: `var` with `--compat-var`, a function with `--compat-function`, a `while` or `do...while` loop with
  `--compat-while-loops`, a `for` loop's body with the loop's option and the others above on (its head is read as
  ADR 0358 and ADR 0365 read it), and a `with` statement with `--compat-non-strict-mode`. Inside it `var`, `function`, the loops, labels
  and `==` are on as well, so what it holds is read as code that runs with those options. A source that reading
  accepts is skipped up to where it ends; one it refuses is the `SyntaxError` it gives, at the place it gives it.
- **One warning per skipped statement**, at the same place as before, in source order, but for a loop whose kind is
  off and whose head declares with `var`, which keeps its two (ADR 0358). The warnings of what the statement holds, a
  nested function or loop, are dropped with it: the statement's warning stands for them.
- **A jump whose label was stripped is read without the label where that sends it to the same statement**: where the
  label is one of those the innermost loop around it carries, or, for `break`, the innermost loop or `switch`. Any
  other such jump is a `SyntaxError` at its label, naming labeled statements and `--compat-label`, since without the
  label it would go somewhere else or nowhere. A program never runs with another meaning than under `--compat-label`.
  The checks the compiler gives a label are given for a stripped one, as it is no longer in the tree the compiler
  reads: a reserved word as a label, `await` included in a source detected as a module, and a labelled async or
  generator function.
- **Without the switch nothing changes** but for a `with` statement while the goal of a source is detected, which is
  refused for the `with` as before: a body that does not parse is reported as the `with` error for the goal known so
  far, so a module whose `import` or `export` comes after it, or a body with an unterminated string, is reported as
  a Script's `with` error, where `main`, which stepped over the body, reached the module syntax or the string.

The stated exceptions, where a skipped statement still differs from the same code run with its option on:

- An early error that only the compiler finds is not given, since a skipped statement is not compiled, such as
  `new.target` outside a function, `super` outside a method, `arguments` in a class field, `break` outside a loop, two
  constructors in a class, a regular expression that does not compile, a class declaration as a loop's body
  (`while (0) class X {}`) and a reserved word used as a name in a function's code. ADR 0358 left the same to a skipped
  loop's head.
- A skipped `for` loop's head is read as ADR 0358 and ADR 0365 read it, before the loop is known to be skipped, by the
  reader that reads the head of a loop that runs, so what it holds is read as warning mode reads code that runs: a label
  in a function in the head is stripped and a `var` there is a skipped statement of its own. `for (const k in (() => { a: { break a; } return {}; })()) {}`
  is refused at the `break`, and `for (let i = (() => { let a; var a; })(); false;) {}` is skipped, where the loop
  options accept the first and refuse the second. Reading the head again once the loop is known to be skipped would read
  each skipped head twice.
- A skipped statement declares nothing, so a name it declares that another declaration or export declares too is not
  refused (`let x; var x = 1;`, `export var x = 1; export var x = 2;`, a `var` in a nested loop's head named as the
  outer loop's binding), and `export { x }` of a name that only a skipped statement declares is refused as an export of
  a name the module does not define, as on `main`.
- A stripped label's own checks are made when its statement has been read, so in a source with a later parse error
  the label's error is the one reported: `if (0) yield: ; const q = ) ;` is `Unexpected reserved word 'yield'`, where
  the options report the `)`.
- A `with` statement inside a skipped statement is read as non-strict code, as its own option reads it.
- A top-level `await` or a direct `eval` inside a skipped statement does not mark the program, as neither runs;
  deciding whether a file is a module still sees them.
- A statement nested deeper than the parser's nesting limit is the nesting error, as in code that runs; the walk
  stepped over any depth.

The alternative was to keep the walk and give it the rules each issue needed: an arrow body ends no statement, a
parameter list holds expressions, a type's `>` ends an operand, a body must begin a statement, a label's target. It costs
less code per issue and keeps a skipped statement out of the parser's nesting limit, but it is a second reading of the
grammar that agrees with the parser only where it was taught to, so each construct it was not taught is another
defect, as the five issues above and the earlier ones were. Reading with the parser costs the parse of what is skipped,
which the walk avoided, and the label checks, and removes the walk.

## Consequences

- `function f(p = () => { if (p) {} /[/]/.test("x"); }) {}`, a skipped loop whose body holds `a as Array<number> / 2`,
  and any other statement the compatibility options accept are skipped with their warnings, and the code after them
  runs.
- `for (;;) ) {}`, `function f() { let a; let a; }`, a private name the class does not declare, an unclosed body and
  every other source the compatibility options refuse is the same `SyntaxError` at the same place.
- A skipped `while` or `do...while` loop's body, which the parser read in warning mode, adds no warning of its own:
  a `var`, a loop, a `==` or a label in it was a warning of its own and is now covered by the loop's, as in the body of
  a skipped `for` loop or function.
- A stripped label is checked as `--compat-label` checks it, so `a: let x = 1;` (`Invalid labeled declaration`) and
  `a: { a: {} }` (`Duplicate statement label`), which ran before, are refused.
- `a: for (const x of xs) { break a; }` runs as `for (const x of xs) { break; }`; `a: { break a; }` and
  `a: for (const x of xs) { for (const y of ys) { break a; } }` are refused.
- Code in a skipped statement needs its semicolons as code outside one does: without `--compat-asi`, a
  `do { … } while (…)` inside a skipped function with another statement after it and no `;` between them is refused,
  where the walk stepped over it.
- The parser's walk for a skipped statement, about 430 lines, is removed; a skipped statement's tokens are the ones
  the parser read. The steps for TypeScript's ambient declarations stay, the group walk for an ambient class's
  `extends` among them.
- Reading time grows with the size of what is skipped as the parse does, and statements skipped inside each other are
  read once, as the options of each are on inside the outermost one. A file with no skipped statement reads as fast as
  before; one that is nearly all skipped takes from about 1.4 times as long to read as the walk took, for
  TypeScript's `typescript.js`, to about 1.8 times as long, for 20,000 dense lines in one skipped function.
