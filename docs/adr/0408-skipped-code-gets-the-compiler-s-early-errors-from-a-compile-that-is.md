# Skipped code gets the compiler's early errors from a compile that is dropped

**Date:** 2026-12-28
**Area:** `parser`, `compiler`, `cli`
**Refines:** [ADR 0373](0373-warning-mode-reads-a-skipped-statement-as-the-parser-reads-it.md), whose first stated
exception, an early error that only the compiler finds in a skipped statement, this ADR takes back. The rest of it
stands, its other exceptions included.
**Related:** [#3724](https://github.com/frostney/GocciaScript/issues/3724),
[Warning mode and loop heads](../language.md#warning-mode-and-loop-heads),
[ADR 0358](0358-warning-mode-reads-a-loop-head-as-the-loop-reads-it.md)

## Context

The parser finds most early errors and the compiler finds the rest as it generates code: `super` and `new.target`
outside their place, a reserved word as a name in strict code, `new import(…)`, a cover initialized name, a second
constructor, `arguments` in a class field, a `break` without a target, an invalid regular expression and others. In
three places the parser read an expression and freed it, so the compiler never saw it and its errors were lost:

- the value of an assignment to a call in non-strict code. `g() = v` is no early error there (ES2026 B.3.9): the call
  runs, then a `ReferenceError` is thrown, and `v` is never evaluated;
- the default values, computed names and decorators of a TypeScript overload signature and of a class member without a
  body, which the types erase;
- what warning recovery skips. ADR 0373 recorded that one as an exception, "since a skipped statement is not compiled".

The pre-parse of a lazy compile finds all of these errors, but it only says that there is one: the parser and the
compiler then report it, and they ran the program instead.

## Decision

- **The parser keeps what it read**, under the node that stands for it: `TGocciaSkippedStatement`,
  `TGocciaSkippedExpression`, an overload signature's `SignatureHeader`, a class's erased members and the `Value` of a
  `TGocciaCallAssignmentTargetExpression`. None is a child of the tree, so nothing that looks for code that runs sees
  it: a skipped statement is an empty statement and a skipped expression an `undefined` literal to all but the check.
  `TGocciaProgram.HoldsUnrunCode` says that the tree holds such code, and is not set after a pre-parse, which has
  checked it.
- **`CompileProgram` compiles such a program once more, before the compile that it keeps**, with that code in it
  (`CheckUnrunCode`). That compile raises the first early error it meets, in that code or around it, and everything it
  made is freed. The compile that is kept steps over that code.
- **A limit that the first compile meets is no error**, such as more than 65535 names in a function or arguments in a
  call, how large a regular expression's program is or how deep it nests, since the program without that code may be
  within it. After a limit of the bytecode or of the native stack the rest is not looked at, so an early error there is
  not given; the options refuse such a program for the limit. That compile makes no atom and no BigInt constant, which
  live as long as the engine, and goes on after a regular expression that `--max-memory` has no room to compile, so the
  code takes nothing from that limit either.

The alternative was to generate the code where it stands, behind a jump. It needs one compile, but the code stays in
the program: in the bytecode file, in the registers and captured variables of the function around it, and in the count
toward each limit. Taking it out again would mean undoing each table that the compiler fills. The second compile leaves
no trace by construction: the bytecode and the coverage report of a program with skipped code are the ones it had
before.

## Consequences

- Warning mode refuses files that it ran before, each of which the option of what is skipped refuses with the same
  error: `var yield = 1;`, since `yield` is a reserved word in strict code, `while (0) { new.target; }`,
  `var f = () => super.x;`. `with ({}) { var yield = 1; }` is still skipped, as a `with` statement is read as non-strict
  code. Of test262's 23,979 language files, warning mode refuses 602 more.
- `if (false) g() = { y = 1 };` in non-strict code, `class C { m(a = new import("x")): void; m(a) {} }` and
  `abstract class C { abstract [new import("x")]: number; }` are a `SyntaxError` without a flag.
- A program without such code compiles as before, once. One that has some takes a second compile: TypeScript's
  `typescript.js` under warning recovery, nearly all of it skipped, takes 1.8 seconds of processor time instead of 1.3,
  as long as it takes with the options on.
- The compile profile counts the compile that is kept and not the check, so it is the one it was before too.
