# The parser reads a token it asks for by name as an operator first

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0329](0329-a-declaration-head-reads-the-token-after-its-name-as-a-punctuator.md), whose head readings
stand. This ADR applies the same reading wherever the parser asks for one particular token, and settles the cases ADR
0329 left open.
**Related:** [#3438](https://github.com/frostney/GocciaScript/issues/3438),
[#2694](https://github.com/frostney/GocciaScript/issues/2694),
[Type annotations](../type-annotations.md)

## Context

The parser scans each token once, when it first asks for it, under a lexical goal. A `/` is the only token the goal
changes: under the RegExp goal it starts a regular expression, under the Div goal it is an operator. Unless a reader
names a goal, the token is scanned under the RegExp goal.

ADR 0329 has the head of a declaration read the token after its name as a punctuator. Every other place that asks for
one particular token still scanned the next token as if an expression could start there: after `if`, after a property's
name, a binding's name or `catch`, and inside named imports. So `if / 2` was `Unterminated regular expression literal`
at the end of the line, where `if + 2` is `Expected "(" after "if"` at the `+` (#3438).

ADR 0329 also left these open:

- the list of a type alias, so `type T<U>> = number;` was `Unexpected ">>" in type syntax`;
- a `/` in a class field's type;
- the heads of a `declare function` and of a function that `--warning-unsupported-features` skips.

## Decision

- **A reader that asks for one particular token reads a token not yet scanned as an operator.** `Check`, `Match`,
  `CheckNext`, `Consume`, the checks for a contextual keyword and the ASI check for a line break all scan it under the
  Div goal. When the token is a `/` or `/=`, it is not the token asked for. The reader hands it back unscanned and goes
  on as it would after a `+`. If it then refuses the token, it reports the error at the `/`, as does every error raised
  at the cursor. Where an expression can start, the reader of that expression scans the `/` again under its own goal,
  so a regular expression there reads as before. A later ask at the same place answers from the slash given back,
  without scanning it again.
- **After a complete type, an arithmetic, equality, logical or assignment operator is refused where it stands.** The
  list is `+`, `-`, `*`, `/`, `%`, `**`, `==`, `!=`, `===`, `!==`, `<=`, `&&`, `||`, `??`, `^`, `++`, `--` and the
  compound assignments other than `<<=`, `>>=` and `>>>=`. Those, `>=`, `instanceof`, `?`, `!` and `~` are not in it:
  a `>=` or `>>=` can close a type argument list before its `=`, and the others stay open with #2694. `class C { x: number + 2 }` is
  `Unexpected "+" after the type "number"` at the `+`; only a type that is one name or keyword is named. Before that, the type is checked up to the operator, so an
  earlier defect gets its own error. This holds for committed annotations: bindings, parameters, return types, class
  fields and `catch`, and the parameters and return type of an arrow function, whose guess steps over the operator as
  it steps over a `+`. It does not hold for `as` and `satisfies`, where an operator ends the type.
- **A type alias's list closes at its own `>`**, as a head's list does under ADR 0329. `type T<U>> = number;` is
  `Expected "=" after type alias name or its type parameters` at the second `>`.
- **The readers that skip a `declare function` and a function that warning mode drops read the token after its name
  and after its type parameters as a punctuator.** So do the start of a class member, before and after its decorators,
  and the token after `async` in an object literal.

The alternative was ADR 0329's way: a reading at each place that asks for a token. A single reading in the readers that
ask covers every place, including places added later, and scanning a token as an operator is the same at every place.

## Consequences

- A source that was refused is still refused. Where the parser asks for one token, a `/` or `/=` gets the message and
  the position a `+` gets.
- Two kinds of place keep a `/` as the start of a regular expression. One is where an expression can start, such as
  after `throw` or `export default`, where it is one. The other is a declaration that is skipped without being read,
  such as `declare let a / 2;` or a type alias's type, `type T = number / 2;`, where a `+` is not refused either
  (#2693).
- A differential run compared `main` and this change on every program in the repository's tests, benchmarks and
  examples, on generated programs and on mutations of them, in `.js`, `.ts`, `.jsx` and `.tsx`. The runs covered
  default, `--compat-asi` and `--warning-unsupported-features`. No valid program reads differently, and no refused
  program runs.
- A decorator's own expression is a primary expression and a chain of calls and members. A `/` after it is given back:
  `@dec / 2 class C {}` and `class C { @dec / 2 m() {} }` get the error a `+` gets. What a decorator may hold is
  #3471.
- An annotation that went on through an operator and erased it is refused at that operator. Examples are
  `let x: number + 2;`, `function f(a: number + 2) {}`, `function f(): number + 2 {}`, `catch (e: unknown + 2)` and
  `let v: / number = 1 / 2;`, where the regular expression was taken into the type. A type after `as` that starts with
  a `/` is refused too: `a as / number / 2`. TypeScript's grammar has no such type; TypeScript itself
  was not run on them. This settles the operator rows of #2694 at an annotation's own level. Its rows inside brackets
  stay open, and so does a type that starts with another operator (#3470).
- Under ASI, a `/` on the line after a token that can end a statement still starts a regular expression: `let a`, then
  `/re/.test(c)` on the next line.
