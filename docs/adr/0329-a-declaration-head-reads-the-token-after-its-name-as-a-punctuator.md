# The head of a declaration reads the token after its name as a punctuator

**Date:** 2026-12-24
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0298](0298-a-declaration-head-checks-its-name-and-ends-its-type-arguments.md), which decided this for
the token after a class's or a method's type parameters and left the function's head and the token after a plain name
open. The rest of ADR 0298 stands.
**Related:** [#3136](https://github.com/frostney/GocciaScript/issues/3136),
[#3137](https://github.com/frostney/GocciaScript/issues/3137),
[Type annotations](../type-annotations.md)

## Context

ADR 0298 has a declaration's head read the token after a class's or a method's type parameter list, so a `/` there is
an operator in the wrong place. After the name of a class, a class member, an enum or a type alias, and everywhere in a
function's head, a `/` still started a regular expression. `class C / 2 {}` and `function f<T> / 2 () {}` were
`Unterminated regular expression literal` at the end of the line (#3136).

The lexer takes the longest operator, so a list closed right before another operator ends in `>>`, `>=` or `>>=`. A list
in type syntax split off as many `>` as it had open and left a longer operator whole. `class C<T>>= 2 {}` was therefore
reported at the `<`, as a list that nothing closes (#3137).

## Decision

- **The token after the name or the type parameters of a declaration is read as a punctuator.** This holds for a class,
  a class member, a function, an interface, an enum and a type alias. No expression can start there, so a `/` or `/=` is
  the `SyntaxError` any other operator there is, at that token.
- **A head's list closes at its own `>`, whatever is attached to it.** The rest of the operator is the next token, and
  the head reports it: `class C<T>>= 2 {}` is `Expected "{" before class body` at the `>=`. This holds for type
  parameters and for the type arguments of a heritage clause. Lists that nest (`class C<T extends A<B>> {}`) close as
  before.
- **A probe may split an operator the same way.** Where the source can still be an expression, as in `a < b >> c`, the
  parser reads the list on trial and puts the lexer back when the trial fails.

The alternative for a list was to report the `<` with a better message. The `<` is closed, so that would still point
away from the mistake.

## Consequences

- A source that a head refuses is refused as before; only the message and its place change. No source that ran stops
  running.
- The new reading lets two valid heads through that were refused: a class method named `async` with type parameters
  (`async<T>(a: T) {}`), and the expression `function* <T>() {}`, `async` or not, in a `.tsx` file.
- A type alias's list keeps its own message, `Unexpected ">>" in type syntax`, and a `/` in a field's type still starts a
  regular expression.
- A reader of its own skips the head of a `declare function`, and of a function that `--warning-unsupported-features`
  drops because `--compat-function` is off. It still starts a regular expression at a `/` after the name.
- [#3438](https://github.com/frostney/GocciaScript/issues/3438) tracks what these last two points leave.
