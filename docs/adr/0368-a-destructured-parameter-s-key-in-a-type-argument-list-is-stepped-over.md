# A destructured parameter's key in a type argument list is stepped over as an expression

**Date:** 2026-12-26
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md), whose reader took only a name
or a literal as the computed key of a destructured parameter
**Related:** [#2680](https://github.com/frostney/GocciaScript/issues/2680),
[ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md),
[Type annotations](../type-annotations.md#angle-brackets-and-jsx)

## Context

In `f<({ [a + b]: [c] }: T) => void>(x)` the key `a + b` is an expression in a list of types. TypeScript reads it, and
so did GocciaScript until ADR 0345's reader became the only judge of a list. That reader looks ahead at a `(`: it
tries a parameter list and, when no `=>` follows, goes back and reads a parenthesized type. An expression can hold
another list with such a key, so reading keys before that choice was made could read each level twice, and the work
would double with every level. The reader therefore left such keys out, and the list was a `SyntaxError`.

Hardly any comparison is at stake. A `(` with a parameter list and a `=>` after it is an arrow function, which can be
the right side of a `<` only in parentheses of its own, as in `a < (({ [b + 1]: x }) => x) > (c)`. TypeScript reads a
call there, and so did the reader for a key that is a name.

## Decision

- **A key that is more than a name or a literal is stepped over by the check that annotations use**
  (`SkipTypeExpression`), and a `;` outside a function's or a class's body and outside an object type is refused as it
  is there. So `[a b]` and `[a; b]` are no keys, and the list is an expression.
- **What a key was read as is remembered by its offset:** where it ends and how its regular expressions and templates
  lexed, or that its brackets hold no expression. A key met again is stepped over by that, so keys inside keys do not
  multiply the work, and a later reading cannot answer otherwise than the first.
- **What follows a pattern settles what its `(` opens.** With a `:`, `,`, `?` or `=` after it, the `(` is a parameter
  list, as in TypeScript's `isUnambiguouslyStartOfFunctionType`, and is not read again as a type. A pattern with a `)`
  after it and no `=>` is read again, as the mapped type `({ [K in T]: V })` is.
- **The tokens stay when the reader goes back to that `(`.** An outer pass, such as the check of an annotation, can be
  reading the same tokens, so the reader neither drops them nor joins a `>` that the pass has split.
- **A list inside a key goes on counting the nesting depth of the list around it,** so the parser's nesting limit
  holds for both together.

## Consequences

- One of the two forms that ADR 0345's reader left out although TypeScript accepts them is read now. The other, a
  generic function type straight after the list's `<`, is still not read.
- In a list, `(({ [b + 1]: x }) => x)` is a type now where it was an arrow function, as `((x) => x)` already was.
- The check of an expression among types takes a `{` for an object type, whose members a `;` can end, after `as`,
  after `satisfies`, and after a `<` when a token that can go on in a type argument list follows the `}`. This holds in
  annotations too. Elsewhere it still takes it for an object literal, so a key such as `(y: { a: A; b: B }) => y` is not
  read; with `,` between the members it is. The members are not checked, so `[f<{ a: A; n++ }>(b)]` and
  `[a < { b; c } > d]` are let through.
- In brackets or a template in a key, a `/` after type arguments that no `(` follows starts a regular expression, in
  annotations too. So `[new C<T> / 2]` is read and `[(new C<T> / 2)]` is not
  ([#3643](https://github.com/frostney/GocciaScript/issues/3643)).
- A list that turns out to hold no types drops the tokens it read, as before. Comparisons nested in such keys therefore
  cost the square of their depth, which the nesting limit bounds.
- What the check lets through in an annotation it lets through here, such as a missing operand in `[a +]`
  ([#3598](https://github.com/frostney/GocciaScript/issues/3598)).
- `verifyTypeArgumentProbeBound` in `scripts/test-cli-profiling.ts` checks the cost of nested keys.
