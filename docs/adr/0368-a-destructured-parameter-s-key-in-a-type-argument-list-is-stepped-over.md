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

- **What follows the pattern decides before its key is read.** At a key that is more than a name or a literal, in the
  first parameter after a `(` that could open a type, the parser pairs the brackets of the whole pattern and looks at
  the token after it. A `:`, `,`, `?` or `=`, or a `)` with a `=>` after it, makes the `(` a parameter list, as in
  TypeScript's `isUnambiguouslyStartOfFunctionType`, and there is no second reading. Anything else makes it a type,
  such as the mapped type `({ [K in T]: V })`.
- **The key is stepped over by the check that annotations use** (`SkipTypeExpression`), and a `;` outside a function's
  or a class's body is refused as it is there. So `[a b]` and `[a; b]` are no keys, and the list is an expression.
- **What a key holds is remembered by its offset.** A key met again has only its brackets paired, so keys inside keys do
  not multiply the work.
- **A list inside a key goes on counting the nesting depth of the list around it,** so the parser's nesting limit
  holds for both together.

## Consequences

- Of the forms TypeScript accepts in a list, only a generic function type straight after the list's `<` is not read.
- In a list, `(({ [b + 1]: x }) => x)` is a type now where it was an arrow function, as `((x) => x)` already was.
- A list with such a key can cost a second look at its patterns. The look records the groups it passes, so a look from
  a pattern inside another steps over them (ADR 0264). A `/` or a template with a substitution in the pattern drops the
  tokens the look read, since they can lex apart, and patterns that nest around one cost the square of their depth.
- What the check lets through in an annotation it lets through here, such as a missing operand in `[a +]`
  ([#3598](https://github.com/frostney/GocciaScript/issues/3598)).
- `verifyTypeArgumentProbeBound` in `scripts/test-cli-profiling.ts` checks the cost of nested keys.
