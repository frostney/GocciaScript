# A type argument list is decided by reading it as types

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Related:** [#2680](https://github.com/frostney/GocciaScript/issues/2680),
[ADR 0307](0307-the-jsx-transformer-asks-the-parser-where-a-new-expression-s-type.md),
[Type annotations](../type-annotations.md#angle-brackets-and-jsx)

## Context

`a < b > (c)` is a call with a type argument, and `a < b + 1 > (c)` is two comparisons. The parser had two ways to
tell them apart. A reader took the list as types but did not know every type form. When it gave up, a scan over the
tokens decided: it looked for tokens that no type holds, and only at the list's top level. So
`new Foo < (b - 1) > (c)` was read as type arguments and gave the new object instead of `false`. A stricter scan would
have turned types away, because many tokens, such as `new`, `-`, `?` and `as`, stand in both.

## Decision

- **The list is type arguments when the reader takes all of it as types,** and the token after its `>` can follow such
  a list. There is no second opinion: what the reader does not take is an expression, and the `<` compares.
- **The reader knows every type form TypeScript accepts in a list,** apart from the two that
  [Type annotations](../type-annotations.md#angle-brackets-and-jsx) names. A form that only TypeScript's parser takes
  and its checker always reports is not read.
- **Calls, `new` expressions and JavaScript files use the same reader.** Two things differ: which tokens may follow the
  list, and that a template literal type with substitutions is a type in TypeScript files alone.
- **All that the reader reads a second time is a name or a destructuring pattern,** neither of which holds a type, so a
  list costs tokens in proportion to its length.
- **What each `<` opens is remembered by its offset.** It is recorded as nothing when the reader reaches it and
  corrected when its list closes, so one that ends in an expression, in a lexer error or past the nesting limit needs
  no record of its own. A chain of `<` stays linear.
- **Types nest as deep as the parser's own limit allows,** not to a limit of the reader's.

## Consequences

- `a < -1 > (c)` in a TypeScript file is a call, as in TypeScript, since `-1` is a literal type.
- A new type form in TypeScript has to be added to the reader. Until then a list that holds it compares.
- `verifyTypeArgumentProbeBound` in `scripts/test-cli-profiling.ts` checks the cost.
