# A type argument list is decided by reading it as types

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0307](0307-the-jsx-transformer-asks-the-parser-where-a-new-expression-s-type.md), whose decision that
the JSX transformer asks the parser stands. This replaces the two readers it describes and what is remembered of a `<`.
**Related:** [#2680](https://github.com/frostney/GocciaScript/issues/2680), [Type annotations](../type-annotations.md#angle-brackets-and-jsx)

## Context

`a < b > (c)` is a call with a type argument, and `a < b + 1 > (c)` is two comparisons. The parser had two ways to
tell them apart. A reader took the list as types but did not know every type form. When it gave up, a scan over the
tokens decided: it looked for tokens that no type holds, and only at the list's top level. So
`new Foo < (b - 1) > (c)` was read as type arguments and gave the new object instead of `false`. A stricter scan would
have turned types away, because many tokens, such as `new`, `-`, `?` and `as`, stand in both.

## Decision

- **The list is type arguments when the reader takes all of it as types,** and the token after its `>` can follow such
  a list. There is no second opinion: what the reader does not take is parsed as an expression, and the `<` compares.
- **The reader knows the type forms TypeScript accepts in a list,** apart from those that
  [Type annotations](../type-annotations.md#angle-brackets-and-jsx) names. A form that only TypeScript's parser takes
  and its checker always reports is not read.
- **Every list in an expression goes through the same reader:** a call's in a TypeScript file, and a `new` expression's in
  a JavaScript file too. Two things differ: which tokens may follow the list, and that a template literal type with
  substitutions is a type in TypeScript files alone.
- **The reader never reads a type twice.** Where it has to look ahead and go back, it goes back over a word or two, or
  over a destructuring pattern, whose computed keys are a name or a literal for that reason. So a list costs tokens in
  proportion to its length.
- **What each `<` opens is remembered by its offset.** It is recorded as nothing when the reader reaches it and
  corrected when its list closes, so one that ends in an expression, in a lexer error or past the nesting limit needs
  no record of its own. A chain of `<` stays linear where the parser reads it for the first time. Inside a group it has
  read ahead, such as a parameter's default, the record does not apply and the cost grows with the square, as before.
- **Types nest as deep as the parser's own limit allows,** `MAX_NESTING_DEPTH` (1024 levels, 256 in a WebAssembly
  build), not to a limit of the reader's.
- **A JSX element's type arguments keep their own rule:** after a tag name no comparison is possible, so only the
  brackets are paired.

## Consequences

- When a list nests past the limit, the lists inside it compare without being read on their own. So a list that is
  itself nested almost to the limit is not read inside another `<`.
- `a < -1 > (c)` in a TypeScript file is a call, as in TypeScript, since `-1` is a literal type.
- A new type form in TypeScript has to be added to the reader. Until then a list that holds it is read as an
  expression, which most often is a `SyntaxError`.
- `verifyTypeArgumentProbeBound` in `scripts/test-cli-profiling.ts` checks the cost.
