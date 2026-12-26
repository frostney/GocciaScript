# Type arguments are read wherever TypeScript reads them

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md), whose reader decides alone
whether a list holds types; this adds where a list may close without a call. And
[ADR 0333](0333-the-arrow-probe-reads-a-default-with-the-scan-for-expressions-among-type-syntax.md), whose last
consequence, that the body of a return-typed arrow between a conditional's `?` and `:` is scanned by counting brackets,
this replaces.
**Related:** [#3443](https://github.com/frostney/GocciaScript/issues/3443),
[#3475](https://github.com/frostney/GocciaScript/issues/3475), [#3523](https://github.com/frostney/GocciaScript/issues/3523),
[Type annotations](../type-annotations.md#angle-brackets-and-jsx)

## Context

The parser read a TypeScript type argument list in an expression in two places only: before a call's `(` or a template,
and after `new`. TypeScript reads one in three more. A value takes one without a call (`const g = f<string>;`, an
instantiation expression), and the emitted JavaScript is the value alone. A decorator's call takes one
(`@d<string>()`). And where the parser looks ahead for the end of a return-typed arrow's body inside a conditional, any
list with a comma ended the body at the comma, so `c ? (x): T => f<string, number>(x) : b` was a `SyntaxError`.

## Decision

- **A value's list closes where TypeScript closes it** (`canFollowTypeArgumentsInExpression`), as a `new` expression's
  already does: before a line break, a binary operator or a token that cannot start an expression, and never before `<`,
  `+`, `-` or a token that starts with `>`. Unlike after `new`, a `/` on the same line keeps the comparison too:
  `a < b > /x/.test(s)` runs as comparisons with a regular expression today, and a test holds it; TypeScript reads a division
  there and then refuses the rest. Two more than after `new`: a `[` on the next line, which indexes the value, and a
  `?.` before a call or an index. A `.`, and a `?.` before a name, keep the comparison: TypeScript reports a member
  access after the list (TS1477). JavaScript files read none of it. A `.tsx` file reads the list only before a token
  that no operand starts with: the issue asks that nothing that runs in a `.tsx` file changes, and before a line break,
  a `[`, a `/`, `as`, `satisfies` or a name, `a < b > c` runs there as comparisons today.
- **The list is erased and recorded on the value,** as an `as` assertion is (`takInstantiation`), so `goccia:ast` reports a
  `TSInstantiationExpression` around it and the parser can tell the value from a reference: it is no assignment, update,
  destructuring or parameter target, as in TypeScript.
- **A decorator's call reads its list with the call's reader,** limited to a list that a `(` follows. A decorator that is
  no call takes none, as the issue asks, though TypeScript's parser also reads `@d<T>` before a line break.
- **The probe that finds the end of a return-typed arrow's body reads type syntax with the parse's own readers:** a
  call's, a value's and a `new` expression's type arguments, the type of an `as` or `satisfies` assertion, and a generic
  arrow's type parameters, each only outside every bracket. After an asserted type or a postfix update a `<` stays a
  comparison, as the parse reads it after an assertion and as the probe read it before. It keeps counting brackets for
  the rest, so a chain of such conditionals is read once, as before. Its type argument reads share one record of what
  each `<` opens.

## Consequences

- In a `.ts` file a list before a line break ends the expression where the next line starts with an operand other
  than a `(`, a template, a `[` or a `/`, which go on with the value: `const t = a < b >` and `c` on the next line is
  `a<b>` and a statement `c` under `--compat-asi`, and a `SyntaxError` without it, where it was one comparison; the
  same list after `new` already did this. So is `a < b > as` the start of an assertion. A `.tsx` file keeps each of
  these comparisons, where TypeScript's `.tsx` reads the list.
- Every `<` after an operand in a TypeScript file was already read by the call's reader; the value's rule asks the same
  read a wider question, so it adds no reads.
- The body probe reads each type argument list in the body once more than the parse does, and each asserted type once
  more, as it already read each token of the body. The parse itself still reads a line of comparisons in such a body
  once from each `<`, since the probe has lexed the tokens after it, and a nest of such conditionals in each other's
  consequents is scanned once for each level, as before this change (#3553).
- A body that now reads through a type argument list with a comma can take the `:` of a `case` label as the
  conditional's: `case c ? (x): T => f<a, b>(x) : stmt` in a `.ts` or `.tsx` file, and `new A<a, b>(x)` there in any
  file, `.js`, `.jsx` and `.mjs` too, ran as comparisons, because the comma ended the body, and is now the arrow and a
  `case` without its `:`. TypeScript reads it so, and the form with one type argument was refused already.
