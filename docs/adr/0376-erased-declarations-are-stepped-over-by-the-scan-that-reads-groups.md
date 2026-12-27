# Declarations that are erased whole are stepped over by the scan that reads groups

**Date:** 2026-12-27
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0375](0375-groups-in-arrow-parameters-and-in-types-are-read-as-the-parse-reads-them.md), whose last
consequence it lifts
**Related:** [#3664](https://github.com/frostney/GocciaScript/issues/3664),
[ADR 0356](0356-a-skipped-type-declaration-is-read-by-the-type-grammar.md),
[Type annotations](../type-annotations.md)

## Context

A type alias, an interface and most `declare` declarations are not parsed. The parser steps over their tokens to find
where they end, and the type grammar then checks the tokens it passed (ADR 0356). That step chose between a division and
a regular expression from the token before a `/`, and after a `>` it expected an operand. So
`type A = { [new Box<number> / 2]: string }` was a `SyntaxError`, while the same key in an annotation was read.

## Decision

The step uses the scan of ADR 0375 for every group and template it meets: a type alias's and an ambient variable's or
function's brackets, the templates in an ambient class's superclass, and the whole `{ … }` body of an interface, an
ambient class, a namespace, a module and `declare global`.

A group whose brackets do not pair by their kinds is stepped over token by token, as before, so what reports a bracket
that does not match still does.

## Consequences

- A `/` after type arguments or an asserted type divides in these declarations. What the type grammar refuses is
  refused as before: a computed key in `declare class`, `declare function`, `declare const`, `let` and `var` may only be
  a literal or a name and its members, so `declare class A { [new Box<number> / 2]: string }` is
  `Unexpected "new" in a computed property name`.
- The scan does more for each token than the step did. A source of 6,000 interfaces takes about a fifth more processor
  time to parse; TypeScript's `lib.dom.d.ts` takes the same.
- In a namespace, a module or `declare global`, whose body no grammar reads, and in an object literal that an ambient
  class extends, a parenthesis or square bracket that does not match is still erased with the declaration.
