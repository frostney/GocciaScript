# A type argument list reads the modifiers TypeScript's parser reads

**Date:** 2026-12-27
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md), whose rule that a form only
TypeScript's parser takes and its checker always reports is not read in a list now leaves out the modifiers before a
name
**Related:** [#3681](https://github.com/frostney/GocciaScript/issues/3681),
[#3689](https://github.com/frostney/GocciaScript/issues/3689),
[ADR 0344](0344-a-committed-type-is-read-by-the-type-grammar.md),
[ADR 0370](0370-a-less-than-sign-in-a-jsx-file-is-read-by-where-it-stands.md),
[Type annotations](../type-annotations.md#angle-brackets-and-jsx)

## Context

TypeScript's parser reads modifiers before the key of an object type's member, the name of a type parameter and the
name of a function type's parameter (`parseModifiers`): `{ public a: T }`, `<readonly T>() => T`,
`(static a: T) => U`. Its checker then reports most of them (TS1070, TS1273). A type annotation and a type alias are
read by the type grammar, which follows the parser, so these forms already ran there.

A call's type arguments are read by a second reader, which decides whether `f<…>(x)` is a call or two comparisons.
Under ADR 0345 it did not read a form that only the checker reports, so `f<{ static a: 1 }>(x)` was two comparisons and
a `SyntaxError`, while `let t: { static a: 1 }` ran. #3689 asks that the two readers answer alike for every word, and
that a test hold them together.

## Decision

- **The list reads the modifiers TypeScript's parser reads, where the type grammar reads them:** before a member's key,
  a type parameter's name and a parameter's name, with the rule of `nextTokenCanFollowModifier` for which word acts as
  one, a second `static` as a name, and `isTypeMemberStart` for which member may start with one.
- **Both readers take that rule from one place** (`TokenCanFollowModifier` and `TypeModifierKind` in the type grammar
  unit), so a change to it changes both.
- **A modifier written with an escape is refused by both,** as TypeScript reports it (TS1260).
- **The other forms ADR 0345 names stay unread:** a parameter's default and a computed name that holds an expression
  other than a word and its members.
- **In a `.tsx` file the JSX pass asks the parser for a value's list and for an optional call's,** as it asks for a
  call's (ADR 0370), so it reads them exactly where the parser does.

## Consequences

- `f<{ static a: 1 }>(x)` and `f<<readonly T>() => T>(x)` are calls, as in TypeScript's output, and
  `const f = <abstract T>(x: T) => x;` runs. TypeScript's checker refuses each.
- `tests/built-ins/Goccia/ast/type-keyword-readers.js` reads every keyword, plain and escaped, in each place both
  readers read a word, as an annotation and as a call's list, and fails where the two answer differently.
