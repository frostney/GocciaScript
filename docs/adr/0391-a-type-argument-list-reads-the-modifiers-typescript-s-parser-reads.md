# A type argument list reads the modifiers TypeScript's parser reads

**Date:** 2026-12-27
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md) and
[ADR 0354](0354-class-member-modifiers-are-read-where-typescripts-parser-reads-them.md), whose rule that a list does not
read a form that only TypeScript's parser takes and its checker always reports now leaves out the modifiers before a
name and an `asserts x` predicate
**Related:** [#3681](https://github.com/frostney/GocciaScript/issues/3681),
[#3689](https://github.com/frostney/GocciaScript/issues/3689),
[ADR 0344](0344-a-committed-type-is-read-by-the-type-grammar.md),
[ADR 0370](0370-a-less-than-sign-in-a-jsx-file-is-read-by-where-it-stands.md),
[Type annotations](../type-annotations.md#angle-brackets-and-jsx)

## Context

TypeScript's parser reads modifiers before the key of an object type's member, the name of a type parameter and the
name of a function type's parameter (`parseModifiers`): `{ public a: T }`, `<readonly T>() => T`,
`(static a: T) => U`. Its checker then reports most of them (TS1070, TS1273). It reads a type predicate wherever a
type starts, `asserts x` included, and its checker reports one outside a return type (TS1228).

Before this decision the engine read these forms in three ways. A type alias, which is erased whole, took all the
modifiers. A type annotation took `static`, `readonly` and `export` before a member's key and a parameter's name, and
those and `in`, `out` and `const` before a type parameter's name, so `let t: { public a: T };` was
`Unexpected "a" after the type "public"`. A call's type arguments, which a second reader reads to decide whether
`f<…>(x)` is a call or two comparisons, took `readonly` before a member's key, `in`, `out` and `const` before a type
parameter's name, none before a parameter's name, and no `asserts x`: under ADR 0345 it did not read a form that only
the checker reports, so `f<{ static a: 1 }>(x)` and `f<asserts A>(x)` were two comparisons and a `SyntaxError`.
Issue #3689 asks that the readers answer alike for every word, and that a test hold them together.

## Decision

- **An annotation reads every modifier TypeScript's parser reads before a member's key, a parameter's name and a type
  parameter's name, as a type alias does,** so `let t: { public a: T };` runs.
- **The list reads the modifiers TypeScript's parser reads, where the type grammar reads them:** before a member's key,
  a type parameter's name and a parameter's name, with the rule of `nextTokenCanFollowModifier` for which word acts as
  one, a second `static` as a name, and `isTypeMemberStart` for which member may start with one.
- **The list reads an `asserts x` predicate where the type grammar reads one,** `f<asserts A>(x)` among them.
- **Both readers take the modifier rule from one place** (`TokenCanFollowModifier` and `TypeModifierKind` in the type
  grammar unit), so a change to it changes both.
- **A modifier written with an escape is refused by both,** as TypeScript reports it (TS1260).
- **The list still leaves unread the other forms only the checker reports,** such as a parameter's default and a
  computed name that holds an expression other than a word and its members. The
  [type annotations page](../type-annotations.md#angle-brackets-and-jsx) names the main forms the two readers read
  differently.
- **In a `.tsx` file the JSX pass asks the parser for a value's list and for an optional call's,** as it asks for a
  call's (ADR 0370), so it reads them exactly where the parser does.

## Consequences

- `f<{ static a: 1 }>(x)`, `f<<readonly T>() => T>(x)` and `f<asserts A>(x)` are calls, as in TypeScript's output,
  and `const f = <abstract T>(x: T) => x;` runs. TypeScript's checker refuses each.
- An arrow's type parameters start with a name or `const`, as TypeScript's parser looks for them
  (`isParenthesizedArrowFunctionExpression`), so `<in T,>(x: T) => x`, which ran before, is refused.
- `tests/built-ins/Goccia/ast/type-keyword-readers.js` reads every keyword, plain and escaped, in each place both
  readers read a word, as an annotation and as a call's list, and fails where the two answer differently.
