# An enum member without an initializer counts up from the member before it

**Date:** 2026-12-22
**Area:** `parser`, `compiler`
**Related:** [#1551](https://github.com/frostney/GocciaScript/issues/1551), [Language: Enum Declarations](../language.md#enum-declarations-stage-1), [ADR 0271](0271-an-enum-declaration-defines-its-members-on-the-enum-itself.md)

## Context

GocciaScript's `enum` follows the [enum proposal](https://github.com/tc39/proposal-enum) (Stage 1), which requires an
initializer on every member. Its README removes TypeScript's auto-initializers on purpose: "this behavior is
contentious amongst some TC39 delegates and has been removed from this proposal", because a member added in the middle
of an enum renumbers the ones after it, and it leaves a later form (`enum Numbers of Number { … }`, `auto enum`) to a
future proposal. GocciaScript followed it: `enum E { A, B }` was `Expected "=" after enum member name`, and the language
reference listed auto-initializers as not supported.

TypeScript source uses them often, and a `.ts` file with one could not be run or read through `goccia:ast`'s
`parse()` ([#1551](https://github.com/frostney/GocciaScript/issues/1551)). Asked whether `parse()` should accept
`enum E { A, B }` (parse only, support everywhere, or keep refusing), the owner answered on 22 Dec 2026: "Let's
support it".

TypeScript (compared with 7.1.2, `tsc --target es2022`) numbers a member without an initializer 0 when it is the
first, and the previous member's value plus one when that value is a number its checker can compute
(`enum E { A = 1.5, B }` makes `B` 2.5). After a member whose value is a string, or a number it cannot compute
(`A = s.length`), it reports `TS1061: Enum member must have initializer`.

## Decision

A member may leave out its initializer. Its value is 0 when it is the first member, and the previous member's value
plus one when that value is a Number. The enum object keeps the proposal's shape ([ADR 0271](0271-an-enum-declaration-defines-its-members-on-the-enum-itself.md)): a
null prototype, non-writable members, an iterator in declaration order, no reverse mapping.

When the previous value is no Number there is nothing to count from:

- **Seen by the parser** — when the previous member's initializer is a literal of another type (a string, a template,
  a BigInt, a boolean or `null`, parenthesized or not), the member is a `SyntaxError` at its name, before any code
  runs, as TypeScript's `TS1061` is.
- **Seen when the declaration runs** — otherwise the compiler counts at run time: it checks that the previous value is
  a Number (`typeof` is `"number"`, so a `Number` object is not one) and throws a `TypeError` at that member when it is
  not, before the initializers after it run. Both errors say `Enum member 'B' has no initializer, and the member
  before it, 'A', is not a number`.

Where the previous value is a Number the compiler knows (a numeric literal, or a member it counted from one), it
writes the counted value into the bytecode; otherwise it emits the check and the add. The `TypeError` is a new kind of
`opThrowConst` (B = 4, the message in the constant table), so the `.gbc` format version moves to 208.

## Consequences

- `enum E { A, B, C }` and TypeScript's numbering in general run, and `goccia:ast` reads them: an auto-initialized
  member has no initializer node.
- GocciaScript counts from a Number an initializer computes when the declaration runs (`A = s.length, B`), where
  TypeScript refuses it because its checker cannot compute it. That keeps the rule one sentence long and needs no
  constant evaluator in the parser; such a file is valid TypeScript only with an explicit initializer, so no
  TypeScript program changes meaning.
- This goes beyond proposal-enum, which may later choose another form (`of Number`, `auto enum`). A future proposal
  that settles one is a new decision.
- The value check of [ADR 0271](0271-an-enum-declaration-defines-its-members-on-the-enum-itself.md) (Number, String,
  Symbol or BigInt, after every initializer ran) is unchanged; the auto-initializer check runs at its member, so
  `enum E { A = {}, B }` reports `B`'s missing initializer rather than `A`'s value.
