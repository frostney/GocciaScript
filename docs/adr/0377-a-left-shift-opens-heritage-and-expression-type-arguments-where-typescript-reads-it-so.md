# A left shift opens the type arguments of a heritage type or an expression where TypeScript reads it so

**Date:** 2026-12-27
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0289](0289-a-left-shift-after-a-type-name-opens-two-lists-when-a-generic-function-type-head-follows.md),
whose "Where it does not" kept a `<<` in a heritage list and in a call's or `new`'s type arguments a shift;
[ADR 0291](0291-an-interface-declaration-is-read-part-by-part.md), which kept that difference from TypeScript in an
interface's `extends` list; and
[ADR 0368](0368-a-destructured-parameter-s-key-in-a-type-argument-list-is-stepped-over.md), which named the form as
still not read in a call's list
**Related:** [#3073](https://github.com/frostney/GocciaScript/issues/3073),
[Type Annotations: A Generic Function Type as the First Type Argument](../type-annotations.md#a-generic-function-type-as-the-first-type-argument)

## Context

A type argument list whose first argument is a generic function type starts with two `<`, which the lexer reads as
one `<<`. ADR 0289 let that `<<` open both lists in a type, and left it a shift in two places: after the names of a
class's or an interface's `extends` and `implements` lists, and in the type arguments of a call or of `new`. So
`class A implements I<<T>(x: T) => T>, J {}` and `id<<T>(x: T) => T>(f)` were a `SyntaxError`
([#3073](https://github.com/frostney/GocciaScript/issues/3073)), although TypeScript 5.9.3 reads both.

TypeScript reads a heritage type's type arguments as it reads an expression's (`parseTypeArgumentsInExpression`): it
rescans a `<<` so that its first `<` opens the list alone, reads the list, and keeps it only where a token that can
follow type arguments in an expression follows it (`canFollowTypeArgumentsInExpression`). A `,` or a line break can;
a `{` or an `implements` on the list's line cannot. There it reads a shift, and the clause is its error:
`class A extends B<<T>(x: T) => T> {}` is `',' expected`.

## Decision

- **Where.** A `<<` opens the type arguments and the type parameters of a generic function type, as ADR 0289's look
  (`ReadsGenericFunctionTypeHead`) finds them, after a name in a class's `extends` clause, a class expression's and
  an ambient class's included, in an `implements` list and in an interface's `extends` list, and in the type
  arguments of a call, of `new`, of a tagged template and of a value that no call follows. The look's limit of 32
  nested heads holds there too.
- **After a heritage type** the list stands where TypeScript keeps it: before a `,` or a line break. Before a `{` or
  an `implements` on its line it is a `SyntaxError` at the `<<`, with the message that place gives a list it does
  not read (`Expected "{" before class body`, `Expected "," or "{" after implemented interface`,
  `Expected "," or "{" after extended interface`), and a suggestion to put a space between the two `<` or to break
  the line.
- **In an expression** the list closes where a list opened by `<` closes, and each extension reads it where it reads
  that one: a `.js` file after `new` only, and a `.tsx` file as a `.ts` file does but for a value's list, which no
  call follows: there it stands only before a token that starts no operand, so before `as` or before an operand on
  the next line the `<<` stays a shift
  ([ADR 0351](0351-type-arguments-are-read-wherever-typescript-reads-them.md)). The JSX pass asks the parser at a
  `<<` after an operand as at a `<`, so a call's list in a `.tsx` file may hold further generic function types.
  Before a `{` on the list's line no extension reads a list, as in TypeScript.
- **Not after a `typeof` name.** A type query takes its type arguments from a `<` alone, in a call's list as in an
  annotation (ADR 0289).

Not chosen:

- **Keep ADR 0289's rule.** It refuses programs TypeScript accepts, which #3073 asks to read.
- **Read the list before a same-line `{` too.** It would run `class A extends B<<T>(x: T) => T> {}`, which
  TypeScript refuses, and leave the shift with no reading in that place.

## Consequences

- ADR 0289's "Where it does not" no longer holds for heritage lists and for the type arguments of calls, `new`,
  tagged templates and values; what it says of a class's or an interface's own type parameters, which take theirs
  from a `<` alone, still holds. ADR 0291's remaining difference from TypeScript and ADR 0368's "still not read" are
  closed.
- Checks of `scripts/test-cli-parser.ts` that held these forms to the shift now hold them to TypeScript's output,
  and the heritage forms before a same-line `{` stay refused, also in `.tsx` files.
- The heritage scanners, `CollectImplementsClause`, `SkipHeritageNameList`, `SkipAmbientClassExtendsExpression`, the
  class head and the class expression's probe, each call the look once for a `<<` after a name, so a heritage clause
  is read in time that grows with its length.
