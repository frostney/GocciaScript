# An ambient class, enum, namespace or module is read up to its body

**Date:** 2026-12-22
**Area:** `parser`, `types as comments`
**Related:** [#3108](https://github.com/frostney/GocciaScript/issues/3108),
[#3075](https://github.com/frostney/GocciaScript/issues/3075),
[#3113](https://github.com/frostney/GocciaScript/issues/3113),
[#3114](https://github.com/frostney/GocciaScript/issues/3114),
[#2828](https://github.com/frostney/GocciaScript/issues/2828),
[ADR 0289](0289-a-left-shift-after-a-type-name-opens-two-lists-when-a-generic-function-type-head-follows.md),
[ADR 0291](0291-an-interface-declaration-is-read-part-by-part.md),
[Type annotations](../type-annotations.md)

## Context

A `declare` declaration has no run-time effect, so the parser erases it. ADR 0291 reads an `interface` head part by
part and asks for its body. The ambient forms with a body did not: after an ambient class's `extends` expression, and
from the keyword of `declare enum`, `declare namespace` and `declare module`, the skip walked to the next `{` or `;`
outside every bracket without asking what the tokens were. With no body it erased the statements it passed, and took
the next block for the body (#3108, #3075). This file printed only `after`:

```ts
declare namespace Shapes
console.log("one");
{ console.log("two"); }
console.log("after");
```

TypeScript 5.9.3's parser rejects each of these sources at the token after the head. The body may start on a later
line, so a walk that stopped at a line break would not be right either.

## Decision

**Each head is read part by part, as ADR 0291 reads an interface's, and then its `{` is asked for.** An ambient class
has its name, its type parameters, an `extends` expression and an `implements` list; an enum has its name; a namespace,
or a module named by an identifier, has a name whose parts after a `.` may be reserved words
(`declare namespace A.default`). The `{` may be on the head's line or a later one. Any other token there is a
`SyntaxError` at that token, with and without `--compat-asi`, and nothing of the file runs:

- `Expected "{" before class body`
- `Expected "{" after enum name`
- `Expected "{" after namespace name`, `Expected "{" after module name`, and `Expected namespace name after "."` or
  `Expected module name after "."`

The same holds after `export declare`, for `declare abstract class` and `declare const enum`, and inside a block or a
function body.

**A module named by a string has its body or ends where a statement ends**, as `declare global` does: at a `;`, at a
`}` or the end of the source, or under `--compat-asi` at a line break. Any other token there is
`Expected "{" or ";" after module name`.

**An ambient class's `implements` list is read as an interface's `extends` list is** (ADR 0291), with its own words:
an entry is a name or a qualified name, with or without type arguments, and after it comes a `,` or the `{`. That is
how a class that is not ambient reads its `implements` list, with the messages
`Expected interface name after "implements"`, `Expected interface name after ","` or `after "."`, and
`Expected "," or "{" after implemented interface`.

**An ambient class's `extends` expression ends where an expression would.** A `.` or a `?.` needs a name after it, and
an operator, a `;` or a closing bracket starts no expression, so `declare class C extends A.` and
`declare class C extends +` are refused at the token there, with the messages a class that is not ambient gives:
`Expected property name after "."` and `Expected expression`. Read as before, such an expression had no end, and a
block on the next line was taken for the body.

**What TypeScript's parser reads and its checker refuses is refused here too, as for a class that is not ambient.**
TypeScript's parser reads an `extends` list and an `implements` entry as expressions, and its checker refuses a second
`extends` type (TS1174), an entry that is no name (TS2500), `extends` after `implements` (TS1173), a second
`implements` (TS1175), a `,` before the body (TS1009) and an empty list (TS1097). A class that is not ambient already
refuses each, and nothing would use the expression an ambient head held, so each is a `SyntaxError`:
`declare class C extends A, B {}`, `implements A["b"]`, `implements (A)`, `implements A(B)`,
`implements A extends B`, `implements A implements B`, `implements A, {}` and `implements {}`.

**No expression starts where the head is read**, so a `/` that the head reads itself is a punctuator and the error is at
it, not at a regular expression that does not end. The token after a module's string under `--compat-asi` is read
otherwise on purpose: a statement may start on the next line, so that token is read as a statement's first token is, as
after `declare global`, and a regular expression on the next line stays one. The token after type parameters or after
the `extends` expression's type arguments is read by the reader of those lists, which still takes a `/` there for the
start of a regular expression, as it does for a class that is not ambient
([#3113](https://github.com/frostney/GocciaScript/issues/3113)).

### Rejected

- **Ending the skip at a `;`, a line break or the first token no head can hold.** It needs a list of what a head may
  hold, which is the grammar above written a second way, and a line break ends no head.
- **Reading the declarations inside a `declare namespace` or `declare module` body**, as ADR 0291 declines for an
  interface there. The body is skipped from its `{` to the `}` that closes it and erases nothing outside it.
- **Checking a namespace's name further in the same change.** `declare namespace debugger {}`, a reserved word written
  with a Unicode escape (`\u0063lass`) and `declare namespace "m" {}` are still read as before; TypeScript's parser
  refuses all three
  ([#3114](https://github.com/frostney/GocciaScript/issues/3114)).

## Consequences

- A file with an ambient class, enum, namespace or module that has no body no longer compiles. Before, the statements
  after `declare class C`, `declare class C implements A`, `declare enum E`, `declare namespace N` or `declare module M`
  did not run, up to the next block, which was taken for the body, and no error said so. `parse` of `goccia:ast` throws
  the same `SyntaxError` for such a source.
- `declare module "m" x;` is now a `SyntaxError`, and `declare module "m"` followed by a statement on the next line is
  one without `--compat-asi`; with it the line break ends the declaration.
- Source that ran before is now an error where an ambient class's head held one of the forms TypeScript's checker
  refuses (above), a token after the list such as `implements A B {}`, or an `extends` expression with no end, such as
  `extends A.` before a block on the next line, which was taken for the body.
- Source that was an error before reports the token where the head stops: `{ declare module "m" }` now runs, as #3075
  asks, where it was `Unexpected "}" in type syntax` (TypeScript's parser reads it and its checker refuses a module
  declared inside a block, TS1234), and `declare module "m" }` with no `{` before it is `Expected expression` at the
  `}`, where it was `Unexpected "}" in type syntax`; `declare class implements / 2;`, `declare class C extends B / 2 {}`
  and `declare class C extends A. / 2 {}` report the `/`, where they reported a regular expression with no end;
  `declare class C = "abc` reports the `=`, where it reported the string. A `<<` that opens no list in an ambient
  class's `implements` list or `extends` type arguments, or after a namespace's name, was
  `Unexpected ">" in type syntax` at the `>` left without a partner and now reports the `<<`, as TypeScript does. That
  refines what ADR 0291 says of `declare class C extends J<<T>(x: T) => T> {}`, which now reports
  `Expected "{" before class body` at the `<<`.
- The contents of a type parameter list and a type argument list are still stepped over unchecked
  ([#2828](https://github.com/frostney/GocciaScript/issues/2828)).
- Each head is read in one pass, so the skip still takes time in proportion to the declaration's length.
- For a complete ambient declaration, the empty statement the compiler receives and what `goccia:ast` reports are
  unchanged.
