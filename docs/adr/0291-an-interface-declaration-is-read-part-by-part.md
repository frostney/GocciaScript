# An interface declaration is read part by part, and an extends entry is a name

**Date:** 2026-12-21
**Area:** `parser`, `types as comments`
**Related:** [#3089](https://github.com/frostney/GocciaScript/issues/3089),
[#2828](https://github.com/frostney/GocciaScript/issues/2828),
[#3073](https://github.com/frostney/GocciaScript/issues/3073),
[ADR 0161](0161-goccia-ast-reports-type-level-declarations-by-kind.md),
[ADR 0289](0289-a-left-shift-after-a-type-name-opens-two-lists-when-a-generic-function-type-head-follows.md),
[Type annotations](../type-annotations.md)

## Context

An `interface` declaration binds nothing, so the parser erases it: it reads `interface` and the name, skips the rest
and leaves an empty statement that records what was erased (ADR 0161). The skip walked from the token after the name
to the first `{` outside every bracket and type argument list, or to the end of the source, and then skipped a braced
body when it stood at one.

Nothing in that walk asked for the body (#3089). `interface D`, `interface D;` and `interface D extends A` were
accepted, and the walk took the statements after them with it: all of them when no `{` followed, and otherwise the
ones before the next block, which was then read as the body. This file printed only `after`:

```ts
interface D extends A
console.log("one");
if (true) { console.log("two"); }
console.log("after");
```

TypeScript 5.9.3 rejects each of these sources, with `'{' expected` or `',' expected`. A walk that stopped at a `;` or
a line break would not be right either: the type parameters, `extends`, an entry of the list and the body may each
start on a later line.

## Decision

**The head is read part by part, and each part is asked for where it belongs.** After the name comes a type parameter
list or not, and then `extends` or the `{` of the body. An entry of the `extends` list is a name or a qualified name,
whose parts after a `.` may be reserved words (`extends A.class`), with or without type arguments. After an entry
comes a `,` or the `{`. Any other token in one of those places is a `SyntaxError` at that token, with and without
`--compat-asi`, and nothing of the file runs:

- `Expected "{" before interface body`
- `Expected interface name after "extends"`, `after ","` or `after "."`
- `Expected "," or "{" after extended interface`

**An entry's first name is a name as an ambient declaration's is.** A reserved word is not one: `debugger`, with or
without an escape, is `Unexpected reserved word "debugger"`, and a keyword written with a Unicode escape
(`extends \u0063lass`) is `Keyword must not contain escaped characters`. A word reserved only in strict code (`let`,
`static`, `yield`, `implements`) is a name there, with or without an escape, and after a `.` every word is a name.

The plain statement, `export interface`, `declare interface` and `export declare interface` are read by the same code.

**A line break ends none of it.** So after `extends` or a `,` a next line that starts with a name is read as an entry:
`interface D extends A,` and then `run();` reports the `(`.

**An entry that is no name is refused.** TypeScript's parser reads an entry as an expression and leaves it to its
checker to refuse one that is no name with or without type arguments (TS2499), an empty list (TS1097), a `,` before
the body (TS1009), a second `extends` (TS1172) and an `implements` clause (TS1176). GocciaScript checks no types, but
it does not run or keep an entry either, so an expression there would only be erased. Each of those is a
`SyntaxError`: `extends A["b"]`, `extends (A)`, `extends null`, `extends this`, `extends {}`, `extends A, {}`,
`extends A extends B` and `extends A implements B`.

**What a list holds between its `<` and its `>` is not checked.** A type parameter list and a type argument list are
stepped as the type scanners step one, from the `<` to the `>` that closes it, so an object type inside one
(`interface Box<T = {}>`, `extends Base<{ id: string }>`) is not taken for the body. `extends A<>` is still erased,
though TypeScript's checker reports it (TS1099), and so is code inside a list
([#2828](https://github.com/frostney/GocciaScript/issues/2828)).

### Rejected

- **Ending the walk at a `;`, a line break or the first token no type can hold.** It needs a list of what a head may
  hold, which is the grammar above written a second way, and a line break ends no head.
- **Reading an entry as an expression, as TypeScript's parser does.** Nothing would use the expression: it would be
  erased with the calls it makes, which is what #2828 reports for the lists, and every such entry is one TypeScript
  refuses as a whole.
- **Checking the lists in the same change.** A type parameter list and a type argument list are read by the scanners
  that annotations share, and #2828 asks for that check for classes, methods and functions too.
- **Reading an interface inside a `declare namespace`, `declare module` or `declare global` block.** It is skipped
  with its block and erases nothing outside it.

## Consequences

- A file with an unfinished interface no longer compiles. Before, the statements after `interface D`, `interface D;`,
  `interface D<T>`, `interface D = 1;`, `interface D()`, `interface D extends A` and `interface D extends` did not
  run, and no error said so. `parse` of `goccia:ast` throws the same `SyntaxError` for such a source, where it
  returned one `InterfaceDeclaration` node over the statements after the head and the block taken for its body.
- Source that ran before is an error where the head held a token it cannot hold but a `{` followed:
  `interface D extends A B {}`, `interface D<T> = {}` and the entries above that are no name. TypeScript rejects each,
  in its parser or its checker.
- Four kinds of source that were errors before report another error, at the token where the head stops. A closing
  bracket with nothing open, such as the `}` of the block around `{ interface D }`, was `Unexpected "}" in type syntax`
  and now names the missing body at the same token. A `<<` right after a name opens no list there (ADR 0289), so
  `interface I<<T>(x: T) => T> {}` and `interface I extends J<<T>(x: T) => T> {}` were `Unexpected ">" in type syntax`
  at the `>` left without a partner, and `interface I<<T>> {}` and `interface I extends A<<B>> {}` were
  `Unexpected ">>" in type syntax` at the `>>`. Each now reports the `<<`, as a class's `implements` list does;
  `declare class C extends J<<T>(x: T) => T> {}` still reports that `>`. Where 33 generic function types nest at the
  start of a type argument list, the `<<` that starts them is left as a shift (ADR 0289), and the `>` after the
  outermost one's type parameters closes the list around it. In an interface's type parameters and in the type arguments
  of its `extends` clause that was `Unexpected ">>" in type syntax` at the end of the nesting, and is now
  `Expected "{" before interface body` or `Expected "," or "{" after extended interface` at the token after that `>`.
  And the token where the head stops comes before a later error, in the declaration or in the statements the old walk
  passed: `interface D = "abc` reports the `=`, where it reported the string that does not end, and `interface D / 2;`
  and `interface D extends A / 2 {}` report the `/`, where they reported a regular expression that does not end. After
  `interface D` on a line of its own, a next line of `let s = "abc`, `` let t = `abc ``, `let r = /abc` or
  `let a = [1, 2;` reports the missing body at its first token, where it reported the string, template, regular
  expression or bracket that does not end.
- One difference from TypeScript 5.9.3 stays as ADR 0289 records it: TypeScript reads
  `interface I extends J<<T>(x: T) => T>, K {}`, or the same head with a line break before its body, and here the
  `<<` is a `SyntaxError`, as before this decision
  ([#3073](https://github.com/frostney/GocciaScript/issues/3073) asks for it in a class's lists).
- TypeScript 5.9.3 reads `implements` after `extends`, or after a `,` of the list, as its own heritage keyword.
  Written with an escape there it is TS1260 to its parser. Written plainly, its parser reads an empty list or a
  trailing comma and then an `implements` clause, and its checker refuses those (TS1097 or TS1009, with TS1176). Here
  `implements` is a name in both spellings, as it is in an ambient declaration's name. The other words reserved only
  in strict code (`let`, `static`, `yield`) are names here and to TypeScript's parser, with or without an escape; its
  checker reports them in strict code (TS1212, TS1214).
- The head is read in one pass, so the skip still takes time in proportion to the declaration's length.
- For a complete interface, the empty statement the compiler receives and what `goccia:ast` reports are unchanged.
