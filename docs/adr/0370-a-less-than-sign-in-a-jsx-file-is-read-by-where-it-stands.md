# In a file with JSX, a less-than sign is read by where it stands

**Date:** 2026-12-26
**Area:** `source pipeline`, `types as comments`
**Refines:** [ADR 0364](0364-a-jsx-container-is-read-as-one-expression.md), whose last consequence no longer holds for
the types below
**Related:** [#3617](https://github.com/frostney/GocciaScript/issues/3617),
[#3623](https://github.com/frostney/GocciaScript/issues/3623),
[#3631](https://github.com/frostney/GocciaScript/issues/3631),
[#3618](https://github.com/frostney/GocciaScript/issues/3618),
[#3619](https://github.com/frostney/GocciaScript/issues/3619),
[ADR 0307](0307-the-jsx-transformer-asks-the-parser-where-a-new-expression-s-type.md),
[ADR 0339](0339-a-type-alias-reads-its-type-parameter-list-as-a-class-does.md),
[Language — JSX](../language.md#jsx), [Type annotations](../type-annotations.md)

## Context

The JSX transformer rewrites each element into a call before the parser sees the file, so it decides for every `<`
whether an element starts there. It made that decision from the token before the `<` and a few rules about what stood
around it, and the rules missed places where the answer follows from what holds the `<`:

- In a type a `<` opens type parameters, but the pass knew only some types. The type parameters of an optional method
  (`m?<T>(t: T): T`, #3617) and of a method signature on its own line in an object type after a function type's `=>`
  (`type R = () => { m` and `<T>(t: T): T }`, #3623) were read as elements, as was a generic function type in an
  annotation that the pass did not take for one, such as a return type before `=>` in a `case`.
- After a `}` that ends a block a statement starts, so an element may, but the pass took some such blocks for braces
  that hold members and read `<b>(v)</b>` on the next line as a method's type parameters (#3631).
- A tag name with a `-` (`<my-element />`, #3618) was not taken for an element at all, and a member tag name that starts
  with a lowercase letter (`<x.y />`, #3619) was passed as the string `"x.y"`.

The parser already reads all of this right in a `.ts` file. Only the pass, which runs first, got it wrong.

## Options

Three places could make the decision. The costs of (a) and (c) were measured on this change's code and inputs; (b)'s are
estimated from ADR 0307, which does the same for one kind of list.

**(a) More rules in the pass.** The pass tracks what holds each position and marks the end of each type, so a `<` inside
a type is never an element. Cost in code: about 850 lines added to the transformer, 115 removed, and 250 added to its
unit tests. Cost in time: within the spread between runs on the files `main` also reads (see Evidence). Risk: the rules
are a second reading of the grammar's contexts, which can drift from the parser's. A mark that starts where no type does
can cover an element's `<` and hide it, and a mark that is missing or ends too soon lets a type's `<` read as an
element. The first review of this change found both, and the tests named under Evidence pin each case it found.

**(b) The pass asks the parser's readers.** ADR 0307 does this for a `new` expression's type arguments, and ADR 0364 for
each container. For a type the parser's reader (`TypeGrammarAccepts`, `CollectTypeAnnotation`) needs to be told where a
type starts and what may end it, and in a file with elements that is what the pass has to work out first: whether a `:`
begins an annotation depends on whether a conditional's `?` waits for it, on whether it ends a `case` or a label, and on
whether the brace around it is a class body, a block or an object literal. The parser knows those only by parsing the
statement, which it cannot do before the elements in it are rewritten. Cost in code: the same context tracking as (a),
plus a parser started at each type; cost in time: a lexer restart per annotation, which reads the type's tokens once
more, as ADR 0307's probe reads a list's. Risk: lower than (a) only for where a type ends, which the pass's own scanner
already does for `as`, `satisfies` and type parameter lists.

**(c) The parser reads the element itself.** The lexer already takes a goal from the parser (a `/` divides or starts a
regular expression), so the parser could ask for JSX text, an attribute's string and a tag name in the same way, and
build the call where it meets `<` in a primary expression. The decision would then be the parser's by construction, and
ADR 0307's probe and ADR 0364's container check would go. Cost in code: the transformer's 5,201 lines replaced by new
lexer goals and parser productions, plus the source map, the origin map, goccia:ast's token stream (ADR 0163) and its
comments (ADR 0232), which the pass now produces, rebuilt from the parser. Cost in time: it saves the pass and its
checks of containers, 40 to 50% of a run of a file that is nearly all elements (see Evidence), and nothing on a file
without them. Risk: every JSX test, every source position in a file with JSX, and the token stream that goccia:ast
reports change at once.

## Decision

**The pass knows what holds each position.** This is (a), with the parser's rule that a type holds no element:

- A stack of levels, one for each `(`, `[`, `{`, template substitution, expression container and the top level, holds
  the conditional `?`s that wait for a `:`, a pending `case`, an open `let`, `const`, `var` or `using` declaration, and
  whether the level is at a member's start. Members and statements stand only right in a brace: not in a bracket, a
  substitution or a container opened in it.
- A `?` is a conditional's unless it starts an optional chain (`?.` then no digit), follows a member's name (an optional
  member, `m?<T>()`), or is followed by `:`, `)`, `,`, `;` or `]`.
- A `:` that follows a `)` and that an arrow function's return type and its `=>` follow is the return type's. Any other
  `:` pairs with the nearest waiting `?` on its level, or ends a `case`, `default` or a label, or starts an annotation:
  in parentheses or square brackets, after a `)`, right in a class's body, and after a name or a pattern that `let`,
  `const`, `var` or `using` declares, the names after the declaration's commas included. Any other `:` is an object
  literal property's, and an element may follow it.
- A type is marked to its end: an annotation's, a type alias's after its `=`, an interface's body, and a type parameter
  list after a declaration's head, a member's name, an optional member's `?` or a generic arrow's `<`. A `<` inside a
  marked type is never an element. In a type, `=>` goes on with it only after a parameter group.
- A `}` that ends a block ends a statement, so an element or a regular expression may follow it on its line or the next:
  a block that starts a statement, the body of `if`, `while`, `for`, `with`, `switch`, `catch`, `else`, `do`, `try` and
  `finally`, a `case`'s or a label's block, a namespace's (its name dotted or not), a module's (its name a string or
  not), an enum's and `declare global`'s body, an interface's body, and a class's or function's body when the
  declaration starts a statement, after an `async`, `export`, `declare`, `abstract` or decorators too. A `{` right after
  a substitution's or a container's opening brace opens an object literal, whose `}` ends no statement.
- A decorator before a class's member or a class declaration ends where its name, its dotted names or its parentheses
  end, and the member or the statement starts after it.
- A type parameter list that does not close is scanned once: no `<` that the scan passed is scanned again.

**A tag name is read as the JSX grammar spells it, but a member name holds no `-`,** and the name is passed as
TypeScript 5.9.3 and Babel pass it. A name may hold a `-` after its first character; two names may stand with a `:`
between them; names may stand with a `.` between each two, and then none holds a `-`. The grammar lets the first of them
hold one, but no value has such a name: TypeScript writes `<a-b.c />` as the subtraction `a-b.c` and Babel as `"a-b".c`,
and Babel's transform fails on `<a.b-c />`. Whitespace and comments may stand around the `:` and each `.`. A name with a
`-`, a namespaced name and a plain name that starts with a lowercase ASCII letter, `this` aside, are passed as strings;
every other name, and every member name, is passed as the value it names. An escape in a tag name, a member name with a
`-` and a namespaced name with a member are each a `SyntaxError` with its own message. On the line after an expression's
end, where a `<` may compare, only names joined by dots with nothing between them are taken, as before.

**(c) is the full fix and is not started here.** The rules in (a) reproduce what the parser knows and would go with it;
this ADR records the measurements above for when it is taken up.

## Evidence

- A generated comparison with TypeScript 5.9.3: 2,414 programs that TypeScript reads without a diagnostic, each run in a
  `.tsx` file and compared with TypeScript's output. This change gives TypeScript's result for all 2,414, `main` for
  1,584. A second set of 202 programs of declarations with types and elements beside them gives TypeScript's result for
  198; the other 4 use class index signatures (#3644) and constructor parameter properties, which `main` refuses in a
  `.ts` file too.
- A real corpus of 777 files with JSX (this repository's website, Excalidraw and the `.tsx` files of TypeScript's own
  test data), read with `goccia:ast`: 760 give the same tree as on `main`, and 17 differ. Each of the 17 failed on
  `main`. Ten now read whole: dashed and namespaced tag names, comments in tag names, return types before `=>`, a
  namespaced tag after a `declare global` body. Two stop at a tag name that TypeScript refuses at the same place, an
  escape in it or a namespaced name with a member, with a message that says so. The other five fail later: four at
  namespaced attribute names and one at `export =`, neither of which is supported.
- Time, best of eleven, alternating production builds of `main` and this change on a Linux sandbox, each input at two
  sizes four times apart:

| Input | Size | `main` | This change |
|---|---|---|---|
| a class and an interface of generic methods | 176 KB | 68 ms | 69 ms |
| the same | 721 KB | 263 ms | 315 ms |
| elements in conditionals, each after a block | 356 KB | 260 ms | 286 ms |
| the same | 1,451 KB | 963 ms | 979 ms |
| elements 60 deep, conditionals and object types | 147 KB | 66 ms | 67 ms |
| the same, 240 deep | 568 KB | 227 ms | 223 ms |
| the elements' input with dashed and member tags, after a `}` on the same line | 360 KB | refused | 275 ms |
| the same | 1,467 KB | refused | 1,049 ms |
| that input already rewritten into calls, in a `.ts` file | 649 KB | 147 ms | 137 ms |
| the same | 2,623 KB | 603 ms | 628 ms |
| the methods' input with optional generic methods and generic function types | 171 KB | refused | 79 ms |
| the same | 701 KB | refused | 349 ms |

  Each input takes about four times as long at four times the size. The 721 KB row varies most between runs: two earlier
  runs gave 292 and 286 ms on `main` against 335 and 289 ms, and the same input at 3 MB, best of three on another
  machine, took 2,049 ms on `main` and 2,106 ms here. The pass and ADR 0364's check of each container, which (c) would
  both remove, are the difference between the elements' input and its rewritten form: 275 against 137 ms, and 1,049
  against 628 ms.

## Consequences

- ADR 0364's last consequence, that type parameters the transformer takes for a tag can fail at a container inside the
  element, no longer holds for any type the list above marks. ADR 0339's consequence that a `<` on the line after a type
  alias's name is read as an element was settled by #3495; a `<` anywhere in the alias's type is not one either.
- A `.tsx` file reads every type above as a `.ts` file does, where `main` read a `<` deeper in such a type, as in `type
  F = () => <T>(t: T) => T`, as an element.
- A `}` that ends a class or function expression, rather than a declaration, ends no statement: `class {} < b` still
  compares.
- The pass keeps a level for each open bracket and marks each type once; its time stays in proportion to the size of the
  file.
