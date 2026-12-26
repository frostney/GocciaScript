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
a type it marks is never an element. Cost in code: about 1,090 lines added to the transformer, 120 removed, 245 added to
its unit tests and a 17-line probe in the parser. Cost in time: up to a fifth on the smaller files `main` also reads and
a ninth at four times their size (see Evidence). Risk: the rules are a second reading of the grammar's contexts, which
can drift from the parser's. A mark that starts where no type does can cover an element's `<` and hide it, and a mark
that is missing or ends too soon lets a type's `<` read as an element. The first two reviews of this change found both,
and the tests named under Evidence pin each case they found.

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
ADR 0307's probe and ADR 0364's container check would go. Cost in code: the transformer's 5,439 lines replaced by new
lexer goals and parser productions, plus the source map, the origin map, goccia:ast's token stream (ADR 0163) and its
comments (ADR 0232), which the pass now produces, rebuilt from the parser. Cost in time: it saves the pass and its
checks of containers, about 40% of a run of a file that is nearly all elements (see Evidence), and nothing on a file
without them. Risk: every JSX test, every source position in a file with JSX, and the token stream that goccia:ast
reports change at once.

## Decision

**The pass knows what holds each position.** This is (a), with the parser's rule that a type holds no element:

- A stack of levels, one for each `(`, `[`, `{`, template substitution, expression container and the top level, holds
  the conditional `?`s that wait for a `:`, a pending `case`, an open `let`, `const`, `var` or `using` declaration, and
  whether the level is at a member's start. Members and statements stand only right in a brace: not in a bracket, a
  substitution or a container opened in it. No member starts in a member's value, from a property's `:` or a field's
  `=` to the next `,`, `;` or member, so `{ icon: set[k] ? <a /> : <b /> }` holds a conditional. A line break ends a
  class field's value before a name, not before a `[`.
- A `?` is a conditional's unless it starts an optional chain (`?.` then no digit), follows a member's name (an optional
  member, `m?<T>()`), or is followed by `:`, `)`, `,`, `;` or `]`.
- A `:` that follows a `)` that closed no call's arguments, and that an arrow function's return type and its `=>`
  follow, is the return type's; so is one after a function expression's parameters. A `default`'s `:`, and a label's
  at the start of a line, pair with no `?`, and no `?` waits past a `,` on its level, since a conditional's branch
  holds no `,` of its own. Any other `:` pairs with the nearest waiting `?` on its level, or ends a `case`, `default`
  or a label, or starts an annotation: in parentheses or square brackets, after a `)`, right in a class's body, and
  after a name or a pattern that `let`, `const`, `var` or `using` declares, the names after the declaration's commas
  included. Any other `:` is an object literal property's, and an element may follow it.
- A type is marked to its end: an annotation's, a type alias's after its `=`, an interface's body, the type after `as`
  or `satisfies` (after an object literal too), a type parameter list after a declaration's head, a member's name, a
  generator's `*` and name, an optional member's `?` or a generic arrow's `<`, and the type arguments after the operand
  of a class's or an interface's `extends` or `implements`. A `<` inside a marked type is never an element. In a type,
  `=>` goes on with it only after a parameter group. A type alias and an interface are declared only where a statement
  starts, so `for (const type of xs)` names a binding.
- In a `.tsx` file a `<` after an operand on its line asks the parser, as ADR 0307 does after `new`, whether a call's
  or a tagged template's type arguments open there (`h<string, <T>(x: T) => T>(1)`); this part is (b).
- A `}` that ends a block ends a statement, so an element or a regular expression may follow it on its line or the next:
  a block that starts a statement, the body of `if`, `while`, `for`, `with`, `switch`, `catch`, `else`, `do`, `try` and
  `finally`, a `case`'s or a label's block, a namespace's (its name dotted or not), a module's (its name a string or
  not), an enum's and `declare global`'s body, an interface's body, and a class's or function's body when the
  declaration starts a statement, after an `async`, `export`, `declare`, `abstract` or decorators too. A `{` right after
  a substitution's or a container's opening brace opens an object literal, whose `}` ends no statement.
- A decorator before a class's member or a class declaration ends where its name, its dotted names or its parentheses
  end, and the member or the statement starts after it.
- A type parameter list, a type alias's list and a return type that do not close are each scanned once: no `<` or `:`
  that the scan passed is scanned again.

**A tag name is read as the JSX grammar spells it, but a member name holds no `-`,** and the name is passed as
TypeScript 5.9.3 passes it, and as Babel does with `throwIfNamespace: false` (by default Babel refuses a namespaced
tag). A name may hold a `-` after its first character; two names may stand with a `:` between them; names may stand with
a `.` between each two, and then none holds a `-`. The grammar lets each of them hold one, and Babel's parser reads
`<a.b-c />` with the property `b-c`, but no value has such a name: TypeScript writes `<a-b.c />` as the subtraction
`a-b.c`, Babel's transform writes it as `"a-b".c` and fails on `<a.b-c />`. Whitespace and comments may stand around the
`:` and each `.`. A name with a `-`, a namespaced name and a plain name that starts with a lowercase ASCII letter,
`this` aside, are passed as strings; every other name, and every member name, is passed as the value it names. An escape
in a tag name, a member name with a `-` and a namespaced name with a member are each a `SyntaxError` with its own
message. On the line after an expression's end, where a `<` may compare, only names joined by dots with nothing between
them are taken, as before.

**(c) is the full fix and is not started here.** The rules in (a) reproduce what the parser knows and would go with it;
this ADR records the measurements above for when it is taken up.

## Evidence

- A generated comparison with TypeScript 5.9.3: 2,414 programs that TypeScript reads without a diagnostic, each run in a
  `.tsx` file and compared with TypeScript's output. This change gives TypeScript's result for all 2,414, `main` for
  1,584. A second set of 202 programs of declarations with types and elements beside them gives TypeScript's result for
  198; the other 4 use class index signatures (#3644) and constructor parameter properties, which `main` refuses in a
  `.ts` file too. A third set of 234 programs puts ten expressions that hold a `?`, a `:` or a `[` in fifteen places in
  object literals, class bodies, containers and substitutions; both builds give TypeScript's result for all 234. The
  reviews' own reproductions, 56 programs, give it for 54 here and 33 on `main`; the other 2 need a flag the set did
  not pass and an object literal's generic method, which the parser refuses in every extension (#2746). No program
  in any set that `main` reads right reads differently here.
- A real corpus of 777 files with JSX (this repository's website, Excalidraw and the `.tsx` files of TypeScript's own
  test data), read with `goccia:ast`: 759 give the same tree as on `main`, and 18 differ. Each of the 18 failed on
  `main`. Eleven now read whole: dashed and namespaced tag names, comments in tag names, return types before `=>`, a
  namespaced tag after a `declare global` body, a generic function type in a class's `extends` type arguments. Two stop
  at a tag name that TypeScript refuses at the same place, an escape in it or a namespaced name with a member, with a
  message that says so. The other five fail later: four at namespaced attribute names and one at `export =`, neither of
  which is supported.
- The tests: the transformer's unit tests in `Goccia.JSX.Transformer.Test.pas`; under `tests/language/jsx`,
  `optional-method-type-parameters.tsx`, `object-type-after-function-type.tsx`, `generic-function-type-annotations.tsx`,
  `type-arguments-holding-a-function-type.tsx`, `generator-method-type-parameters.tsx`,
  `keyword-named-generic-methods.jsx` and `.tsx`, `element-after-statement-end.jsx`, `element-after-namespace-body.tsx`,
  `element-after-a-typed-catch.tsx`, `typed-declarator-after-a-conditional.tsx`, `tag-names.jsx`, and the files in
  `asi/`, `function/`, `label/` and `switch/` that this change adds; the guards that an element stays one,
  `conditional-in-a-member-container.tsx`, `object-literal-in-a-container.jsx`, `conditional-after-a-typed-arrow.tsx`,
  `lookup-before-a-conditional.jsx`, `generic-arrow-after-a-block.tsx` and `for-of-a-binding-named-type.jsx`; and the
  tag-name, stall and linear-time checks in `scripts/test-cli-parser.ts`.
- Time, best of eleven, alternating production builds of `main` at c21d3a985 and of this change's sources as committed
  with this table, on a Linux sandbox with four cores, each input at two sizes four times apart:

| Input | Size | `main` | This change |
|---|---|---|---|
| a class and an interface of generic methods | 176 KB | 76 ms | 92 ms |
| the same | 721 KB | 316 ms | 322 ms |
| elements in conditionals, each after a block | 356 KB | 276 ms | 275 ms |
| the same | 1,451 KB | 1,144 ms | 1,274 ms |
| elements 60 deep, conditionals and object types | 147 KB | 71 ms | 83 ms |
| the same, 240 deep | 568 KB | 281 ms | 278 ms |
| the elements' input with dashed and member tags, after a `}` on the same line | 360 KB | refused | 290 ms |
| the same | 1,467 KB | refused | 1,249 ms |
| that input already rewritten into calls, in a `.ts` file | 649 KB | 178 ms | 178 ms |
| the same | 2,623 KB | 697 ms | 714 ms |
| the methods' input with optional generic methods and generic function types | 171 KB | refused | 98 ms |
| the same | 701 KB | refused | 378 ms |

  Each input takes about four times as long at four times the size. The runs vary: the same `main` build took 220 ms
  on the 721 KB input in an earlier run on the same sandbox, and this change's sources before the second review's fixes
  took between as long as and 13% longer than `main` there. In this run this change takes up to a fifth longer on the
  smaller inputs (92 against 76 ms, 83 against 71 ms) and up to a ninth longer at four times their size (1,274 against
  1,144 ms); the rows at four times the size are steadier, since a fixed cost weighs less in them. The pass and ADR
  0364's check of each container, which (c) would both remove, are the difference between the elements' input and its
  rewritten form: 290 against 178 ms, and 1,249 against 714 ms.

- The checks in `scripts/test-cli-parser.ts` time two sizes eight times apart in one process for comparisons in square
  brackets in an object literal, open type parameter lists of type aliases and open `case` blocks; each grows linearly.
  A nest of conditionals in their alternates, `a ? (b) : [`, grows faster than linearly in `main` and here alike, in the
  parser's arrow probe rather than the pass (#2884).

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
