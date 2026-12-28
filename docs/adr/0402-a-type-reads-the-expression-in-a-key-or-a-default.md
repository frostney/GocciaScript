# A type reads the expression in a key or a default as TypeScript's parser does

**Date:** 2026-12-28
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0344](0344-a-committed-type-is-read-by-the-type-grammar.md), whose type grammar stepped over the
expression in a computed key or a default and took a private name after `.` in a type query;
[ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md) and
[ADR 0391](0391-a-type-argument-list-reads-the-modifiers-typescript-s-parser-reads.md), whose call-site list read no
object type's computed key but a word and its members; and
[ADR 0368](0368-a-destructured-parameter-s-key-in-a-type-argument-list-is-stepped-over.md), whose check of a
destructured parameter's key let a missing operand through and whose list dropped the tokens it read when it failed
**Related:** [#3598](https://github.com/frostney/GocciaScript/issues/3598),
[#3719](https://github.com/frostney/GocciaScript/issues/3719),
[#3720](https://github.com/frostney/GocciaScript/issues/3720),
[ADR 0388](0388-a-head-search-steps-over-what-an-earlier-one-passed.md),
[Type annotations](../type-annotations.md#code-after-a-complete-type)

## Context

A computed key (`{ [k]: T }`) and a parameter's default (`(x = d) => T`) hold an expression inside a type. Under ADR
0344 the token-level check read those expressions and the type grammar stepped over them, so an expression that
TypeScript's parser refuses was erased without an error unless that check knew the mistake, as it did for `[a b]`:
`let v: { [a.]: T }`, `(x = a +) => void`, `[* a]` and `[a[]]` all ran (#3598). The reader of a call's type argument
list read an object type's computed key as a type, so it took `f<{ [a[]]: 1 }>(1)`, where TypeScript reports the missing
index (TS1011), without an error, took `f<{ [keyof a]: 1 }>(1)` as a call and read `f<{ [a + b]: 1 }>(1)` as two
comparisons, where TypeScript reads the opposite of the last two. It took a `?` after an index signature's `]`,
`f<{ [k: string]?: 1 }>(1)`, which TypeScript's parser refuses (#3719), and it read no index signature with two
parameters, with none or with a rest parameter, which TypeScript's parser reads and its checker reports. The type
grammar also took a private name after `.` in a type query, `typeof this.#p`, which TypeScript's parser refuses
(TS1003), as one of ADR 0344's lenient places (#3720).

Two designs were compared for reading the expression.

- **A: hand the expression to the engine's own expression parser.** It builds a tree and applies GocciaScript's language
  rules, which are not TypeScript's parser's: it refuses `function` expressions, `==`, `this.#p` outside a class and
  other forms that TypeScript's parser takes, so a type that runs today would be refused for code that never runs. Each
  nested type inside the expression would be collected again by the parser's type reader, which is the pattern that made
  nested keys quadratic in #3686.
- **B: read the expression in the type grammar, as TypeScript's parser reads one** (`parseExpression` and the functions
  it calls), without building anything, stepping over the bodies of functions, methods, arrow functions and classes,
  whose statements no type erases on their own.

## Decision

- **The type grammar reads each computed key and default whole, at every depth, by design B,** in an annotation, an
  asserted type and a declaration erased whole. It follows TypeScript's look aheads: an arrow function from
  `isParenthesizedArrowFunctionExpression` and its tristate, type arguments in an expression from
  `parseTypeArgumentsInExpression` and `canFollowTypeArgumentsInExpression`, a heritage list's element from
  `isListElement`, and a regular expression where an operand starts though the type's tokens hold a division. What
  TypeScript's parser refuses is a `SyntaxError`, and what only its checker refuses is taken, such as `new.foo`, a class
  that extends nothing and a tagged template after `?.`, but for the forms that the consequences name.
- **The types inside the expression are held to the grammar's own rules.** ADR 0344 refuses the JSDoc forms, an empty
  type argument list and a property's initializer in an object type, which TypeScript's parser takes and its checker
  reports. Inside a key or a default they were stepped over and ran; they are refused there now too.
- **A `/` after a type argument list or an asserted type divides,** as in TypeScript, `[a<void>/x/g]`. The lexer has read
  a regular expression there, so the grammar reads that token as the two divisions it stands for: its flags start the
  second divisor. What stands between the two `/` is text and is not read.
- **A private name after `.` in a type query is refused,** as TypeScript's parser refuses it; ADR 0344's lenient places
  are two. TypeScript keeps a type argument list in an expression that holds such a name and reports the name, so the
  grammar takes that list and reports the name as well, `[a<typeof b.#c>(a)]`, and so does the parser when it takes such
  a list of a call, a `new` expression, a value or a decorator, `f<typeof this.#p>(1)`, which it read as two comparisons
  that ran. In a JavaScript file `new C<typeof this.#p>(1)` stays two comparisons.
- **The call-site list reads an object type's computed key as an expression, by the same reader,** and an index
  signature where TypeScript's parser reads one (`isUnambiguouslyIndexSignature`), with the parameters it reads there:
  `[k: string]`, `[a, b]`, `[readonly a]`, `[a?: T]`, `[...a: T[]]` and `[]`. An index signature takes no `?` after its
  `]`. The list still reads no default of a parameter, as ADR 0345 decides.
- **Each piece of an expression is read once for each context.** The grammar keeps, by where a piece starts, by what it
  is and by whether `await` and `yield` are names there, where the piece ended or the error it ended in, and gives that
  answer when a reader comes to the piece again after a look ahead that failed. The pieces are an expression, an arrow
  function's body, type arguments, a default, and each group in brackets.
- **The parser reads a nest of keys once.** It keeps, by the source offset of a key's `[`, whether its expression holds,
  and a key inside one being scanned is read with that one in a single pass. It looks at a key's tokens for a `;` only
  from the outermost key of a nest. A list that fails inside a key being scanned keeps the tokens it read, up to the
  first whose reading depends on what stands before it, such as a `/`; outside a key it drops them, as before. A key
  that can never hold, because of a lexer error in it, a missing end or a stray closing bracket, ends the outermost list
  at once instead of being found again at each level.
- **A key in a list that is nested past the depth limit is a `SyntaxError`** with the parser's nesting message, since
  whether the list is one cannot be told.
- **What a scan ahead of the parse could not read is kept for the other scans:** the type of an `as` or `satisfies` that
  the type collector refuses, by the offset of the word, and a group whose brackets do not pair, by the offset of its
  opening bracket. Each level of a nest of asserted types was read by every scan around it, so a nest that no bracket
  closed took time that grew exponentially with its depth.

So a nest of keys or defaults, valid or ending in an expression that is not whole, is read in time in proportion to its
depth, as ADR 0388 and #3686 ask, up to the limits that the consequences name.

## Consequences

- `let v: { [a.]: T }`, `(x = a +) => void`, `{ [* a]: T }`, `{ [()]: T }`, `{ [a[]]: T }`, `{ [a ? b]: T }` and
  `typeof this.#p` are each a `SyntaxError`, where they ran before.
- `(p = f<>(a)) => void`, `(p = a as ?any) => void` and `{ [a as { b: any = 1 }]: T }`, which TypeScript's parser takes
  and its checker refuses, are a `SyntaxError` too, where they ran before.
- Some mistakes that TypeScript's parser reports in a key or a default are still erased. The lexer takes `0777`
  (TS1121), `08` (TS1489), `"\1"` (TS1487), `"\8"` (TS1488) and an unfinished escape in a template's text (TS1125). The
  grammar takes an assignment to a function expression (TS2809), an object type in a type argument list whose member's
  type is a call (`a<{ b: c() }>(b)`, TS1005), type arguments that open with `<<` after `extends` (TS1005), `await` as a
  parameter of an arrow function in an async function (TS1109), and whatever stands between the two `/` after a type
  argument list (`a<b> /+/g`, TS1161).
- `f<{ [a + b]: 1 }>(1)`, `f<{ [a, b]: 1 }>(1)` and `f<{ [...a: T[]]: 1 }>(1)` are calls, and `f<{ [keyof a]: 1 }>(1)`,
  `f<{ [async x => 1]: 1 }>(1)` and `f<{ [k: string]?: 1 }>(1)` are no calls, as in TypeScript. A list whose key is no
  whole expression is no list either, and the comparison it then is refuses the key, `f<{ [a[]]: 1 }>(1)`; TypeScript
  keeps some of those lists and reports the key in them, so its error can stand at another token.
- After `new` the same holds in a JavaScript file, where a type argument list is read too: `new C < { [f()]: 1 } > (x)`
  passes type arguments and does not call `f`, as `new C < { k: 1 } > (x)` did before. `(new C < { [f()]: 1 }) > (x)`
  compares.
- A nest of keys in call-site lists in a destructured parameter's key, which took time that grew with the square of its
  depth, now reads in linear time. One that ends in an error does so to about 500 levels, where a list in it passes the
  parser's nesting limit and is read again from each level above; the parser refuses the source at the same limit, so
  1,000 levels take about 40 ms, where they took 200 ms.
- The token-level check still runs first and refuses expressions that it refused before and TypeScript takes: a
  decorated class (`@a class {}`), a class that extends a function expression or has an `implements` clause, `await` as
  an arrow function's parameter, a type argument list that opens with `<<`, a default in a function type in such a list
  (`[f<(p = a) => void>(1)]`), and, outside brackets, some divisions after a type argument list: one whose second
  divisor does not touch the second `/` (`[f<b> / b / c]`), and one after a list that holds a function type or ends in
  `>>` after a `,` (`[a<(x: b) => c>/d/e]`). A parameter's default after one that is a class with type arguments ran
  unchecked before and is held to this too. A call-site list whose key holds one is no list. Outside a call-site list it
  also refuses an index signature with most modifiers or a typed rest parameter (`[readonly a]`, `[...a: T[]]`).
- In an annotation, an asserted type and a declaration erased whole, an expression nested past the grammar's depth limit
  is still left to the token-level check, so an error in it that deep is still erased, as ADR 0344 leaves a type that
  deep.
- These nests are read in time that grows with the square of their depth, up to the nesting limit. At 128 levels none
  takes more than 20 ms.
  - One whose brackets do not pair, or that holds a token that does not scan, of asserted types, optional calls' lists,
    generic arrow functions, destructured parameters or classes. Asserted types grew exponentially before, and an optional
    call's list was linear, since a list with such a key was given up at once.
  - One of arrow functions with a return type in a conditional's branch, `a ? (x): { [...]: 1 } => 1 : 2`, that ends in an
    error: each level is tried as an arrow function first. Where the error is an expression that is not whole, the source
    ran before and was linear.
  - One of templates past about 340 levels, whose lists pass the nesting limit, that ends in an error; and one of
    templates that each hold a class with type arguments in its heritage, valid or not. Both were linear before.
- A nest that cycles through such an arrow function in a conditional's branch, a template and another of these forms
  takes time that grows exponentially with its depth, valid or not, as it did before: 48 levels take up to 0.8 s.
- The body of `declare namespace`, `declare module` and `declare global` is still only stepped over, and so is the body
  of a function, a method, an arrow function or a class inside the expression.
