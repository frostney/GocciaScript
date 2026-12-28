# A type reads the expression in a key or a default as TypeScript's parser does

**Date:** 2026-12-28
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0344](0344-a-committed-type-is-read-by-the-type-grammar.md), whose type grammar stepped over the
expression in a computed key or a default and took a private name after `.` in a type query, and
[ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md), whose call-site list read an object type's
computed key as a type
**Related:** [#3598](https://github.com/frostney/GocciaScript/issues/3598),
[#3719](https://github.com/frostney/GocciaScript/issues/3719),
[#3720](https://github.com/frostney/GocciaScript/issues/3720),
[ADR 0388](0388-a-head-search-steps-over-what-an-earlier-one-passed.md),
[ADR 0391](0391-a-type-argument-list-reads-the-modifiers-typescript-s-parser-reads.md),
[Type annotations](../type-annotations.md#code-after-a-complete-type)

## Context

A computed key (`{ [k]: T }`) and a parameter's default (`(x = d) => T`) hold an expression inside a type. Under
ADR 0344 the token-level check read those expressions and the type grammar stepped over them, so an expression that
TypeScript's parser refuses was erased without an error: `let v: { [a.]: T }`, `(x = a +) => void`, `[a b]` and
`[a[]]` all ran (#3598). The reader of a call's type argument list read an object type's computed key as a type, so it
took `f<{ [a[]]: 1 }>(1)` and `f<{ [keyof a]: 1 }>(1)` as calls and read `f<{ [a + b]: 1 }>(1)` as two comparisons,
where TypeScript reads the opposite; and it took a `?` after an index signature's `]`, `f<{ [k: string]?: 1 }>(1)`,
which TypeScript's parser refuses (#3719). The type grammar also took a private name after `.` in a type query,
`typeof this.#p`, which TypeScript's parser refuses (TS1003), as one of ADR 0344's lenient places (#3720).

Two designs were compared for reading the expression.

- **A: hand the expression to the engine's own expression parser.** It builds a tree and applies GocciaScript's
  language rules, which are not TypeScript's parser's: it refuses `function` expressions, `==`, `this.#p` outside a
  class and other forms that TypeScript's parser takes, so a type that runs today would be refused for code that never
  runs. Each nested type inside the expression would be collected again by the parser's type reader, which is the
  pattern that made nested keys quadratic in #3686.
- **B: read the expression in the type grammar, as TypeScript's parser reads one** (`parseExpression` and the
  functions it calls), without building anything, stepping over the bodies of functions, methods, arrow functions and
  classes, whose statements no type erases on their own.

## Decision

- **The type grammar reads each computed key and default whole, at every depth, by design B,** in an annotation, an
  asserted type, a declaration erased whole and a call's type arguments. It follows TypeScript's look aheads: an arrow
  function from `isParenthesizedArrowFunctionExpression` and its tristate, type arguments in an expression from
  `parseTypeArgumentsInExpression` and `canFollowTypeArgumentsInExpression`, a heritage list's element from
  `isListElement`, and a regular expression where an operand starts though the type's tokens hold a division. What
  TypeScript's parser refuses is a `SyntaxError`; what only its checker refuses is taken, such as `new.foo`, a class
  that extends nothing and a tagged template after `?.`.
- **The types inside the expression keep the grammar's own rules,** so the JSDoc forms, an empty type argument list
  and a property's initializer in an object type stay refused there, as ADR 0344 refuses them anywhere.
- **A private name after `.` in a type query is refused,** as TypeScript's parser refuses it; ADR 0344's lenient
  places are two.
- **The call-site list reads an object type's computed key as an expression, by the same reader,** and an index
  signature where TypeScript's parser reads one (`isUnambiguouslyIndexSignature`): after a name and `:`, a name and
  `,`, or a modifier and a name. An index signature takes no `?` after its `]`.
- **Each key and each group is read once.** The parser keeps, by the source offset of a key's `[`, whether its
  expression holds, and a key inside one being scanned is read with that one in a single pass. Within a pass, a
  parenthesized expression, an array or object literal, an argument list or an index that failed to read fails again
  at once with the same error, wherever the reader comes to it again. The parser looks at a key's tokens for a `;`
  only from the outermost key of a nest, and records how each token of a key was lexed once, by the offset where the
  token before it ends, stepping over each key inside it that it recorded before. So a nest of keys or defaults, valid
  or ending in an error, reads in time in proportion to its depth (ADR 0388, ADR 0391, #3686).

## Consequences

- `let v: { [a.]: T }`, `(x = a +) => void`, `{ [a b]: T }`, `{ [()]: T }`, `{ [a[]]: T }`, `{ [a ? b]: T }` and
  `typeof this.#p` are each a `SyntaxError` with a suggestion, where they ran before.
- `f<{ [a + b]: 1 }>(1)` is a call, and `f<{ [a[]]: 1 }>(1)`, `f<{ [keyof a]: 1 }>(1)`, `f<{ [async x => 1]: 1 }>(1)`
  and `f<{ [k: string]?: 1 }>(1)` are no calls, as in TypeScript.
- A nest of keys in call-site lists in a destructured parameter's key, which took time that grew with the square of
  its depth, now reads in linear time.
- An expression nested past the grammar's depth limit is still left to the token-level check, so an error in it that
  deep is still erased, as ADR 0344 leaves a type that deep.
