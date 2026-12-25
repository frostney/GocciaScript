# A committed type is read by the type grammar, and what it cannot take is a SyntaxError where it stands

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Related:** [#2694](https://github.com/frostney/GocciaScript/issues/2694),
[#2677](https://github.com/frostney/GocciaScript/issues/2677),
[#2688](https://github.com/frostney/GocciaScript/issues/2688),
[#3470](https://github.com/frostney/GocciaScript/issues/3470),
[ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md),
[Type annotations](../type-annotations.md#code-after-a-complete-type)

## Context

A type is erased, and so is every token the parser collects into it. The collectors
(`CollectTypeAnnotationTokens`, `CollectExpressionTypeAnnotation`) take every token up to a stop token, and the
token-level check after them (`ValidateTypeSyntaxTokens`) looks at bracket pairs, at the top level of the type and at
what follows a complete type. Code passed both wherever the check did not look, and was erased with the type without a
word:

- an expression inside a type's brackets or joined to a type by an operator: `let r: (n = 5);`, `let r: Foo<n = 5>;`,
  `let r: Foo + (n = 5);` (#2694);
- an operator after an asserted type: `v as any ++`, `1 as any ~ (n = 5)`, `v as any => 2` (#2677);
- a block on the line after a type when nothing ends the statement: `let a: Foo` / `{ x++ }` without `--compat-asi`, and
  a class field's type followed by a static block (#2688);
- a type that starts with an operator: `let x: ++ n = 1;`, `(x: number): + n++ => x` (#3470).

Each new stop token or special case closed one shape and left the next. TypeScript's parser refuses every one of these
sources but the #2688 ones, where its own semicolon insertion ends the type at the line break and runs the block; a
program with no `--compat-asi` has no such insertion, and there the block was erased. No valid program depends on the
erasure.

## Decision

- **A committed type is read whole by the type grammar** (`Goccia.Parser.TypeGrammar`), after the token-level check
  passes: an annotation (a variable, a parameter, a return type, a class field, a `catch` binding), the type of an `as`
  or `satisfies` assertion, and each type in a `class ... implements` list. The reader follows TypeScript 5.9.3's
  `parseType` and the functions it calls, its lookaheads and line break rules included. The first token it cannot take
  is a `SyntaxError` at that token, naming it: `Unexpected "+" after the type "Foo"`, `"++" is not valid type syntax`,
  `Expected a type before ">"`, `Expected "=>" after a function type's parameters, found ";"`.
- **When the token-level check refuses a type, the earlier fault wins.** If the grammar stops being able to read the
  type at a token before the one the check refused, the error stands at that token. `x: Foo` with a static block on the
  next line and no `;` is `Unexpected "static" after the type "Foo"` at `static`, not an error at the end of the class.
- **Expressions inside a type stay expressions.** A parameter's or a binding element's default and a computed property
  name hold an expression in TypeScript too. The token-level check reads them as it did; it records where each default
  ends, and the reader steps over it. A `;` in the expression outside a function's or a class's body is refused there
  (`(x = 1; n++) => void`, `(x = (1; n++)) => void`), because it would end the statement and erase the next one.
- **A class field's type takes no call after it.** Under ASI the type ends at a line break, and a `(` on the next line
  would open a bodiless method of the same name that erases its parameters' defaults: `p: Foo` / `(n = 5);` is
  `Unexpected "(" after the type "Foo"`, as TypeScript reports it.
- **Stricter than TypeScript's parser where the text holds code or is JSDoc,** each one its checker reports unless a
  `// @ts-nocheck` or `// @ts-ignore` comment silences it: a property signature's initializer (`{ a: T = 1 }`, TS1247),
  an accessor's body in an object type (TS1183), a decorator on a function type's parameter after the first (TS1206;
  TypeScript's parser refuses one on the first), the JSDoc type forms (`*`, `?T`, `!T`, `T?` outside a tuple,
  `function(…)`, `Foo.<T>`, TS8020/17019/17020) and an empty type argument or type parameter list (`Foo<>`, TS1099/1098). An import
  type's attribute value that is not a string, which TypeScript's parser reads as an expression and nothing in
  TypeScript reports, is refused too, as is a `;` between its attributes.
- **More lenient in three places that erase no code,** kept as the parser took them before: a function type as a member
  of a union or an intersection without parentheses (TS1385/1386), a type predicate at the top of any annotation, and a
  private name after `.` in a type query.
- **An `extends` on the line after a type starts no conditional type,** as in TypeScript. Under ASI the type ends at
  the break, in an annotation and in a skipped `type` alias alike, so a class member named `extends` on the next line
  is a member of its own; without ASI the grammar refuses that `extends` in an annotation or an asserted type, and a
  skipped alias still takes it. It continues only the name of an `infer` or of a type parameter, whose constraint
  TypeScript reads across a line break: `type A<T` / `extends string> = T`. Likewise a type that still needs its next
  line takes it under ASI: the number after a negative literal type's `-`, and the parameter list after a generic
  function type's `<T>`.
- **Line breaks between tokens are found in the source text.** The reader and the parser's own line terminator test
  (`HasLineTerminatorBetween`, the type range reader's `BreakBefore`) look for a line terminator in the characters from
  the earlier token's last character up to the later token (`LineTerminatorBetween` in `Goccia.Token`), which says
  what comparing the two tokens' lines says without resolving either line.

## Consequences

- Code is no longer erased inside, before or after a committed type; each case above is a `SyntaxError` at its token,
  in `.ts` and `.tsx`, with and without `--compat-asi`. A type nested more than 1,024 levels deep (256 in a WebAssembly
  build) is left to the token-level check, as types may nest deeper than expressions, so code inside one that deep is
  still erased.
- A file that silences TypeScript's checker with `// @ts-nocheck` and holds one of the stricter forms above no longer
  runs.
- A parameter's default and a computed key's expression are still erased with the type: `(x = n++) => void` and
  `{ [n++]: number }` run nothing. TypeScript's parser takes both, and its checker reports them (TS2371, TS1170).
- Compared with TypeScript 5.9.3's parser over 110,000 generated files, every file this refuses and TypeScript accepts
  is in one of the stricter classes above, and every file it accepts and TypeScript refuses is one of the lenient
  classes or an expression inside a type that the token-level check reads (a computed key, an assignment after an
  assertion). The `.ts` and `.tsx` files of TypeScript's `lib`, `@types/node`, `zod` and `rxjs` parse as they did.
- Each token of a type is read once, so time stays linear in the type's size. A file of 50,000 annotations parses in
  the time it took before: the reader adds work, and the line terminator test that reads characters instead of
  resolving lines saves more than that across the parser.
- Types that are erased whole are not read by the grammar: a `type` alias, an `interface`, a `declare` declaration,
  the type parameter lists of classes, functions and aliases, and an `extends` clause's type arguments. Those stay
  under the token-level check alone.
