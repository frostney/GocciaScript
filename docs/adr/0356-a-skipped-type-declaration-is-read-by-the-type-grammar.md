# A declaration erased whole is read by the type grammar, and what it cannot hold is a SyntaxError where it stands

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0344](0344-a-committed-type-is-read-by-the-type-grammar.md)'s consequence that a type alias, an
interface, a `declare` declaration, a type parameter list and an `extends` clause's type arguments stay under the
token-level check alone; the rest of ADR 0344 stands.
**Related:** [#2693](https://github.com/frostney/GocciaScript/issues/2693),
[#2828](https://github.com/frostney/GocciaScript/issues/2828),
[#3070](https://github.com/frostney/GocciaScript/issues/3070),
[#3519](https://github.com/frostney/GocciaScript/issues/3519),
[Type annotations](../type-annotations.md#declarations-erased-whole)

## Context

ADR 0344 has the type grammar read a committed type: an annotation, an asserted type and an `implements` list. The
declarations that are erased whole were left out. Their parts were found by stepping over brackets, and nothing read
what was between them, so code inside them or after them was erased without a word:

- a type alias's type and a `declare` declaration ran to wherever the skip ended, so `type T = number` with
  `console.log(1)` on the next line and no `;` erased the call, and `declare const x = f()` erased `f()` (#2693);
- a type parameter list and an `extends` clause's type arguments were stepped from their `<` to their `>`, so
  `class C<T = f()> {}`, `function h<T extends f()>() {}` and `class C extends B<f()> {}` erased the call (#2828);
- in a type parameter list a `[` that starts a line continued the type before it, so `class C<A = {}` and then
  `[1, 2] > {}` took the second line into the list and erased it; TypeScript continues a type with `[` only on its
  own line (#3519);
- a type-only import was skipped from `import type` to the next `;`, so with no `;` the next statement was erased with
  it, and so was code after the module name on its line, `import type { A } from "./x.js" f();` (#3070).

No valid program depends on the erasure: TypeScript 5.9.3's parser or checker refuses each of these sources but those
whose next line its own semicolon insertion starts as a statement, which then runs.

## Decision

- **A declaration that is erased whole is read by the type grammar**, each run from a context that says what may start
  it: a type alias's type, a type parameter list (a class's, a function's, an arrow's, a method's, an interface's, an
  alias's, an ambient function's), a type argument list (a class's `extends`, an interface's `extends` list, an
  ambient class's heritage), an interface's body, an ambient class's body, and what follows `declare const`, `let`,
  `var` and `declare function`. The first token the grammar cannot take is a `SyntaxError` at that token, with the
  messages ADR 0344 uses: `Unexpected "(" after the type "f"`, `Unexpected "f" after the type "number"`.
- **Where a declaration ends is where TypeScript ends it.** The skip that finds the run's end keeps its rules; with
  `--compat-asi` a line break ends the declaration where a semicolon could be inserted there, and without it the
  declaration runs on until its `;`, so the next line's first token is the grammar's error, as after an annotation.
  Under ASI a `,` at the start of a line continues an ambient variable list, an initializer goes on across a line
  break where an expression does, the `(` of an ambient function's parameters may start the line after its name,
  and a `{` that starts the line after its signature is its body, refused as one, as in TypeScript.
- **A type-only import is read as a value import is** (`ImportClause`), from `import type`, and ends as one ends. Its
  attributes are read by the routine a value import and a re-export use. `import type "m"` names nothing and is
  refused: erasing it would drop the load `import "m"` asks for. `import type A = require("m")` and
  `import type A = N.B` are read as TypeScript's import aliases and erased. `import type from "./x.js"` and
  `import type, { y } from "./x.js"` stay value imports of a default binding named `type`.
- **An ambient declaration holds only what runs no code,** what TypeScript's checker takes there: an initializer is a
  literal or an enum member (TS1254), which its checker takes only on a `declare const` and a `readonly` property
  (TS1039 elsewhere) and which is taken on every ambient variable and property here, as nothing in it runs; a function,
  a method and an accessor have no body (TS1183); an ambient class's static block is empty (TS1036); an ambient enum
  member's value is a constant, read from the enum's parsed body (TS1066), and its name may be a string in brackets,
  `["x"] = 1`; in an enum that is not `const`, a member with no value after one whose value is no number is taken, as
  TypeScript takes it as a computed member. Anything else is refused where it starts. Two forms TypeScript takes are
  refused as well, as each is code that would never run: a decorator in an ambient class, `@dec p: number`, and a
  default in an ambient variable's binding pattern that is not a value an initializer may be, `declare const { a = f()
  }: T` (`{ a = 1 }` is taken).
- **Expressions in a type follow ADR 0344, and an ambient declaration is stricter.** In a type alias's type, an
  interface, a type parameter list and a type argument list, a parameter's default and a computed property name stay
  expressions, as in an annotation: the token-level check reads them first (`ValidateTypeSyntaxTokens`, reading only the
  expressions), the reader steps over them, and they are erased with the declaration, `{ [n++]: number }` included. An
  ambient declaration, which TypeScript's checker holds to running no code, takes no parameter default (TS2371) and a
  computed property name only when it is a literal, a negative number included, or a name and its members, `[-1]` or
  `[Symbol.iterator]` (TS1166); a name's member named by a string in brackets, `[E["A"]]`, which its checker refuses
  (TS1166), is taken as well.
- **A `>=`, `>>=` or `>>>=` that closes a type argument list leaves its `=` behind**, which starts a type parameter's
  default, `<T extends Array<number>= number[]>() => T`, as TypeScript's scanner, which scans a `>` alone in a type,
  reads it. After a complete type the `=` is refused: `type T = Array<number>=` is a `SyntaxError`.
- **A class member's type parameters may start the line after its name, or after its `?`, under ASI**, as no member
  starts with a `<`. After a field's type the line break ends the field, and the `<` is refused (TS1068).

## Consequences

- Code is no longer erased inside or after a skipped declaration; each case above is a `SyntaxError` at its token, in
  `.ts` and `.tsx`, with and without `--compat-asi`. `Goccia.AST` and `goccia:ast` output is unchanged, and the
  bytecode format version is unchanged. A type nested more than 1,024 levels deep (256 in a WebAssembly build) is left
  to the token-level check, as ADR 0344 leaves one in an annotation, so code after one that deep is still erased.
- Without ASI a skipped declaration that ends its line without a `;` now refuses the next line, as an annotation does.
  Of 9,703 distinct `.ts`, `.tsx`, `.mts`, `.cts` and `.d.ts` files in `node_modules` and TypeScript's `lib`, the build
  refuses 237 more than before without ASI, each at the first token of a line after a declaration with no `;`, 224 of
  them after an `import type`; with `--compat-asi` it accepts and refuses the same files as before. The 74,524
  distinct type aliases, interfaces, `declare` declarations, type parameter lists and type-only imports TypeScript's
  parser takes out of those files all parse, with and without ASI.
- A source that silences TypeScript's checker and holds one of the stricter forms (a non-literal ambient initializer, an
  ambient body, a non-constant ambient enum value, an ambient default or computed name that is not a literal or a name)
  no longer runs. So does one the skip took before that TypeScript refuses: an empty type parameter list on a class, a
  function or a signature (TS1098) and an empty type argument list (`Foo<>`, TS1099), both of which its checker reports,
  and an arrow's empty type parameter list and a `>=` or a `<<` after a complete type, which its parser reports. An
  interface's and a type alias's empty type parameter list, `interface I<> {}`, which TypeScript reports nowhere, is
  still taken.
- A computed name's and a default's expression in a type is still erased with it, as ADR 0344 keeps it in an
  annotation: `interface I { [f()]: number }` calls nothing, which TypeScript's checker reports (TS1169).
- `type`, `interface` and `namespace` followed by a line break still start a declaration without ASI, where TypeScript
  reads the word as a name: without ASI no reading of those lines as two statements exists.
