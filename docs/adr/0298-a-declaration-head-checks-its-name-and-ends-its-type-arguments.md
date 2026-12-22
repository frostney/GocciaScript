# A declaration head checks its name and ends its type arguments where a class's head does

**Date:** 2026-12-22
**Area:** `parser`, `types as comments`
**Related:** [#3121](https://github.com/frostney/GocciaScript/issues/3121),
[#2828](https://github.com/frostney/GocciaScript/issues/2828),
[ADR 0291](0291-an-interface-declaration-is-read-part-by-part.md),
[ADR 0294](0294-an-ambient-class-enum-namespace-or-module-is-read-up-to-its-body.md),
[Type annotations](../type-annotations.md)

## Context

ADRs 0291 and 0294 read the head of an interface and of an ambient class, enum, namespace or module part by part. The
name of an ambient enum, class or function was already checked: `debugger` and a reserved word written with a Unicode
escape name nothing (ES2026 §12.7.2, §13.1.1), so `declare enum class {}` is
`Keyword must not contain escaped characters`. The name of an `interface` and of a `type` alias was taken as it came, in
every form: `interface debugger {}`, `type if = number;` and `export default interface class {}` were erased
and the file ran (#3121). TypeScript 5.9.3 reports each of them.

## Decision

**The name of an interface and of a type alias is checked as an ambient declaration's name is.** `debugger`, plain or
written with an escape, is `Unexpected reserved word "debugger"`, and a keyword written with a Unicode escape is
`Keyword must not contain escaped characters`, each at the name, with and without `--compat-asi`, in the plain,
`export`, `declare`, `export declare` and `export default interface` forms, in a block and in a function body. The name
is checked before the rest of the declaration is read, so it is the error reported. The check is the one an ambient
name and an interface's `extends` entry already use, so the words reserved only in strict code (`let`, `static`,
`implements`, `yield`) and `await` stay names, and so does an escape that spells no reserved word (`D`).

## Consequences

- Source that ran before is now a `SyntaxError`: an interface or a type alias named `debugger` or a reserved word
  written with an escape. TypeScript's parser or checker refuses each of them (TS2427, TS2457, TS1359, TS1260).
- A declaration inside the body of a `declare namespace`, `declare module` or `declare global` is skipped with that body
  and is not checked, as ADRs 0291 and 0294 record.
- What a type parameter list holds is still not checked, so `interface I<debugger> {}` is erased
  ([#2828](https://github.com/frostney/GocciaScript/issues/2828)).
