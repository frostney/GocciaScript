# A type alias reads its type parameter list as a class does, across line breaks

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Related:** [#3109](https://github.com/frostney/GocciaScript/issues/3109),
[#3051](https://github.com/frostney/GocciaScript/issues/3051),
[#3071](https://github.com/frostney/GocciaScript/issues/3071),
[#2828](https://github.com/frostney/GocciaScript/issues/2828),
[#3495](https://github.com/frostney/GocciaScript/issues/3495),
[ADR 0291](0291-an-interface-declaration-is-read-part-by-part.md),
[ADR 0329](0329-a-declaration-head-reads-the-token-after-its-name-as-a-punctuator.md),
[Type annotations](../type-annotations.md#automatic-semicolon-insertion-and-type-syntax)

## Context

A type alias binds nothing, so the parser erases it. It skipped the alias from its name to the end of its statement,
with the rule for line breaks that every skipped type declaration shares, and then walked the skipped tokens with a
counter of its own for the type parameter list, the `=` and the type (#3071). A line break ended the skip wherever the
token before it could end a type, so under `--compat-asi` a list that went on across lines was cut:

```ts
type T<A
= number> = A;
console.log("after");
```

`type T<A` ended at the line break, and its `<` was reported as unclosed. A `>=` that closed the list on the next line
(`type T<A = Array<number>` and then `>= A;`) was cut the same way, and so was a list that started on the line after
the name (`type T` and then `<A> = A;`), reported as an alias with no `=`. TypeScript 5.9.3 reads each, and without
`--compat-asi` each ran. A class and an interface with the same head and the same break ran under `--compat-asi` too:
their heads are read part by part (ADR 0291), and their lists by the type scanners' shared reader.

## Decision

**The alias's head is read part by part, before its type is skipped.** After the name comes its type parameter list
where it has one, then the `=`, then the type:

- **The list** is read by `CollectGenericParameters`, the reader of a class's list, from a `<` right after the name,
  on the name's line or the next, to the `>` that closes it. No line break inside it ends the alias, whatever token
  starts the next line. A `>=`, `>>=` or `>>>=` that closes it is split there, so its `=` is the alias's
  (`type Box<T>= T[]`), and a `>` after the list's own is left for the head to report (ADR 0329). What the list holds
  is still not checked (#2828).
- **The `=`** may start a line too (#3051). Any other token after the name or the list is
  `Expected "=" after type alias name` (`... or its type parameters`) at that token, as before.
- **The type** is skipped from the token after the `=` with the same rule for line breaks as before, and only its
  presence is asked for (`Expected a type after "="`).

The plain alias, `export type`, `declare type` and `export declare type` are read by the same code, in a module and in
a script, with and without `--compat-asi`. A `<` that starts the next line opens the list because `type T` alone is no
statement: under ASI `type` begins an alias only with its name on its own line, so a `type` alone on a line is still a
read of a variable, and `type < A > (1)` is still the call or the comparison it was.

The walk that remains in the skip counts only the angle brackets of the alias's type, for a `>=` at the end of a line
inside a generic function type's list (`type F = <T extends Array<number>=` and then `number[]>() => T`).

### Rejected

- **Teaching the skip's line-break rule that a break inside an open list continues it.** That keeps two bracket models
  for one list, the shared reader for a class and a counter for an alias, which is what made the alias differ.
- **Reading the list with `SkipDeclarationTypeList`, the interface's reader.** It steps the same tokens with the same
  scanner, but opens the list as a type argument list; `CollectGenericParameters` opens it as a type parameter list,
  which is what an alias's list is, and is the reader the issue names for a class.

## Consequences

- The three cut forms and the list that starts on the next line run under `--compat-asi`, as TypeScript reads them,
  with every prefix: `type T<A` and then `= number> = A;`, `type T<A extends string` and then `= "x"> = A;`,
  `type T<A = Array<number>` and then `>= A;`, and `type T` and then `<A> = A;`.
- Messages that change, at the token where the class's reader stops: a `>` after the list's own
  (`type T<U>> = U;`, `type T<U>>= U;`, `type T<U>>>> = U;`, `type T<U>>>= U;`) was `Unexpected ">>" in type syntax`,
  `">>="`, `">>>"` or `">>>="` at the list's closer and is now `Expected "=" after type alias name or its type
  parameters` at the token after the list's `>`, where TypeScript reports `'=' expected`. A `}` that closes an object
  type while a `<` inside it is open (`type T<U extends { a: Array<number }> = U;`) was `Unclosed "<" in type syntax`
  at the list's `<` and is now `Unexpected "}" in type syntax` at the `}`, as it is in a class's list. A list that
  never closes is read to the end of the source, as a class's is, so a closing bracket after it that closes nothing
  is reported at that bracket.
- The limit of ADR 0289 now holds in an alias's type parameters as in a class's: where 33 generic function types nest
  at the start of a type argument list in a constraint or a default, the `<<` that starts them is left as a shift,
  and `type Q<F extends Array<<T0>(x: …) => T0>> = F;` at that depth is `Expected "=" after type alias name or its
  type parameters`, where the alias's own counter erased it and the next statement ran. TypeScript has no such limit.
  The type after the `=` is still not read, so 33 heads there still run.
- Under ASI an `=` on the line after `import type X<T>` no longer continues the statement, which then ends before it:
  only an `=` right after the name of an `import type` does. TypeScript refuses `import type X<T>` on one line or two.
- In a file where JSX is recognized (`.tsx`, `.jsx`, `.js`, `.mjs`), a `<` that starts the line after the name is
  still taken by the JSX pass for an element, as it is after the name of an interface or a class (#3495).
- The list is read in one pass, so the head takes time in proportion to its length.
