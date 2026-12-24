# A declaration head checks its name and ends its type arguments where a class's head does

**Date:** 2026-12-22
**Area:** `parser`, `types as comments`
**Related:** [#3121](https://github.com/frostney/GocciaScript/issues/3121),
[#3114](https://github.com/frostney/GocciaScript/issues/3114),
[#3115](https://github.com/frostney/GocciaScript/issues/3115),
[#3113](https://github.com/frostney/GocciaScript/issues/3113),
[#2828](https://github.com/frostney/GocciaScript/issues/2828),
[ADR 0291](0291-an-interface-declaration-is-read-part-by-part.md),
[ADR 0294](0294-an-ambient-class-enum-namespace-or-module-is-read-up-to-its-body.md),
[Type annotations](../type-annotations.md)

## Context

ADRs 0291 and 0294 read the head of an interface and of an ambient class, enum, namespace or module part by part. The
name of an ambient enum, class or function was already checked: `debugger` and a reserved word written with a Unicode
escape name nothing (ES2026 §12.7.2, §13.1.1), so `declare enum \u0063lass {}` is
`Keyword must not contain escaped characters`. The name of an `interface` and of a `type` alias was taken as it came, in
every form: `interface debugger {}`, `type \u0069f = number;` and `export default interface \u0063lass {}` were erased
and the file ran (#3121). The first name of `declare namespace` and `declare module` was not checked either, and a
string after `namespace` was read as a module's: `declare namespace debugger {}`, `declare namespace \u0063lass {}` and
`declare namespace "m" {}` ran (#3114). ADR 0294 left the namespace case open. TypeScript 5.9.3 reports each of them.

An ambient class's `extends` expression went on after its type arguments through a `.`, a `?.`, a `[`, a `!` or a
second `<`: `declare class C extends A<B>.C {}` and `declare class C extends A<B>[0] {}` ran (#3115), where a class that
is not ambient refuses the same heads with `Expected "{" before class body` at the token after the `>`. TypeScript's
parser refuses a `.`, a `?.` before a name, a `[`, a `!` and a second `<` there too (TS1477 and `',' expected`), and
reads the other optional chains, as the decision below records.

After the `>` that closes a class's type parameters, a method's type parameters or the type arguments of a class's
`extends` or `implements` clause, a `/` started a regular expression: `class C<T> / 2 {}` reported
`Unterminated regular expression literal` at the end of the line (#3113). The reader of those lists looked at the token
after the `>` before its caller asked for it, under the goal that reads a `/` as the start of a regular expression, so
the head could not read it as the punctuator it reads elsewhere. ADR 0294 recorded the case as left open.

## Decision

**The name of an interface and of a type alias is checked as an ambient declaration's name is.** `debugger`, plain or
written with an escape, is `Unexpected reserved word "debugger"`, and a keyword written with a Unicode escape is
`Keyword must not contain escaped characters`, each at the name, with and without `--compat-asi`, in the plain,
`export`, `declare`, `export declare` and `export default interface` forms, in a block and in a function body. The name
is checked before the rest of the declaration is read, so it is the error reported. The check is the one an ambient
name and an interface's `extends` entry already use, so the words reserved only in strict code (`let`, `static`,
`implements`, `yield`) and `await` stay names, and so does an escape that spells no reserved word (`\u0044`).

**The first name of a namespace and of a module named by an identifier is checked the same way.** Its parts after a `.`
stay names whatever they are (`declare namespace Shapes.debugger {}`), as ADR 0294 has them. **Only a module is named
by a string:** a string after `namespace` is `Expected namespace name` at the string, TypeScript's `Identifier expected`.
`declare module "m" {}` is read as before. `declare namespace class {}` keeps its message,
`Expected ";" between expressions` at `namespace`: after `declare`, `namespace` and `module` begin a declaration only
before a name or a string, as `type` and `interface` do only before a name, and a keyword is neither, so the line is
`declare` and a second word, as `declare interface class {}` is.

**Type arguments end an ambient class's `extends` expression unless a call's `(` or a template follows them**, which
is where a class that is not ambient reads them as part of the expression: there type arguments are a call's or a
tagged template's, and anything else ends the expression. Any other token after the `>` is
`Expected "{" before class body` at that token, with and without `--compat-asi`; `A<B>(1).C` and ``A<B>`t` `` go on as
before. That refuses heads TypeScript's parser reads: an optional chain of any kind after the `>`
(`declare class C extends A<B>?.() {}`, `A<B>?.<C>()`, `A<B>?.[0]`), and an element access or an optional call on the
line after it (`declare class C extends A<B>` and then `[0] {}` or `?.() {}`), which it reads as a part of the
instantiated expression. A class that is not ambient refuses each of them at the same token, and the ambient head
follows that class, as ADR 0294 has it follow it for a `,` after the expression. In a `.ts` file `A<B>?.<C>()` and
`A<B><D>` are read this way; elsewhere a `<C>` there starts a JSX element.

**The token after a type parameter or type argument list is read by the head it ends, not by the list's reader.** No
expression starts after a class's type parameters (a declaration, an expression or an ambient class), after a method's
type parameters, or after the type arguments of a class's `extends` or `implements` clause, so the head reads that
token under the goal that takes a `/` for a punctuator. A `/` or a `/=` there is the `SyntaxError` any other token
there is, at that token: `Expected "{" before class body`, `Expected "," or "{" after implemented interface` or
`Expected "(" after a method name`, and TypeScript's parser reports an error at the same token. Every other reader of
such a list reads the token after it as it did, under its own goal. A function's type parameters are followed by its
`(` read under the goal of a statement's or expression's start, and a `/` after a function's name, with or without type
parameters, starts a regular expression there too, so that is a question of the function head, left out here
([#3136](https://github.com/frostney/GocciaScript/issues/3136)).

## Consequences

- Source that ran before is now a `SyntaxError`: an interface, a type alias, a namespace or a module named `debugger`
  or a reserved word written with an escape, and a namespace named by a string. TypeScript's parser or checker refuses
  each of them (TS2427, TS2457, TS2819, TS1359, TS1003).
- `declare class C extends A<B>.C {}`, `A<B>?.C`, `A<B>[0]`, `A<B>!`, `A<B><D>`, `A<B>?.()`, `A<B>?.<C>()` and
  `A<B>?.[0]` after an ambient class's `extends` are now a `SyntaxError` at the token after the `>`, as they are for a
  class that is not ambient.
- `class C<T> / 2 {}` and the other heads above report the `/` where they reported a regular expression with no end;
  `class C<T> /x/ {}` reports the same token as before. Nothing that ran before stops running for this rule.
- A declaration inside the body of a `declare namespace`, `declare module` or `declare global` is skipped with that body
  and is not checked, as ADRs 0291 and 0294 record.
- What a type parameter list holds is still not checked, so `interface I<debugger> {}` is erased
  ([#2828](https://github.com/frostney/GocciaScript/issues/2828)).
