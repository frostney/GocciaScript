# A decorator is what the decorators grammar allows

**Date:** 2026-12-25
**Area:** `parser`, `decorators`
**Refines:** [ADR 0332](0332-a-token-asked-for-by-name-is-read-as-an-operator-first.md), whose Consequences say a
decorator's own expression is a primary expression and a chain of calls and members, and leave what a decorator may
hold to #3471. The rest of ADR 0332 stands.
**Related:** [#3471](https://github.com/frostney/GocciaScript/issues/3471),
[tc39/ecma262#2417](https://github.com/tc39/ecma262/pull/2417) (Decorators),
[Language](../language.md)

## Context

The parser read a decorator as any primary expression followed by any chain of calls and members. So `@1 class C {}`,
`@"s"`, `@[d]`, `@/re/`, `@new d()`, `@this`, `@d()()` and `@d().e` parsed, and most failed only when the file ran,
with `TypeError: Decorator must be a function`.

The decorators proposal, written as a pull request against the language specification (tc39/ecma262#2417), gives a
decorator its own grammar:

- `Decorator : @ DecoratorMemberExpression | @ DecoratorParenthesizedExpression | @ DecoratorCallExpression`
- `DecoratorMemberExpression : IdentifierReference | DecoratorMemberExpression . IdentifierName |
  DecoratorMemberExpression . PrivateIdentifier`
- `DecoratorParenthesizedExpression : ( Expression[+In] )`
- `DecoratorCallExpression : DecoratorMemberExpression Arguments`

The proposal's own site still serves an older draft. Babel's parser (`decorators` plugin, version `2023-11`) reads
this grammar with `allowCallParenthesized: false`; its default also accepts `@(d)()`. TypeScript 5.9.3 reads it in a
`.ts` file, and also accepts type arguments on the call (`@d<T>()`) and a non-null `!`.

## Decision

The parser reads a decorator by that grammar and nothing else.

- **What it accepts.** A name, names and private names joined by `.`, one call of that, or an expression in
  parentheses. The name is an `IdentifierReference` as anywhere else, so a reserved word, `let` in strict code,
  `yield` in a generator and `await` where it is an operator are no names. An escaped keyword gets the message it
  gets elsewhere, `Keyword must not contain escaped characters`, and so does `await` at a module's top level,
  `Module code must not use await as an identifier`.
- **Where it refuses.** At the token that cannot stand there: a token after the `@` that starts none of these forms
  (`@1`, `@new d()`, `@this`), and a `.`, `?.`, `(`, template or `[` after the end of one (`@d()()`, `@d().e`,
  `@(d)()`, `@d?.e`, ``@d`x` ``, `@d[0]`). The message says what a decorator may be:
  `A decorator is a name, names joined by ".", one call of them, or an expression in parentheses`, and the
  suggestion is to wrap any other expression in parentheses, `@(expression)`.
- **A `[` in a class body.** After a decorator on a class member, a `[` starts the member's computed name, as the
  grammar reads it: `@d [key]() {}`. It is refused only outside a class body.
- **`@(d)()`.** Refused, as the grammar and Babel with `allowCallParenthesized: false` refuse it, though Babel's
  default accepts it.

## Consequences

- A decorator that the grammar does not allow is a `SyntaxError` before the file runs, where it parsed before and
  failed when it ran. Each valid form reads and runs as before.
- `@yield` in a generator, `@await` in an async function or a class static block, and `@let` in strict code get the
  decorator message, where they had `Unexpected reserved word` or `Expected expression`: the token cannot stand there,
  and the message names what can.
- A token that cannot follow a whole decorator, such as `+` in `@a + b class C {}`, is still refused at that token
  with the message it had, `Decorators can only be applied to class declarations`: the decorator before it is
  complete.
- TypeScript's type arguments on a decorator's call are refused in a `.ts` file as before (#3523). TypeScript's `!`
  after a decorator stays refused, as Babel's TypeScript reading refuses it.
