# A failure message prints a function by its own name and kind, in one form, without calling a getter

**Date:** 2026-12-24
**Area:** `testing`
**Refines:** [ADR 0287](0287-a-failure-message-prints-an-error-by-name-message-and-what-equality-compares.md), which
names errors in a failure message; this record names functions the same way. The rest of ADR 0287 stands.
**Related:** [#3414](https://github.com/frostney/GocciaScript/issues/3414),
[Testing API: Functions in failure messages](../testing-api.md#functions-in-failure-messages)

## Context

The display form of `prelude/console.js`, which the testing library prints a failed assertion's values with, listed
a function's own enumerable properties and nothing else, so every function and class printed as `{}`:
`expect(save).toBe(load)` read `Expected {} to be {}`, and a mock printed as a list of its methods, each `{}`.

Vitest 4.1.10, the release the differential check pins, prints a function in two forms in one message. Outside a
matcher's sample it prints `[Function save]`, `[Function]` without a name and `[AsyncFunction af]` for that kind,
reading `name` and `Symbol.toStringTag` with their getters. Inside a sample, which it prints with pretty-format, it
prints `[Function save]`, `[Function anonymous]` and `[Function af]`. It prints any `name` value (`[Function 42]`),
and a getter that throws, or a revoked proxy, raises that error in place of the assertion's message.

## Decision

- **One form in the whole message:** Vitest's outside a sample. `[Function save]`, `[Function]` without a name,
  `AsyncFunction`, `GeneratorFunction` or `AsyncGeneratorFunction` for those kinds, a class as `[Function Foo]`. A
  matcher's sample in a message uses it too. A snapshot keeps pretty-format's form, so stored snapshots do not change.
- **No own properties.** Equality compares a function by identity, so they say nothing about a failure, and Vitest
  leaves them out.
- **The name and the kind are read without calling code.** The name is the function's own `name` when it is a data
  property that holds a string; the kind is the first `Symbol.toStringTag` data property on its prototype chain. A
  getter there is not called, a `name` of another type counts as none, and a function whose properties cannot be read
  (a revoked proxy, a proxy whose traps throw) prints as `[Function]`. Printing a message calls no getter it did not
  call before ([#2834](https://github.com/frostney/GocciaScript/issues/2834)) and raises nothing, as ADR 0287 chose for
  errors.

Not chosen:

- **Vitest's two forms.** A reader would see `save` printed two ways in one line, and one message would mix
  `[Function]` and `[Function anonymous]` for the same kind of value.
- **Reading `name` with its getter, as Vitest does.** It runs script code to build a message and can replace the
  assertion's message with the getter's error.
- **Printing any `name` value.** A `name` that is an object would be turned into text by its own `toString`, which
  runs script code too; a string is what names a function.

## Consequences

- A `test.each` title prints a function by this form under `%o`, `%O` and `$name`, and by its source text under `%s`,
  as Vitest's title does; a title that holds a function changes, and with it the key of an external snapshot stored
  under it ([ADR 0096](0096-host-injected-snapshot-testing.md)).
- A function whose `name` is a getter, or not a string, prints as `[Function]` where Vitest prints that name, or
  raises what its getter throws.
- A proxied function prints its kind as `Function`, so that printing it runs no trap but the one for its own `name`;
  Vitest reads the kind through the proxy and prints `[AsyncFunction af]` for an async one.
- A thrown function and `.toBeInstanceOf()`'s subject print in this form too. ADR 0287 read any object other than an
  error that carries a string `name` and `message` as `Name: message`; a function is no longer read that way.
- `tests/built-ins/Goccia/expect/functionMessages.js` pins each form and each case that must not raise.
