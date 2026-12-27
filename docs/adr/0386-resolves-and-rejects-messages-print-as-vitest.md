# The messages of .resolves and .rejects print the value as Vitest's do

**Date:** 2026-12-27
**Area:** `testing`
**Refines:** [ADR 0331](0331-printing-a-value-runs-none-of-its-code.md), whose printing calls no getter, setter or
Proxy trap, and [ADR 0334](0334-a-matcher-reads-what-vitests-message-reads.md), under which a message's text still
runs none of the value's code. Both stand for every other message.
**Related:** [#3648](https://github.com/frostney/GocciaScript/issues/3648),
[Testing API: Promise Matchers](../testing-api.md#promise-matchers-resolves-and-rejects)

## Context

When the Promise given to `.resolves` settles the other way, Vitest 4.1.10 fails with
`promise rejected "<reason>" instead of resolving`, an `AssertionError` whose `cause` is the reason. `.rejects` on a
fulfilled Promise fails with `promise resolved "<value>" instead of rejecting`. Each prints the value with chai's
inspect (loupe), cut at 40 characters. Loupe reads each getter and trap it meets, so `{ get a() { return 5 } }` prints
as `{ a: 5 }`. Vitest's reporter then prints the cause on a line of its own, `Caused by: …`, when the cause is an object
with a `name`.

This library printed both failures in its own words, `Expected Promise to resolve but it rejected with: …`, with the
printer of ADR 0331, which calls no getter. #3648 asks for Vitest's messages, so a report reads the same on both runners
and a test that checks the message passes on both.

## Decision

- **The two messages are Vitest's**, text and printing alike: loupe's form, cut at 40 characters, which reads the
  value's getters and traps as Vitest's does. `{ get a() { return 5 } }` prints as `{ a: 5 }`, and a getter that throws
  raises its error in place of the message, as under Vitest.
- **`.resolves`' failure keeps its cause.** The `AssertionError` has the reason as its `cause`. The runner prints
  `Caused by: <reason>` after the failure's line when the cause is an object with a `name`, as Vitest's reporter does.
  The reason is named as a rejection's reason is everywhere else: by its class when it inherits `Error`'s `name`. That
  reads its `name`, `message` and `constructor`; when one of them throws, the reason keeps the plain text, and the
  failure stands.
- **Every other message stays as ADR 0331 and ADR 0334 decide**: its text runs none of the value's code.

Not chosen:

- **Vitest's text with this library's printer.** The text would match, but a value with a getter would print
  `[Getter]` where Vitest prints its value, and a message check written against Vitest would fail here.
- **A cause line for every reason.** Vitest prints none for a string, `undefined` or an object without a `name`.

## Consequences

- A `.resolves` or `.rejects` message can differ from main's for the same value, and a getter of the value runs while
  the message is made.
- The JSON report's `failedTests` and the summary's `Failed Tests` line hold the message, so a reason longer than 40
  characters is cut there; the console's `Caused by:` line, when there is one, holds it whole.
