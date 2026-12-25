# A matcher reads what Vitest's message reads, and a test.each title prints as Vitest prints it

**Date:** 2026-12-25
**Area:** `testing`
**Refines:** [ADR 0330](0330-a-failure-message-prints-a-function-by-its-own-name-and-kind.md), which reads no getter
to name a function in a message; a matcher now also makes the reads Vitest's message makes, and a `test.each` title
under `%s` turns a function into text as Vitest does. The rest of ADR 0330 stands.
**Related:** [#3450](https://github.com/frostney/GocciaScript/issues/3450),
[#3263](https://github.com/frostney/GocciaScript/issues/3263),
[Testing API: Errors in failure messages](../testing-api.md#errors-in-failure-messages)

## Context

Vitest 4.1.10, the release the differential check pins, prints values in two places a script can see.

- **Titles.** `@vitest/runner`'s `formatTitle` fills a `test.each` title with `@vitest/utils`' `format`: `%s` calls a
  value's own `toString` (an object's that it overrides; `-0` and bigints print as `-0` and `12n`), `%o`, `%O`,
  `$name` and `$a.b` print through loupe, which chai uses too, `%c` takes a value and prints nothing, and `%%` writes
  `%` and, after the title, the value it left over. Each of these reads the value's getters and Proxy traps, and an
  error one of them throws propagates out of `test.each`, which fails the file while Vitest collects it. This library
  printed titles with its failure-message display, so a quarter of a generated set of titles differed: arrays, maps,
  sets, class instances, `-0`, bigints, symbols, boxed values, `%c`, `%%`, and rows with fewer or more values.
- **Messages.** chai builds a failed matcher's message by printing the subject, the actual and the expected value with
  loupe, and some matchers build it on every call, a pass included: `toHaveBeenCalledWith` prints its arguments,
  `toHaveProperty` its expected value, `toContain` its item, and `toMatchObject` walks the received value for the part
  it would print. On a failure the spy matchers diff each recorded call with pretty-format, and the runner copies the
  two sides a failed assertion carries, diffs the copies, prints each side again and serializes the error. Each step
  reads getters, traps and `toJSON`, and an error one of them throws propagates: out of the assertion, or, from the
  runner, in the assertion's place as the test's failure. This library's messages read none of that, so a test whose
  value has a throwing getter passed here and threw under Vitest, or failed with a different error.

## Decision

- **A title is Vitest's, line for line.** `formatTitle`, the parts of `format` it calls and loupe are ported into
  `prelude/testing.js`. A title reads what Vitest's reads, in its order, and an error thrown while it is made
  propagates out of `test.each` and `describe.each`, as in Vitest. Under `%s` a function is turned into text by
  `String`, as Vitest does, so a revoked proxy throws there; under `%o`, `%O` and `$name` it prints by ADR 0330's form,
  reading no getter, which is the one place a title reads less than Vitest's.
- **A message keeps its text and makes Vitest's reads.** Each matcher makes the reads Vitest's makes, at the moment
  Vitest makes them: chai's printing of the subject, the actual and the expected value (in the order its message
  names them), the reads made on every call, the spy matchers' diff of each call, and the runner's copy, diff,
  printing and serialization of the two sides, made where the runner records a test's failure. Their text is thrown
  away; the message is this library's own. An error one of them throws propagates where Vitest lets it, and one the
  runner's step throws is the test's failure in the assertion's place. `expect.extend` matchers are read as Vitest
  reads their result: `pass`, `message`, `actual`, `expected` and `meta`, in that order, then the two sides.

Not chosen:

- **Printing Vitest's message text.** Every message would change, with every test that pins one, for no change in
  what a test sees beyond its text.
- **Reading only on a failure.** Vitest's `toHaveBeenCalledWith` and three other matchers read on a pass too, and a
  test that passes here would still throw there.
- **The failure-message display for titles and reads.** Vitest prints titles and chai's messages with loupe, whose
  text, truncation and reads differ from pretty-format's and from the display's; the display reads no getter once
  printing a value runs none of its code, so it can make neither.

## Consequences

- The library holds a port of loupe beside its pretty-format port. Titles and the message reads use it; failure
  messages and snapshots do not.
- A title that held an array, a `Map` or `Set`, a class instance, `-0`, a bigint, a symbol, a boxed value, a matcher
  with a sample, `%c`, `%%`, or fewer or more values than placeholders reads differently, and with it the key of an
  external snapshot stored under it ([ADR 0096](0096-host-injected-snapshot-testing.md)): the stored entry becomes
  obsolete and a new one is written.
- A test whose value has a throwing getter, `toJSON` or Proxy trap that Vitest's message reaches fails here with that
  error, as under Vitest, where it passed or failed with the assertion's message before. A passing
  `toHaveBeenCalledWith`, `toHaveProperty` with a value, `toContain` and `toMatchObject` read their values on every
  call.
- Some reads still differ from Vitest's. `toMatchObject` reads each key of the two values once, where Vitest's
  `subsetEquality` reads it up to five times. A matcher's sample printed in this library's own message is read once
  more than Vitest reads it. In both cases the same getters are read and the same first read throws. Trap reads
  follow Vitest's only where the two libraries read the same properties; pretty-format's plugins' tests, which read
  `$$typeof` and `constructor` on each object Vitest prints, are not made. When a read the runner makes throws,
  `afterEach` still runs; under Vitest the error escapes the runner's handler and skips it.
- `toBeNaN` converts its value with `Number()` and `toHaveLength` counts an object's own keys, so on an object with a
  `length` the verdict is this library's own, and the reads that follow it differ from Vitest's.
- `tests/built-ins/Goccia/expect/vitestReads.js` and the title checks in `scripts/test-cli.ts` pin the reads and the
  titles.
