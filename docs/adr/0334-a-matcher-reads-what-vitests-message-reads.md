# A matcher reads what Vitest's message reads, and a test.each title prints as Vitest prints it

**Date:** 2026-12-25
**Area:** `testing`
**Refines:** [ADR 0330](0330-a-failure-message-prints-a-function-by-its-own-name-and-kind.md), which reads no getter
to name a function in a message; a matcher now also makes the reads Vitest's message makes, a function's `name` and
`Symbol.toStringTag` getters included, and a `test.each` title prints a function as Vitest does. A message's text still
names a function by ADR 0330's form. And
[ADR 0331](0331-printing-a-value-runs-none-of-its-code.md), whose printing runs none of a value's code: that stands for
every message's text, which now prints a matcher's sample the same way, where ADR 0331 read it and printed the matcher
by its name when that threw; and a `test.each` title, which ADR 0331 printed without reading a getter, is Vitest's.
**Related:** [#3450](https://github.com/frostney/GocciaScript/issues/3450),
[#3263](https://github.com/frostney/GocciaScript/issues/3263),
[Testing API: Errors in failure messages](../testing-api.md#errors-in-failure-messages)

## Context

Vitest 4.1.10, the release the differential check pins, prints values in two places a script can see.

- **Titles.** `@vitest/runner`'s `formatTitle` fills a `test.each` title with `@vitest/utils`' `format`: `%s` calls a
  value's own `toString` (an object's that it overrides; `-0` and bigints print as `-0` and `12n`), `%o` and `%O`
  print through loupe, which chai uses too, `$name`, `$a.b` and a tagged template's names through chai's `objDisplay`,
  loupe cut near 40 characters, `%c` takes a value and prints nothing, and `%%` writes `%` followed by the next
  value, which it uses up. Each of these reads the value's getters and Proxy traps, and an
  error one of them throws propagates out of `test.each`, which fails the file while Vitest collects it. This library
  printed titles with its failure-message display, so 436 of a generated set of 909 titles, about half, differed:
  arrays, maps, sets, class instances, dates, patterns, typed arrays, promises, `-0`, bigints, symbols, boxed values,
  strings under `%o`, `%O`, `$name` and a tagged template, which Vitest quotes, `%c`, `%%`, `%$`, `$0`, and rows with
  fewer values.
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
  `String`, as Vitest does, so a revoked proxy throws there, and under `%o`, `%O` and `$name` by its
  `Symbol.toStringTag` and `name`, as loupe prints it.
- **A message's text runs none of the value's code, a matcher's sample included** ([ADR 0331](0331-printing-a-value-runs-none-of-its-code.md)):
  a getter in a sample prints as `[Getter]`, so a matcher in two places of a message prints alike.
- **Comparing makes Vitest's `equals` reads.** `.toEqual()` and `.toStrictEqual()` read the `asymmetricMatch`
  property of each side before they compare it, and walk both sides' prototypes for Vitest's
  `a instanceof URL && b instanceof URL`, so a getter or a Proxy trap there runs, and what it throws fails the
  assertion, as in Vitest. A plain object's `asymmetricMatch` method is not called, where Vitest calls it.
- **A message keeps its text and makes Vitest's reads.** Each matcher makes the reads Vitest's makes, at the moment
  Vitest makes them: chai's printing of the subject, the actual and the expected value (in the order its message names
  them), the reads made on every call, the spy matchers' diff of each call, and the runner's copy, diff, printing and
  serialization of the two sides, made where the runner records a test's failure, its diff printing an error through
  pretty-format's `ErrorPlugin` (`message`, `cause`, the other own enumerable properties, an `AggregateError`'s
  `errors`, `name`, and its constructor's name when that is `Error`). Their text is thrown away; the message is this
  library's own, made before them, so it prints each value as Vitest's printer met it, before a getter's read could
  change it. An error one of them throws propagates where Vitest lets it, and one the runner's step throws is the test's
  failure in the assertion's place. `expect.extend` matchers are read as Vitest reads their result: `pass`, `message`,
  `actual`, `expected` and `meta`, in that order, then the two sides. Where Vitest prints a matcher (its chai inspect
  hook and `toAsymmetricMatcher`), it prints a second time without `toJSON` when the first throws, and an error from
  inside the matcher comes out as pretty-format's `PrettyFormatPluginError`; both are made here too.
- **Values whose reads can run no code skip the reads made on a pass.** Before `toHaveBeenCalledWith`,
  `toHaveProperty`, `toContain` and `toMatchObject` read a value on every call, one walk asks the host whether it is a
  primitive, or a plain object, array or function without an accessor, symbol key, proxy or key Vitest's printing
  calls, holding only such values, with the intrinsic prototypes it reaches unchanged. Such a value's reads can run no
  code and throw nothing, so they are left out; any other value is read as Vitest reads it.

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
- A title that held an array, a `Map` or `Set`, a class instance, a date, a pattern, a typed array, a promise, `-0`, a
  bigint, a symbol, a boxed value, a matcher with a sample, a string under `%o`, `%O`, `$name` or a tagged template,
  `%c`, `%%`, `%$`, `$0`, or fewer values than placeholders reads differently, and with it the key of an
  external snapshot stored under it ([ADR 0096](0096-host-injected-snapshot-testing.md)): the stored entry becomes
  obsolete and a new one is written.
- A test whose value has a throwing getter, `toJSON` or Proxy trap that Vitest's message reaches fails here with that
  error, as under Vitest, where it passed or failed with the assertion's message before. A passing
  `toHaveBeenCalledWith`, `toHaveProperty` with a value, `toContain` and `toMatchObject` read their values on every
  call.
- Some reads still differ from Vitest's. `toMatchObject` reads each key of the two values once, where Vitest's
  `subsetEquality` reads it up to five times, and walks a pair of arrays it meets again once, where Vitest walks it
  again on every path that reaches it (2^n times through n arrays that each hold the next one twice). The same
  getters are read and the same first read throws. Trap reads
  follow Vitest's only where the two libraries read the same properties; pretty-format's plugins' tests, which read
  `$$typeof`, `constructor` and `constructor.name` on each object Vitest prints, and `nodeType` and `tagName` and call
  `hasAttribute` on one whose constructor has a name, are not made: a getter only they reach can leave a test passing
  that fails under Vitest, and a revoked proxy in an error's `cause` throws from another trap than Vitest's. Also not made: a read of `Array[Symbol.species]`, a getter Vitest's array methods can reach; the
  `toString` `toContain` calls on an item it looks for in a string, and the `Array.from` and inspection reads of an
  iterable it searches; `toBeOneOf`'s halving of its depth past 10,000 characters; the type tag `toHaveLength` reads;
  the `new thrown()` chai's class name makes of a thrown function without a name; the second reads of
  `serializeValue`'s `??=`, and its `safe` wrapper around `cause`. `toHaveReturnedWith` and `toThrow` make their text
  after the reads. In titles, loupe's `Map` and `Set` use the `forEach` captured at startup, an inspect hook under
  `%s` gets depth 2 and no `stylize`, and `NodeList` and `HTMLCollection` print as other objects. When a read the runner makes throws,
  `afterEach` still runs; under Vitest the error escapes the runner's handler and skips it.
- An `expect.extend` matcher printed inside another's arguments is printed afresh at each layer, as Vitest prints it,
  so the reads of matchers nested in each other's arguments grow tenfold a layer past seven: Vitest takes 30 ms for
  eight layers and did not finish fourteen in five minutes, and neither does this library.
- `toBeNaN` converts its value with `Number()` and `toHaveLength` counts an object's own keys, so on an object with a
  `length` the verdict is this library's own, and the reads that follow it differ from Vitest's.
- `tests/built-ins/Goccia/expect/vitestReads.js` and the title checks in `scripts/test-cli.ts` pin the reads and the
  titles.
