# A script's object whose asymmetricMatch is a function is an asymmetric matcher

**Date:** 2026-12-26
**Area:** `testing`
**Refines:** [ADR 0334](0334-a-matcher-reads-what-vitests-message-reads.md), whose comparison reads the
`asymmetricMatch` property of each side and does not call a plain object's `asymmetricMatch` method, where Vitest calls
it. The comparison now calls it as Vitest does. A message's text still runs none of a value's code
([ADR 0331](0331-printing-a-value-runs-none-of-its-code.md)).
**Related:** [#3044](https://github.com/frostney/GocciaScript/issues/3044),
[Testing API: Deep equality](../testing-api.md#deep-equality)

## Context

Vitest 4.1.10's `equals` starts each comparison with `asymmetricMatch(a, b, customTesters)` from `@vitest/expect`: a
side is a matcher when `isAsymmetric` holds for it (`'asymmetricMatch' in it`, and the tag of its `asymmetricMatch` is
`[object Function]`). When exactly one side is a matcher, its method is called with the other side and the testers of
the comparison, and what it returns is the answer, unless it returns `undefined`; with a matcher on each side, or an
answer of `undefined`, the comparison goes on as for two objects. Its `toThrow` takes any expected object other than a
`RegExp` or an error whose `asymmetricMatch` is a function (`typeof`), and calls the method with the thrown value alone.

This library told a matcher by the brand of its own class, so an object a script wrote, or one from another library,
was compared as a plain object: `expect(5).toEqual({ asymmetricMatch: (v) => v === 5 })` failed, and
`expect({ asymmetricMatch: () => false }).not.toMatchObject(f)` for a function `f` passed for the wrong reason.

## Decision

- **Such an object is a matcher in every comparison.** `.toEqual()`, `.toStrictEqual()`, `.toMatchObject()` and a
  snapshot's property shape, the call and return matchers, `.toContainEqual()`, `.toHaveProperty()` with a value,
  `.toBe()`'s check for a deep equality, the matchers inside another value and an `expect.extend` matcher's
  `this.equals` take it as Vitest's `equals` does: on either side, at any depth, by the same check and with the same
  reads, its method looked up again and called with `this` the object.
- **The method is given the testers the library has.** `.toEqual()`, the call matchers and `.toStrictEqual()` pass
  `[iterableEquality]`, `.toMatchObject()` and a snapshot's property shape `[iterableEquality, subsetEquality]`, the
  matchers that compare without the iterable rule `[]`, and `this.equals` the testers it was given. These are the
  functions an `expect.extend` matcher gets in `this.utils`. Vitest passes its own tester functions:
  `.toStrictEqual()` adds `typeEquality`, `sparseArrayEquality` and `arrayBufferEquality`, which this library builds
  into its comparison and has no function for, and below an iterable or a shape's key it passes the inner forms of
  `iterableEquality` and `subsetEquality`.
- **A failure message prints it as the object it is.** The message's text calls neither its `toString` nor its
  `toAsymmetricMatcher`, so `expect(5).toEqual({ asymmetricMatch: () => false })` reads
  `Expected 5 to equal { asymmetricMatch: [Function asymmetricMatch] }`. Vitest's printing does the same for an object
  without its `$$typeof` brand, which pretty-format checks and this library does not ([ADR 0334](0334-a-matcher-reads-what-vitests-message-reads.md)).
- **A matcher of the library's own is still told by its brand.** Its answer comes from the library, not from the
  `asymmetricMatch` method a script reaches through its class, and two of them compare by kind and sample as before.
  Beside a script's matcher, where Vitest's `asymmetricMatch` answers nothing, the comparison goes on as Vitest's
  does for two objects, which differ: Vitest's matcher holds keys of its own (`sample`, `inverse`, `$$typeof`) that
  the script's object does not. Only `.toMatchObject()` with the library's matcher received and the script's
  expected takes the script's object as a shape of its own keys, which one without keys is of any value there.

Not chosen:

- **Calling `toString` or `toAsymmetricMatcher` for the message.** Vitest calls them only for an object with its
  `$$typeof` brand; calling them would run the script's code to make text, which ADR 0331 rules out.
- **Passing no testers.** A matcher that hands its testers on to another matcher would then compare without the
  iterable rule where Vitest's compares with it.

## Consequences

- A test that hands a comparison a matcher object of its own passes here as in Vitest, and one whose matcher refuses
  a value fails.
- An object that is no matcher costs no more. `.toEqual()` and `.toStrictEqual()` already read its
  `asymmetricMatch` property for Vitest's reads. `.toMatchObject()` now reads it on each side of every pair it
  compares, as Vitest's does, which alone made it about 3% slower on two arrays of 20,000 nested objects; two
  primitives now go straight to the comparison its walk ends in, and with that five calls take 7.4 s where they
  took 7.7 s before (alternating rounds), while `.toEqual()` and `.toStrictEqual()` on the same arrays stay within
  2%.
- A script's `asymmetricMatch` method runs once for each comparison that meets it, and once more under
  `.toMatchObject()`, whose message walk compares again on every call, as in Vitest. Under `.toMatchObject()` a
  received matcher that answers `undefined` for a value that is no object is asked again by the comparison the walk
  ends in, where Vitest asks it once.
- Its answer counts by whether it is truthy, also where a `Set` is searched for a member or a `Map` for a key and
  that entry's value, where Vitest's search for a partner takes only `true`: a matcher that answers with a match
  array passes there and fails in Vitest.
- `.not.toThrow()` given an error that is such a matcher passes when nothing is thrown, without asking it, as before
  this change; Vitest compares the error with `null`, so a matcher that answers truthy for `null` fails there.
