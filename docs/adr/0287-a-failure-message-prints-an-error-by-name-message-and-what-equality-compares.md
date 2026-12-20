# A failure message prints an error as its name and message, then what the equality compares

**Date:** 2026-12-20
**Area:** `testing`
**Related:** [#2982](https://github.com/frostney/GocciaScript/issues/2982),
[Testing API: Errors in failure messages](../testing-api.md#errors-in-failure-messages),
[ADR 0096](0096-host-injected-snapshot-testing.md)

## Context

The testing library (`prelude/testing.js`) prints the values of a failed assertion with the display form of
`prelude/console.js`, which listed a value's own enumerable properties and nothing else. An error keeps its `name` on
its prototype and its `message` off its enumerable keys, so every error printed as `{}`:
`expect(new Error("boom")).toBe(1)` said `Expected {} to be 1`, and two different errors read
`Expected {} to strictly equal {}` ([#2982](https://github.com/frostney/GocciaScript/issues/2982)). `console.log`
printed the same errors by name, message and stack.

Printing an error by its name and message is the fix. It leaves choices that tests and stored snapshots come to
depend on: what else of an error a message shows, what a message does with a part it cannot read, and where else the
same text appears.

Two facts bear on them. The library prints one line for a failed assertion and no diff below it; Vitest 4.1.10, the
release the differential check pins, prints `expected Error: boom to be 1` and leaves an error's `cause` to the diff
under that line. And the library's deep equality compares more of an error than its name and message: which own
enumerable keys it has and their values, `cause` where the expected error has one, and `errors` of two
`AggregateError`s ([Testing API: deep equality](../testing-api.md#deep-equality)).

## Decision

- **Name and message, without a stack.** An error prints as its name, then a colon, a space and its message when it
  has one, as Vitest joins them, at the top level and inside any container. A `name` that is not a string reads
  `Error` and a `message` that is not a string is taken as empty; either is then listed in the braces as the value
  it is, since the equality compares it as one.
- **Then, in braces, what else the equality compares.** The own enumerable properties, never `stack`, then an own
  `cause` and `errors` that are not enumerable, as `[cause]` and `[errors]`, the labels `console.log` gives them.
  `cause` is listed because no diff follows the line: two errors that differ only in `cause` would print alike.
- **A string name or message that is an own enumerable property stays in the heading alone.** A constructor that
  sets `this.name` makes one, which is how most error classes get their name, and listing it would name such an
  error twice in every report: `ValidationFailure: boom { name: 'ValidationFailure' }`. Node's `util.inspect` and
  Vitest leave it out as well.
- **A failed `toEqual` or `toStrictEqual` whose two sides print alike lists it.** Because the equality compares
  which own enumerable keys an error has, `e.name = "Error"` makes an error unequal to one that inherits the same
  name. The library prints both sides, and when the two texts are the same and one of them holds an error with such
  a property, it prints them again with those properties listed (`displayFull`):
  `Expected Error: boom { name: 'Error' } to equal Error: boom`. An error inside a part that was left out because
  it cannot be printed is not in the text and does not count. The second printing reads the values again, so when
  it raises, as a getter that throws on its second read makes it, the first texts stand. A negated matcher fails
  on two equal values, which print alike by nature, so it prints once.
- **Each printing has its own policy.** A getter read while a message is built can run an assertion that prints a
  message of its own. Whether own names are listed belongs to one printing (`SHOWING` in `prelude/console.js`) and
  is put back when a printing inside it ends, in either direction.
- **Printing an error raises nothing.** A property whose getter throws, or whose value cannot be printed (a revoked
  proxy), is left out, and the test fails with the assertion's message. A Vitest run fails such a test with the
  error raised while the value was read or printed, and the report no longer names the assertion that failed.
- **A report that names a thrown value uses the same text:** `toThrow`'s `but it threw: …` and its expected
  instance, `toBeInstanceOf`'s subject, the rejection and uncaught-exception lines, a hook's failure, and the `%s`,
  `%o`, `%O` and `$name` placeholders of a `test.each` title. A thrown object that is not an error reads as
  `Name: message` when it carries both as strings, as before; when reading them throws it now reads as the object
  itself, for the same reason an error's unreadable part is left out.
- **Beyond the inspection depth an error keeps its name and message** and drops the braces, where an object prints
  `[Object]`: the name and message are what identify it, and they do not nest.

Not chosen:

- **Listing an own enumerable name or message always.** One rule would show every difference the equality sees. It
  repeats the name of every error whose class sets it in its constructor, in rejection and `toThrow` reports too.
- **Never listing one.** That is what Vitest and Node print. A message for two errors that differ only there would
  name no difference, where the keys-only text before this decision did (`Expected { name: 'Error' } to equal {}`).
- **Raising what a getter threw.** It replaces the failed assertion with an error from building its message.

## Consequences

- Every matcher's message names the errors in it. `scripts/test-cli.ts` has one failing test for each message and
  compares the whole text.
- `expect("{}").toContain(new Error("boom"))` passed, because the printed form of the expected value was `{}`. It
  fails now, and `expect("failed with Error: boom").toContain(new Error("boom"))` passes.
- A `test.each` title that prints an error argument reads `row Error: boom` where it read `row {}`. An external
  snapshot is stored under its test's title ([ADR 0096](0096-host-injected-snapshot-testing.md)), so a stored
  `row {} 1` no longer belongs to a test: a local run writes `row Error: boom 1` beside it, a run in CI fails with
  the snapshot missing and the old entry obsolete, and `--update-snapshots` writes the new entry and removes the
  old one. `scripts/test-cli.ts` runs the last two, the run in CI and the update, from a snapshot file written
  under the old title.
- Two errors that differ only in kind, or under `toStrictEqual` only in constructor, still print alike: a message
  names no value's class.
- Only an error's own parts are guarded. A plain object is still printed by reading its properties, so a getter that
  throws there fails the test with what it threw.
- `console.log`, `console.dir` and the REPL print errors as before; only the testing library uses the display form.
