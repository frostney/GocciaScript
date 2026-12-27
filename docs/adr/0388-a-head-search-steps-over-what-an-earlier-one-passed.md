# A head search steps over what an earlier one passed

**Date:** 2026-12-27
**Area:** `parser`
**Refines:** [ADR 0365](0365-a-for-head-is-read-once-by-the-parse.md). Its decision that a head the parse refuses is
searched once for a `;` of its own, and a `var x = init in obj` head for its `in`, stands. This ADR makes the searches
of the heads around a failing one cost no more than one search of the outermost, and states which declarations named
`let` its rule on such a declaration covers.
**Related:** [#3642](https://github.com/frostney/GocciaScript/issues/3642),
[Language — Traditional `for(init; test; update)` Loop](../language.md#traditional-forinit-test-update-loop)

## Context

When the parse of a `for` head fails, the error passes through the handler of every head around it. Each handler
searches its own head for a `;` at its own depth (`ForHeadHasOwnSemicolon`), or, for a head of ES2026 B.3.5 in
non-strict code, for the `in` after its initializer (`LooksLikeForInInitializerHead`). Each search reads every head
inside its own, so an error deep in a nest of heads took time that grew with the square of the nest's depth: with 200
levels, one parse took between 4 and 5.3 times as long as eight parses of 25 levels.

A search steps over a group of brackets or a template literal token by token, and decides from the token before a `/`
whether it divides. What it finds inside a group depends only on the group's kind and its tokens, so a group that an
inner search passed whole gives an outer search the same result.

## Decision

- **A search remembers the groups it passed whole.** Each bracket group, by its opener's place, keeps where its closer
  is, the type of its last inner token and its kind; each template literal with substitutions keeps where its tail is,
  and the nesting depth it was read at. A later search that meets the same opener with the same kind steps to the
  closer: by the token record when the closer is lexed, or by moving the lexer to the closer's offset when it is not.
- **Only what reads the same is stepped over.** A group or template that holds a `/`, a `/=` or a regular expression
  already lexed is searched again, since those are the tokens a search may read under another goal than the parse; every
  other token reads the same for each reader. A template read at a smaller nesting depth than the search is searched
  again, so the nesting limit is met where it was.
- **The error is the one it was.** A search still only picks which of two errors a head that is a `SyntaxError` gets.
  The message, line and column of each error, and whether warning recovery skips a loop, stay what they were.
- **ADR 0365's rule on a declaration named `let` covers `let` and `const`, and `var` in strict code.** In non-strict
  code `for (var let = 0; ; )` is a valid head: it runs with the loop's option, is skipped under warning recovery and is
  that loop's `SyntaxError` at `for` otherwise. `for (using let = null; ; )` is no declaration: `using` is the target.

## Consequences

- An error deep in a nest of heads is reported in time that grows with the source, with the loop options and under
  warning recovery. So is a `for...in` loop that is off deep in a nest of `var x = init in obj` heads, with no loop
  option. `scripts/test-cli-parser.ts`
  compares one parse of 200 levels with eight of 25 for each shape, and checks the error and its place.
- The lexer is moved past a remembered group only inside a search, and is put back when the search ends, as it was for
  a search that lexed a `/`.
- A group that holds a `/` the parse read before it failed is not stepped over by its offset. Its tokens stay in the
  list, and the search steps over it by the list's own record of the group, so a nest whose groups each start with a
  regular expression or a division is reported in time that grows with the source as well.
