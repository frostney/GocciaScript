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

- **A search remembers the groups it passed whole.** A search pairs each closing bracket with the last opening one
  still open, whatever their kinds, and counts the parentheses, brackets and braces it has open by kind. Each bracket
  group, by its opener's place, keeps where the bracket that ends it is and that bracket's type, the type of its last
  inner token, its kind, what the tokens between add to each count and the least each count reaches there; for a
  group whose brackets pair up both are nothing. Each template literal with substitutions keeps where its tail is. A
  group or template the search read to the end of the source, or to a token that does not scan, keeps that end. A
  later search that meets the same opener with the same kind steps to the bracket that ends the group, or to the end,
  when no test that ends that search can hold in between: the search for a head's own `;` stops inside a group only
  at a closing bracket with none of its kind open, which the least counts rule out, and the B.3.5 search stops only
  outside every bracket. It steps by the token record when that bracket is lexed, or by moving the lexer to its offset
  when it is not, and takes the group's change to its counts. Only the groups open where a search stops at a closing
  bracket with none of its kind open are kept by no search; the next search reads them.
- **Only what reads the same is stepped over.** Of the tokens a search finds lexed, only a `/`, a `/=` or a regular
  expression can read otherwise under another goal. A group keeps which of these were lexed in it before its search
  began, each by a serial the token list gives it when it is added and never gives again. A later search steps over the
  group only when it finds exactly those lexed in it, and so the same tokens before the last of them, and lexes the
  rest as the first search did. The searches of the heads around a failing one all find the tokens the parse lexed
  before it failed, which no search removes, so a group holding a division or a regular expression is stepped over
  too. A search at a deeper nesting depth than the one that kept a group searches it again, so the nesting limit is
  met where it was.
- **The error is the one it was.** A search still only picks which of two errors a head that is a `SyntaxError` gets.
  The message, line and column of each error, and whether warning recovery skips a loop, stay what they were.
- **ADR 0365's rule on a declaration named `let` covers the first binding of a `let` or `const` declaration, and of
  a `var` one in strict code.** In non-strict code `for (var let = 0; ; )` is a valid head: it runs with the loop's
  option, is skipped under warning recovery and is that loop's `SyntaxError` at `for` otherwise. A later binding named
  `let`, as in `for (let a = 1, let = 0; ; )`, is `Expected variable name in for-init` with the loop's option or
  warning recovery, and the loop's `SyntaxError` at `for` otherwise. `for (using let = null; ; )` is no declaration:
  `using` is the target.

## Consequences

- An error deep in a nest of heads is reported in time that grows with the source, with the loop options and under
  warning recovery, also where its groups hold a `/` on both sides of the error, where the nest or a template in each
  of its levels is never closed, and where the error is followed by a closing bracket with none of its kind open, a
  pair of brackets of two kinds, a token that does not scan or a string that is never closed. So is a `for...in` loop
  that is off deep in a nest of `var x = init in obj` heads, with no loop option.
  `scripts/test-cli-parser.ts` compares one parse of 200 levels with eight of 25 for each shape, and checks the error
  and its place.
- The lexer is moved past a remembered group only inside a search, and is put back when the search ends, as it was for
  a search that lexed a `/`.
- A group a search stepped over by its offsets, or one around it, is not recorded in the token list's own record of
  groups, which says what a scan read token by token; nor is one around a template it stepped over, as for a template
  it read.
