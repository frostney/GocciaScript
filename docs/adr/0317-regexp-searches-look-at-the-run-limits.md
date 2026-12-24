# Regular expression searches look at the run's limits, and their loops charge one step per match

**Date:** 2026-12-24
**Area:** `engine`, `limits`
**Refines:** [ADR 0314](0314-the-deadlines-timer-wakes-on-time-and-its-fire-ends-the-runs-waits.md)'s consequence
that "the regular expression calls that look at no limit" are left as they were; ADR 0314's decisions stand.
**Related:** [ADR 0314](0314-the-deadlines-timer-wakes-on-time-and-its-fire-ends-the-runs-waits.md),
[ADR 0197](0197-engines-share-an-instruction-budget-through-reserves.md),
[ADR 0207](0207-a-runs-limits-live-in-the-engine.md)
**Issue:** [#3336](https://github.com/frostney/GocciaScript/issues/3336)

## Context

A stop comes at the next look at the limits (ADR 0314). The engine's regular expression matcher looked every 65,536
steps, but counted them per start position. A search whose every attempt took fewer steps never looked:
`/(?:a|x)*b/.test(("a".repeat(20000) + "c").repeat(40))` ran 18 s under `--timeout=100`. The native loops over a
search's matches (a global `match`, `replace`, `replaceAll` and `split`) looked at no limit either, and an instruction
budget charged them nothing but their call. A stop that came that late still ended the run past every handler, so
nothing but the delay was wrong.

## Decision

- **One countdown for a search.** The matcher's countdown to its next look goes on across the start positions it tries
  and the lookarounds it runs, a lookaround inside a lookaround too; each search starts one of its own. A back
  reference, one step however long its group, brings the next look three steps closer per code unit it compares, and
  each write of all the capture slots a step closer per four slots (an attempt's clearing, a choice point's save and
  restore, a lookaround's copy in and out), so a pattern of thousands of groups looks as often as one of a few. A look
  sees the deadline and the host's abort (`InterruptPending`), as before.
- **The step limit keeps its meaning.** It still counts per start position, so `Maximum regular expression step count
  exceeded` comes for the same patterns and inputs.
- **The loops over matches look every 1,024 matches**, behind a countdown, and so do the loops that build a
  replacement's result, sooner the longer the template. A `split`, which pushes all of a pattern's groups for each part,
  looks sooner by one position per 64 groups. Between two looks a loop goes through at most 1,024 searches, each below
  one look of the matcher: about 0.2 s on a desktop Mac.
- **A match costs one step of an instruction limit; the matcher's steps cost nothing.** `docs/core-patterns.md` has a
  native loop poll once per step of the loop the script asked for, as a `split` with a string charges each part. A
  search is one call, as an `indexOf` is: the matcher's steps are its own way of doing that call, and charging them
  would make a budget change with each change to the matcher. The units a loop owes below one look are charged when it
  ends. The charge is native code, the same with the JIT on and off.

## Consequences

- Each search and each loop of the issue's tables stops within a few milliseconds of its `--timeout` on an idle machine,
  past its `try`, `catch` and `finally`. A test's `--test-timeout`, a file's `--timeout` and a host's abort stop a
  search too, and the next test, file or engine on the thread matches again. `scripts/test-cli-apps.ts` and
  `scripts/engine/host-run-abort-test.pas` check this.
- The skip to the next start position that can match still reads without a look. It reads the input once at most, about
  40 ms per 50 million code units on a desktop Mac, so a search of the longest string (536,870,888 code units) can stop
  about 0.4 s late there. A test could not show a look in it: building the string costs more per code unit than the
  skip.
- Under `--max-instructions` alone a single long search still runs to its end; the deadline stops it.
- A spent shared budget (ADR 0197) is seen at the loops' looks, not inside one search.
- The looks cost nothing measurable. Production builds of `main` and this change, run in alternating order on a busy
  desktop Mac, gave the same times within the spread of each build's own runs, on short searches in a hot loop (a `test`
  on ten characters, a `replace` of one match), on long scans and loops of a million matches, and on the 32 benchmarks
  of `benchmarks/regexp.js` and `benchmarks/strings.js`. A search with a lookbehind at every position took 1.02 times as
  long, the median of 32 paired runs, whose middle half lay between 0.98 and 1.09.
