# The searches of one pattern share the matcher's countdown to its next look

**Date:** 2026-12-24
**Area:** `engine`, `limits`
**Refines:** [ADR 0317](0317-regexp-searches-look-at-the-run-limits.md), in which each search starts a countdown of its
own and a `split` looks sooner by one position per 64 groups. The rest of ADR 0317 stands.
**Related:** [ADR 0324](0324-the-deadlines-timer-thread-is-joined.md),
[#3408](https://github.com/frostney/GocciaScript/issues/3408)

## Context

The regular expression matcher looks at the run's deadline every 65,536 of its steps. ADR 0317 started the count again
at each search, and had the loops of `match`, `replace` and `split` look every 1,024 matches. Such a loop could so go
through 1,024 searches of just under 65,536 steps each without a look. On an Apple silicon desktop a `match` of 2,000
parts of 20,000 characters ended up to 43 ms past its `--timeout`, and a hosted Intel Mac runner is about ten times
slower.

A `split` by a pattern of 1,500 groups looked once per 43 parts. That is 64,500 strings pushed, and 8 to 12 ms on the
hosted runner.

## Decision

- **The countdown goes on from one search of a pattern to its next.** The matcher keeps the steps left when a search
  ends, whether it matched or found nothing. A look only reads whether the run was interrupted. It charges
  nothing, so a search still costs one instruction.
- **A search at a single position counts its clearing of the capture slots**, a step per four slots, as each attempt of
  a scanning search did already.
- **A `split` looks sooner by one position per 8 groups** instead of 64: its strings cost more than the matcher's steps.

## Consequences

- The `match` above, and a `replace` and a `split` like it, end within 5 ms of their limit on the same desktop.
- `scripts/engine/host-run-abort-test.pas` counts the searches that go through once the interrupt is set. It measures no
  time, so a slow machine cannot fail it.
- Short searches cost the same within the spread of the runs: 300,000 `test` calls take 26 to 29 ms before and after.
- A garbage collection still does not stop for a deadline. A `split` into millions of strings grows its array in steps,
  and the collection a step can start reads the whole array: up to 55 ms late at 13.5 million strings on the desktop.
