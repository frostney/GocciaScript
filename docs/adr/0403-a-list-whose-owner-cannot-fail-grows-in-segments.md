# A list whose owner cannot fail grows in segments

**Date:** 2026-12-28
**Area:** `runtime`, `memory`
**Issues:** [#3715](https://github.com/frostney/GocciaScript/issues/3715), [#3712](https://github.com/frostney/GocciaScript/issues/3712)
**Related:** refines [ADR 0185](0185-g2-refuses-memory-at-the-next-safe-point.md) and [ADR 0202](0202-the-memory-limit-counts-keys-and-shapes-and-refuses-sized-allocations-first.md)

## Context

The engine keeps lists for a script whose length the script decides: the reactions of a pending promise, the promises
rejected with no handler, the `WeakRef` targets of a job, the requests an async generator has not come to. Each was an
array, which grows by copying its elements into twice the room. Near the memory limit the copy did not fit, and because
the allocation cannot fail (ADR 0185) it was made all the same: `then` on one pending promise passed an 18 MiB limit by
0.43 MB, `new WeakRef` a 28 MiB limit by 0.50 MB and `Promise.reject()` a 28 MiB limit by 0.74 MB.

ADR 0202 reserves such a growth first and throws when it does not fit. That works for an array a script grows. It does
not work for these lists: ECMA-262's PerformPromiseThen, RejectPromise and AddToKeptObjects have no way to fail, and
`await`, a settled promise and the engine's own preludes call them.

## Decision

**A list whose owner cannot fail is a chain of segments** (`Goccia.ValueChain`). A segment is a value array that is
never copied: the first has room for 4 values, each next one for twice as many as the one before, up to 507 (4,088
bytes with the header). A segment of that size starts in the smallest nursery a limit leaves, so one more value passes
the limit by no more than any small cell does, and the refusal reaches the script at the next back edge or call.

**A promise with one reaction holds that reaction itself**, without a chain, as before.

**A list whose operation can throw keeps ADR 0202's reservation**, made before anything changes. That now holds for
`Object.defineProperty` at an array's end, the arrays natives collect in, a long argument list and the arrays a typed
array is sorted through. A spread of an array reserves and makes the room for all its elements once and copies them in
runs, instead of growing for each.

**Considered for `then` and `await`:** keep the array, reserve its growth, and throw from `then` when it does not fit,
with the promise as it was. Measured with a prototype against the chain, both release builds on x86_64 Linux, on one
pending promise in a loop of `then` under `--max-memory` (`memory.gc.peakLiveBytes` for the peak, callgrind for the
instructions of one round):

| | Array, growth reserved | Chain |
|---|---|---|
| Reactions before the refusal, 16 MiB | 114,689 | 118,497 |
| 18 MiB | 131,072 | 130,980 |
| 24 MiB | 172,672 | 179,904 |
| 40 MiB | 295,938 | 302,684 |
| Peak over the limit | none | none |
| Instructions, promise with one reaction | 5,365 | 5,364 |
| Instructions, promise with four reactions | 14,719 at least | 14,044 |

The array saves nothing, and each of the seven callers of PerformPromiseThen would need a way to undo what it had
done. For a rejection with no handler and for a `WeakRef` target there is no caller to refuse to.

## Consequences

- The lists stay within the limit at 10 to 40 MiB, and the ones a refusal interrupts are whole: every reaction added
  before it runs.
- Taking the oldest value, which a rejection task and an async generator's queue did by moving all the others down, no
  longer depends on the list's length.
- Reaching a value by its index walks the segments before it. Only the list of imports that wait for a module's source
  is read that way, two values for each; with 100,000 of them the walk is at most about 400 segments.
- `Promise.reject(x).catch(f)` takes the promise off the list again, which costs about 9 % more instructions for that
  pair than an array did. Of many promises rejected together, the oldest and the newest leave the list without a
  search, so handling them in the order they were made, as `Promise.allSettled` does, no longer takes a time that grows
  with the square of their number; one from the middle is still searched for from the end.
- Property slots and shapes still grow without a reservation
  ([#3748](https://github.com/frostney/GocciaScript/issues/3748)), and jobs with a built-in as their handler do not
  look at a pending refusal ([#3747](https://github.com/frostney/GocciaScript/issues/3747)).
