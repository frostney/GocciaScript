# A timer's timeout past 2^31 - 1 is 1 ms, as in Node and Vitest, not HTML's wrapped long

**Date:** 2026-12-27
**Area:** `runtime`, `timers`, `testing`
**Related:** [#3645](https://github.com/frostney/GocciaScript/issues/3645),
[#3628](https://github.com/frostney/GocciaScript/issues/3628),
[ADR 0113](0113-deterministic-virtual-timer-queue.md), [Built-ins](../built-ins.md),
[Fake Timers](../testing-api.md#fake-timers)

## Context

HTML declares the timeout of `setTimeout` and `setInterval` as `optional long timeout = 0`. Web IDL converts a `long`
without `[EnforceRange]` or `[Clamp]` by taking the integer part modulo 2^32 and subtracting 2^32 at or above 2^31
(ConvertToInt), and HTML's timer initialization steps then make a negative timeout 0. Under the standard, `2 ** 31`
runs at once (0 ms), `2 ** 32 + 5` after 5 ms and `Infinity` at once.

The runtimes a GocciaScript program is most often compared with do something else, observed with the probe in #3645
and with probes of `Infinity` and of an interval:

| Runtime | A timeout past 2^31 - 1 | `Infinity` | An interval past 2^31 - 1 |
|---|---|---|---|
| Node 26.13.0, Bun 1.4.2 | 1 ms, with a `TimeoutOverflowWarning` | 1 ms | repeats every 1 ms |
| `@sinonjs/fake-timers` 15.5.0 (Vitest's fake timers) | 1 ms (`delay > maxTimeout ? 1 : delay`) | 0 ms (a delay that is not finite is 0) | repeats every 1 ms |
| HTML | wrapped modulo 2^32, then 0 when negative | 0 ms | the wrapped timeout |

GocciaScript's timer queue is virtual ([ADR 0113](0113-deterministic-virtual-timer-queue.md)): a timer's due time on its
clock, not elapsed time, decides the order in which timers fire, so the two rules order the same timers differently. One queue serves real and fake
timers, and the testing API promises Vitest's fake-timer semantics.

## Decision

**A timeout past 2^31 - 1 is 1 ms, for real and fake timers alike.** `delayOf` in `source/engine/prelude/timers.js`
makes a negative or `NaN` timeout 0, one past 2^31 - 1 (`Infinity` included) 1 ms, and truncates the rest.
`setInterval` repeats at the delay that gives: under fake timers an interval past the range repeats every millisecond,
and under real timers HTML's 4 ms minimum for nested timers still applies, from its seventh tick on when it
was started outside a timer, as for any short interval ([ADR 0259](0259-idle-drains-run-intervals-while-another-timer-is-pending.md)). For a finite timeout past the
range this is the rule of Node, Bun and Vitest's fake timers; for `Infinity`, that of Node and Bun. It is a stated
departure from HTML.

The other rules were weighed:

- **HTML's `long` for both.** Matches the standard, but a suite that passes under Vitest would see its timers in
  another order under `GocciaTestRunner`, against the testing API's parity with Vitest's fake timers.
- **HTML's `long` for real timers, 1 ms for fake ones.** Keeps that parity, but gives one queue two rules: the same
  program would order its timers differently once `vi.useFakeTimers()` runs.

## Consequences

- `2 ** 31` and `2 ** 32 + 5` both run after 1 ms, where HTML gives 0 ms and 5 ms. No warning is printed, as
  GocciaScript has no process warnings for Node's `TimeoutOverflowWarning`.
- An infinite timeout runs after 1 ms, as in Node and Bun. Vitest's fake clock runs it at once, because it makes a
  delay that is not finite 0 before it applies the 1 ms rule; the testing API lists this difference.
- A host timer is not affected: `AbortSignal.timeout`'s timeout is an `unsigned long long`, which the queue caps only at
  its clock's range (#3628).
- `tests/built-ins/Timers/argument-conversion.js` pins the rule for real and fake timers, `Infinity` included.
