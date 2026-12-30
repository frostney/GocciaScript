# Under --virtual-timers the script's clocks go on with its timers, and an interval keeps the run going

**Date:** 2026-12-29
**Area:** `cli`, `runtime`, `engine`
**Refines:** [ADR 0113](0113-deterministic-virtual-timer-queue.md) and
[ADR 0259](0259-idle-drains-run-intervals-while-another-timer-is-pending.md), for an engine with `VirtualTimers`: which
clocks the virtual timers move, and when a run with intervals ends. Without it both stand as they are.
**Related:** [#3934](https://github.com/frostney/GocciaScript/issues/3934),
[ADR 0347](0347-a-run-fires-at-most-10-000-of-the-virtual-timers-started-since-its-first.md),
[ADR 0151](0151-deterministic-sandbox-runs-stamp-files-with-the-deterministic-clock.md),
[Virtual timers](../virtual-timers.md)

## Context

GocciaRunner had no timer globals, so a script that waits, such as a refund that waits three days for an approval, had
to bring a timer of its own. Johannes decided on 2026-12-29 ("Let's go for those") that an option gives it `setTimeout`
on the engine's virtual clock, where a wait takes no real time.

GocciaTestRunner and GocciaREPL have had those timers for longer, and two of their rules do not fit a program:

- **The clocks stand still.** After `await sleep(3 * day)` the timer had fired, and `Date.now()` read the same day. The
  script's own check, such as "was the refund approved within a week?", got the wrong answer. A test that needs the
  clock to move uses fake timers; a program has none.
- **An interval alone does not run.** A run ended once only intervals were left, so an interval that clears itself after
  three ticks never ticked, and a module that awaited it failed with "await: Promise did not settle".

## Decision

`--virtual-timers`, `"virtual-timers": true` in a config file, gives a script of GocciaRunner the four timer globals and
`goccia:timers`, in host and sandbox mode. It sets `TGocciaEngine.VirtualTimers`, which is off by default and which an
embedder can set too. With it:

- **A wait moves the script's clocks.** `Date`, `Temporal.Now`, `performance.now()`, event time stamps and `console.time`
  read the host's clock and, on top, what the timers waited. A script that waits three days finds the date three days
  on, and code that computes for a second finds that second as well. No clock reads less than was waited. A clock
  stops at the last instant that the engine's count of nanoseconds holds: `Date` and `Temporal.Now` in the year 2262.
- **The order of timers does not depend on the machine.** Timers are due on the virtual clock alone, so the time the
  script's own code takes never changes which one fires first. Delays that a script takes from `Math.random()` or from
  the clock repeat only with `--deterministic`.
- **An interval keeps the run going,** as in Node, until the script clears it. One that is never cleared ends the run
  with the timer limit's error (ADR 0347).
- **A nested sandbox run shares its caller's time.** It starts at its caller's clocks, and when it ends, what its timers
  waited has passed for its caller's clocks and timers, also where a host turned the option on for the nested run
  alone. An interval of a caller with the option that fell due several times meanwhile runs once, as it does after a
  stall in a host that paces its timers. A caller without it runs every turn, each at the cost of one timer of its limit.
- **The sandbox's files keep that time.** `TGocciaSandboxTimersClock` stamps them, so a file is as old as `Date` says.
- **It is an option of its own.** `--deterministic` does not turn it on: that option fixes what a script reads, and a
  script that looks for `setTimeout` to decide what it can do would take another path. With both, the clocks start at 0
  and read exactly what was waited.
- **It is no capability.** The timers give no access to anything outside the script, so it is not an `--allow-` option,
  and a nested run inherits it.

An in-flight `fetch` is still answered before any timer fires (ADR 0113). A `setTimeout` therefore does not cut a slow
request short; `AbortSignal.timeout` does, because its deadline is on the real clock too.

## Alternatives

- **Timers in real time.** A script that serves a socket needs them, and a host that runs the engine in steps has them
  ([ADR 0359](0359-pending-work-in-steps.md)). For GocciaRunner that is another option with other costs, a run that takes three
  days among them, and this one does not stand in its way: its name says which clock it means.
- **Clocks that show only what was waited.** `Date` would start at a fixed instant without `--deterministic`, and a
  script could not measure its own work.
- **The same rules for the test runner and the REPL.** Their suites and their documentation rely on the clocks standing
  still, and fake timers are how a test moves them.

## Consequences

- A script must not use the option to wait for something outside it, such as a server that starts or a process that
  writes a file: its loop runs through at once and ends at the timer limit. The option's help and the documentation
  say so.
- A simulation that starts more than 10,000 timers after its first one fired ends at the timer limit.
