# The Performance page compares on one CPU at a time and sends one view

**Date:** 2026-12-24
**Area:** `website`, `performance`
**Supersedes in part:** [ADR 0091](0091-unified-performance-barometer.md) (the page makes no claim, the last complete result is labelled stale, and a new Node.js version breaks a line), [ADR 0226](0226-the-barometer-measures-goccia-with-its-jit-and-as-the-interpreter.md) and [ADR 0234](0234-the-barometer-also-measures-jsc-with-its-jit.md) (a line for each engine)
**Related:** refines [ADR 0254](0254-barometer-records-runner-hardware-and-compares-within-cpu-classes.md)

## Context

`/performance` sent every retained run to the browser: about 1,000 runs at
2 KB each, once as data and once as drawn points and hidden tables. The page
was 2.6 MB of HTML and grew with every push to main. More than half of each run
was `compatibilityKey`, a value that is only ever compared. The cached entry
behind it was close to 2 MB, above which Next.js caches nothing.

Its first figure was the latest run, whichever CPU that ran on. Two runs of the
same build on two hosted CPUs differ by up to a quarter (ADR 0254), so the
figure moved with the runner. The chart drew six engines at once, and reading
one needed the pointer.

## Decision

- **Every figure is for one CPU.** The page shows, for each recorded CPU, the
  median of the complete runs from the latest complete run's UTC day and the
  three days before it. Runs measured in another way than that CPU's newest run
  (another `compatibilityKey`) are left out of its median. A run without one
  recorded CPU is in no median and no trend. The figures for each workload are
  the latest run's, whatever its CPU.
- **The trend is GocciaScript's**, with its JIT and as the interpreter, on one
  CPU. The other engines are shown beside it as medians, not as lines.
  `compatibilityKey` therefore no longer covers the Node.js and JavaScriptCore
  versions, which do not move GocciaScript's time over QuickJS's. The median of
  another engine covers only the runs with that engine's newest version.
- **The page says what the results say.** Its heading is "Faster than QuickJS on
  every CPU we measure" only while that holds for every CPU, in both suites,
  with the JIT and without it, as printed. This replaces ADR 0091's rule that
  the page makes no such claim.
- **The page names the days its figures cover**, and says when a newer run is
  not complete. This replaces ADR 0091's stale label.
- **The server works out the view and sends one.** A compact view is cached on
  its own. The suite and the CPU are in the address (`?suite=`, `?cpu=`), and the
  HTML holds that choice only. A CPU's name in the address
  comes from that CPU alone, so a link keeps its meaning when another CPU turns
  up. Charts are drawn on the server. The tables of all figures are drawn when a
  visitor opens them.
- **Every run stays public** as JSON at `/api/performance/dashboard`, older runs
  without a recorded CPU included. `compatibilityKey` is a digest there.

## Consequences

- The page's size no longer grows with the history, only with the number of CPUs
  and with the runs of the CPU on show.
- The JSON still grows by about 1 KB a run. Above 2 MB Next.js stops caching it,
  and each request that misses the CDN then reads the stores.
- A hosted CPU that no run used in the last four days is not on the page until
  a run uses it again.
- A median right after a change of workloads or protocol rests on few runs. The
  table gives the number.
- History from before the end of 3 December 2026, which has no recorded CPU, is
  no longer drawn.
