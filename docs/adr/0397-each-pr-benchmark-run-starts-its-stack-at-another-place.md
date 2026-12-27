# Each PR benchmark run starts its stack at another place, and every code layout moves the interpreter

**Date:** 2026-12-27
**Area:** `ci`, `tooling`, `benchmarking`
**Issue:** [#3723](https://github.com/frostney/GocciaScript/issues/3723)
**Related:** refines [ADR 0243](0243-pr-benchmark-runs-measure-other-code-layouts.md); [ADR 0240](0240-pr-micro-benchmarks-run-one-file-at-a-time-interleaved-with-a-measured.md)

## Context

ADR 0243 runs each build over five code layouts, so that a benchmark's range
covers how far the place of its code moves it. Two things stayed the same in
those runs and could still make a mark.

**The stack.** A benchmark file runs on a thread of its own. glibc puts the
thread's variables at the top of the thread's stack, so their total size
decides where in a 4,096-byte page the stack starts. All five runs of a build
start it at the same place, and a change that adds a few bytes of thread
variables starts it at another. #3706 added 24 bytes and changed no instruction
of the interpreter's loop. In two of its three PR runs every run of "function
returning function" (−22.4% and −17.4%) and of the module reads (−6% to −10%)
was slower than every run of `main`.

**The interpreter.** A seed picks one procedure of all and moves it and the
code behind it. Most of the benchmark runner's code is linked behind the
interpreter and the JIT, so most seeds left those two where they were: three
or four of the five runs of each build measured one place of the code nearly
every benchmark runs.

## Decision

**Each repetition starts the benchmark thread's stack at another place.**
`scripts/benchmark-ab.js` sets `glibc.rtld.optional_static_tls` through
`GLIBC_TUNABLES`, the space glibc keeps free between a thread's variables and
its stack. The first repetition leaves it as it is, and each later one adds 832
bytes, a whole number of cache lines, which puts five repetitions at five
places at least 768 bytes apart in the page. Repetition *r* of both builds adds
the same. The engine, the binaries and the number of runs stay as they are.

**Every layout moves the interpreter and the JIT.** For a program that has
`Goccia.VM`, `scripts/layout/ld.bfd` lets a seed pick among the procedures up to
that unit's first. Other programs keep the whole choice.

**Considered:**

- *Starting the engine's stack at a fixed place in the page.* It costs every
  thread up to 4 KiB of stack and an entry step, and what collides with the
  stack (heap, global and thread variables) still moves with each change.
- *Padding the thread variables to a round size.* It holds until the padding is
  used up, and the variables still move within the block.
- *More repetitions.* They would all start at the same place.

## Measurements

Probe branch on `ubuntu-latest`, never merged. The numbers are percentages of
each binary's median over 64 stack places, 64 bytes apart, on an AMD EPYC 9V74
(GitHub Actions run 52156800481).

| Build | "function returning function", slowest place | At its own place | Read of a JSON import, at its own place |
| --- | ---: | ---: | ---: |
| `main` | 95 | 95 | 106 |
| `main` and 16 unused bytes of thread variables | 83 | 94 | 105 |
| `main` and 24 unused bytes | 88 | 100 | 97 |
| `main` and 40 unused bytes | 85 | 99 | 100 |
| `main` and #3706's thread variables, unused | 96 | 100 | 100 |
| #3706 | 77 | 77 | 100 |

- With only its stack moved by 64 bytes, #3706 ran "function returning
  function" within −3.4% to +1.9% of `main` on three EPYC 7763 and one 9V74,
  against −12.6% to −18.2% at its own place (run 52151441841). On the two EPYC
  9V45 and two Intel runners it was within −3.2% to +2.0% at its own place.
- With only its stack moved by 64 bytes, `main` lost 6% to 11% of its single
  module reads on the 9V74 in that run: it starts at one of the few fast places.
- Moving all code by 16, 32, 48 or 64 bytes left "function returning function"
  as slow on those four runners, and the two builds' instructions for the
  interpreter's loop are the same. The module reads moved by up to 7% on the
  9V74, less than their spread of 8% to 11% in that run.
- On one Intel runner, a Xeon 6973P-C, both builds had slow places, at 86% to 90%
  of the median, around 2,432 to 2,624 bytes. #3706 had four more, at 82% to 89%,
  between 960 and 1,344 bytes, where `main` was at 94% or above. The 6975P-C was
  flat.

The comparison as it was and as it is now, each over the same two builds
(`main` and #3706) and the same 53 benchmarks in `modules.js`, `closures.js`,
`arraybuffer.js` and `strings.js`, one after the other on each of eight runners
(run 52162024243):

| Runner | Marks before | Marks now |
| --- | --- | --- |
| AMD EPYC 9V74 | 8 slower, 1 faster | none |
| AMD EPYC 9V74 | 7 slower | none |
| AMD EPYC 7763 | 1 slower | none |
| AMD EPYC 9V45 | none | none |
| Intel Xeon 8370C | 1 slower | 1 faster |
| Intel Xeon 6975P-C | none | 2 faster |
| Intel Xeon 8573C, two runners | none | none |

"function returning function" was among the slower ones on all three of the
first runners, at −12.4% to −16.2%. The three marks left are "create
ArrayBuffer(0)" and "create ArrayBuffer(64)", at +3.4% to +6.4%, so a
difference of that size still makes a mark.

## Consequences

- One bad or lucky stack place touches one of a build's five runs. That widens
  the benchmark's range and barely moves its median, so it makes no mark. A
  place that repeats every few hundred bytes would still touch several.
- A benchmark with such a place has a wide floor: that of "function returning
  function" was ±19.5% to ±32.2% on the 9V74, 7763 and 9V45 runners above, and a
  real change of up to that size in it reads as noise there. Before, it was
  narrower (already ±18.1% on the 9V45), and the mark could be false.
- Which two addresses collide at a bad place is not known. The samples of a
  slow run show the wait in the return path of compiled functions.
- The places are glibc's. On another system the variable does nothing, and the
  repetitions share one place, as before.
- Code linked before the interpreter moves in fewer layouts than the
  interpreter does. That is the run-time library and the units the engine is
  built on.
