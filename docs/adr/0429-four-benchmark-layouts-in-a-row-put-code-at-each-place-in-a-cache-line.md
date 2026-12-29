# Four benchmark layouts in a row put code at each place in a cache line

**Date:** 2026-12-29
**Area:** `ci`, `tooling`, `benchmarking`
**Issue:** [#3937](https://github.com/frostney/GocciaScript/issues/3937)
**Related:** refines [ADR 0243](0243-pr-benchmark-runs-measure-other-code-layouts.md) and [ADR 0397](0397-each-pr-benchmark-run-starts-its-stack-at-another-place.md)

## Context

ADR 0243 runs each build over five code layouts, so that a benchmark's range
covers how far the place of its code moves it. A seed picks the procedure from
which the code moves by its name alone, and the distance is whatever is left to
the next 4,096-byte boundary: 0 to 4,080 bytes, in steps of 16.

A loop's speed also depends on where it starts in a 64-byte cache line. FPC
aligns a procedure to 16 bytes, so it has one of four places there. The seeds 1
to 4 moved the code by 2,240, 3,840, 3,328 and 1,216 bytes, all multiples of
64. All five runs of a build then measured the hot code at one place, and a
change that moves it to another place got marks. Running the job again gave
part of them again, since the layouts are the same.

The pull request #3870 changed only module resolution. It moved the interpreter
by 32 bytes and the number built-ins by 48 within their lines, and got 43 marks
of a slowdown, up to 15.1% for "toString radix 7 past 2^53". A second run of the
same binaries marked 12, nine of them again. That row executes the same number
of instructions in both builds, within 0.01%. Linked so that both builds have it
at the same place, it runs within −1.2% to +0.6% of `main` on four hosted
runners. The place alone moves it by 8.1% to 16.7% (GitHub Actions run
52612025853).

## Decision

**A layout moves the code by a given distance within the cache line.** The
first seed's layout moves it by 16 bytes past a multiple of 64, the second's by
32, the third's by 48, the fourth's by 0, and so on in turn. `scripts/layout/ld.bfd`
takes the first procedure in the seed's order that moves the code by that
distance. It works the distance out from the procedure's address in the
program, which it reads from the linker's map, so it links each layout once and
one more time for the map. The program as built and its four layouts then
have the interpreter at all four places, whichever one it has in the program.
Seeds, layouts and runs stay as many as they were.

**Considered:**

- *Linking with one procedure after another until the distance fits.* The
  objects have three times the procedures that the program keeps, and one that
  the linker drops moves nothing. The benchmark runner took up to 51 links for
  a seed, and any limit on them fails a build now and then.
- *Other seeds.* Seeds that reach four places in today's program reach others
  once a change moves the procedures they pick.
- *Aligning procedures to 64 bytes.* It would change the program that ships,
  and it fixes where a procedure starts, not where its loops do: a change
  inside a procedure still moves those.
- *Eight or more layouts.* They reach the four places more often, not always,
  and each one adds a run to every file.
- *Giving both builds' hot code the same place.* Which code is hot depends on
  the benchmark, and a change moves its parts by different distances.

## Measurements

The benchmark job's comparison with `main` at `653f35add`, over the layouts as
they were and as they are now, one after the other on each of four hosted
runners (GitHub Actions run 52618602938). "Only moved" is #3870; "more work" is
`main` with ADR 0243's 64 steps more in `repeat` and `trim`. Marks are of 471
benchmarks.

| Runner | Only moved, before | Only moved, now | More work, now |
| --- | ---: | ---: | --- |
| AMD EPYC 9V45 | 1 | 1: `ErrorEvent with every member` +3.9% | 2: `string repeat` −58.6%, `trim operations` −81.6% |
| AMD EPYC 7763 | 7 | 0 | 2: −61.4%, −78.6% |
| Intel Xeon 6975P-C | 50 | 1: `fragment with children` −1.0% | 2: −34.2%, −55.1% |
| Intel Xeon 8370C | 11 | 0 | 2: −58.8%, −66.3% |

"toString radix 7 past 2^53" was marked on two of the four before, at −2.5% and
−14.5%, and on none now. The loops over `Array(100).keys()` in `float16array.js`
and `typed-arrays.js`, the other rows #3937 names, had six marks before, all on
the 6975P-C (−2.5% to −9.5%), and none now. The median floor grew by 0.3 to 1.7 percentage points,
the most on the 6975P-C, from ±3.0% to ±4.7%. A comparison took as long as
before, about 16 minutes.

The link maps of the benchmark runner and its four layouts give the procedures
that have all four places, as shares of the code's bytes. The four layouts move
the code by 2,256, 160, 816 and 1,856 bytes.

| Code | Share | Places |
| --- | ---: | --- |
| The interpreter, the JIT and what is linked behind them | 85.9% | all four, in every build |
| Before them, behind enough of the procedures the seeds took | 4.5% | all four, in this build |
| The rest before them | 9.6% | one to three |

## Consequences

- A benchmark that depends on its place in the line has that whole effect in
  both builds' ranges, so a change of its place makes no mark. Its floor is as
  wide as the effect: a real change of less than that reads `~`.
- Five runs over four places measure the program's own place twice, as built and
  in the fourth layout. The median leans to it, so the two builds' medians can
  still differ: `Float32Array read` reads `~ −7.7% (±13.3%)` for #3870 on the
  6975P-C.
- Code linked before the interpreter moves in fewer layouts than the
  interpreter does, as ADR 0397 says, so most of it does not have all four places. It is
  14.1% of the code: the run-time library and the command-line units.
- What lies within a procedure moves with it. A change inside a procedure still
  moves the loops behind it, and the layouts cover that too, since they move
  the procedure to each place.
- The two builds' layouts of one seed can move the code from different
  procedures, as the distance decides too. The comparison reads each build's
  five runs together and pairs none of them.
- A place in a 32-byte or 64-byte line is covered. What depends on the address
  modulo a page, or on the distance between two procedures, is sampled as
  before.
