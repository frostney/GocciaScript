# Code Placement

*For contributors judging whether a benchmark delta is work the code does, or where the linker put it or the thread's stack started.*

## Executive Summary

- **Placement moves benchmarks** — Where a binary's code sits changes its speed without changing its work, by up to 15% on PR micro-benchmarks for a change that only moves code ([#1917](https://github.com/frostney/GocciaScript/issues/1917))
- **Code layouts** — `scripts/layout/ld.bfd` links a program again with its code at other addresses and the same instructions; the PR comparison runs each build over five of them ([Benchmarks](benchmarks.md#pr-benchmark-comparison), [ADR 0243](adr/0243-pr-benchmark-runs-measure-other-code-layouts.md))
- **Shuffled layouts** — A row can stay slower in all five although the change adds no work; [`GOCCIA_LAYOUT_SHUFFLE`](#a-row-that-stays-slower-in-every-layout) links the objects in random orders, which settles it
- **Stack places** — Where a benchmark thread's stack starts changes its speed too, by more than 20%, and a few bytes of thread variables move it; each run of the PR comparison starts it at another place ([#3723](https://github.com/frostney/GocciaScript/issues/3723), [ADR 0397](adr/0397-each-pr-benchmark-run-starts-its-stack-at-another-place.md))
- **Hardware counters** — Where `perf` can count, the AWFY driver records instructions retired and cache misses per sample, which tell work from placement directly

## Why placement matters

The time of a Goccia binary depends on where its code sits in memory as well as
on what it executes ([#1917](https://github.com/frostney/GocciaScript/issues/1917)).
A change can move unrelated code and change its instruction-cache and
branch-predictor behaviour, and two byte-identical copies of one binary can run
a few percent apart depending on where the kernel puts the file's pages. A
time delta of a few percent from one binary per side does not show that the
change did more or less work. Adding a procedure that nothing calls near the
start of `Goccia.VM` marked 122 of 455 PR micro-benchmarks, by up to 15%,
when each build ran as one binary ([ADR 0243](adr/0243-pr-benchmark-runs-measure-other-code-layouts.md)).

## Code layouts

[`scripts/layout/ld.bfd`](../scripts/layout/ld.bfd) links a program again
with its code at other addresses, without compiling anything. FPC puts each
procedure in a section of its own; for each seed, the wrapper makes the section
of one linked procedure, the one whose name hashes lowest with the seed, ask for
a 4096-byte alignment, and keeps `.text` where it starts in the program as
linked, so the linker pads 0 to 4095 bytes in front of that procedure. Code
from there on moves and code before it stays, as when a change inserts code
at one place. Each object's instruction bytes are the same, relocated operands
such as call displacements take the new addresses, and the padding never
runs, so a layout does the same work as the program at other addresses. In a
program with the engine, the seeds pick among the procedures linked up to the
interpreter's first one, so every layout moves the interpreter and the JIT.

A loop's speed also depends on where it starts in a 64-byte cache line, by up to
17% on the hosted runners
([#3937](https://github.com/frostney/GocciaScript/issues/3937)). FPC aligns a
procedure to 16 bytes, so it has one of four places in a line. A seed therefore
takes a procedure only if it moves the code by the right distance, which the
wrapper works out from the linker's map: the first seed's layout moves it by 16
bytes past a multiple of 64, the second's by 32, the third's by 48 and the
fourth's by 0. The program and its first three layouts then have the interpreter
at all four places, whichever one a change moved it to
([ADR 0429](adr/0429-four-benchmark-layouts-in-a-row-put-code-at-each-place-in-a-cache-line.md)).

The same objects with the same seeds in the same order give the same binaries.
FPC calls the wrapper when the build passes `-FDscripts/layout`:

```bash
GOCCIA_LAYOUT_SEEDS="1 2 3 4" lwpt build --mode release --no-cache benchmarkrunner-layouts
# build/layouts/GocciaBenchmarkRunner and build/layouts/GocciaBenchmarkRunner-layout1 to -layout4
```

The entry's compiler profile in `lwpt.toml` passes the option. `--no-cache` is
needed because linking makes the copies, and lwpt does not link a program it
takes from its cache. It needs Linux (ELF64 objects) and node.
`scripts/benchmark-ab.js` takes a build as several binaries, `--baseline` and
`--candidate` once per layout, and runs repetition *r* of both builds on layout
*r*; the PR comparison runs five layouts this way. A layout of `GocciaRunner`
(`runner-layouts`, built the same way) is a placement control for the AWFY
driver, which takes one binary a side: `main` against its own layout shows how
far placement alone moves each AWFY benchmark on that machine.

### The interpreter's place

The AWFY report runs one binary a side, so its interpreter columns move with
placement alone. On hosted runners with an AMD EPYC 9V74, the interpreter of one
build of a pull request ([#3835](https://github.com/frostney/GocciaScript/pull/3835))
was 29% slower than `main`'s on Bounce, 14% on CD, 11% on List and 6% on
Mandelbrot. It stayed slower at all 64 places of the stack that were tried. A
later commit's was level with `main`'s.

`main` and that later commit, each as linked and at 28 other places, then ran on
three such runners. The same three of the 58 programs were 27% to 29% slower on
Bounce on all three runners, and one of them was `main`'s own code. In those three
and in the slow build, and in none of the others, the VM's `Execute` started at an
address with the remainder 704 modulo 2,048. That is what these builds showed,
not a rule: a fourth program was 18% to 19% slower on Bounce with the remainder
1,968, and another one with that remainder was not.

Other processors differ. On two EPYC 7763 runners, one place made Bounce 16% to
18% slower and another made CD 14% faster. On an EPYC 9V45 and on three Intel
Xeon models, the slow build was within about 4% of `main`'s.

To judge such a row, build `runner-layouts` from both commits with a few seeds,
each in a checkout of its own, since both write to `build/layouts`. Run all of
them with the AWFY driver's `--engines goccia-interpreter` on the processor that
the report names under its table. When a layout of `main` is as slow as the pull
request, or one of the pull request's is as fast as `main`, placement can explain
the row. Few places are slow, so finding no slow one of `main` does not rule
placement out.

### A row that stays slower in every layout

A row can stay slower in all five layouts, and on two versions of `main`,
although the change adds no work.
[#4013](https://github.com/frostney/GocciaScript/pull/4013) showed it with
`Array.from 10 elements` in the interpreter. These are its cycles as a ratio to
`main`'s without the JIT, with two standard errors, on one AMD EPYC machine:

| Layouts | #4013 against `main` | `main` against `main` |
| --- | ---: | ---: |
| Ten from the seeds | 1.054 ± 0.027 | 1.002 ± 0.035 |
| 40 shuffled ones of each | 0.990 ± 0.027 | 1.002 ± 0.033 |

The change executes 0.2% fewer instructions there, and the difference is gone
once the objects are shuffled, so it is placement. Why it stays with the seeds
was not measured. The likely reason is that a seed moves the code from one
procedure on and keeps the distances between nearly all procedures, so its
layouts are few of the places the code can have.

First count the instructions both builds execute, for example with
`valgrind --tool=cachegrind`. When they are the same and the row stays slower,
shuffle the layouts: `GOCCIA_LAYOUT_SHUFFLE` has each seed link the objects in a
random order, their data too, and start one procedure in fifty on a page of its
own. Its value is a name for the build, and the name and the seed decide the
layout, so give the two builds different names. Build each in a checkout of its
own. Then copy the row's benchmark into a file of its own, here `tmp/row.js`,
since a whole file takes up to a minute a run, and run both builds over many
layouts, here 39. For a row of the interpreter, set `GOCCIA_JIT=0` for
`benchmark-ab.js`:

```bash
# in the checkout of main, and in the change's with the name `change`
GOCCIA_LAYOUT_SHUFFLE=main GOCCIA_LAYOUT_SEEDS="$(seq -s ' ' 1 39)" \
  lwpt build --mode release --no-cache benchmarkrunner-layouts

# in the change's checkout
runners() { for seed in $(seq 1 39); do echo "$1 $2/build/layouts/GocciaBenchmarkRunner-layout$seed"; done; }
node scripts/benchmark-ab.js $(runners --baseline ../main) $(runners --candidate .) \
  --repetitions 39 --baseline-output tmp/main.json --candidate-output tmp/change.json tmp/row.js
node -e '
  const [main, change] = ["tmp/main.json", "tmp/change.json"].map((file) => require(path.resolve(file)).files.flatMap((f) => f.benchmarks));
  main.forEach(({ name, repetitionOpsPerSec: ops }, i) => {
    const logs = ops.map((value, r) => Math.log(value / change[i].repetitionOpsPerSec[r]));
    const mean = logs.reduce((a, b) => a + b) / logs.length;
    const error = 2 * Math.sqrt(logs.reduce((sum, x) => sum + (x - mean) ** 2, 0) / (logs.length - 1) / logs.length);
    console.log(name, Math.exp(mean).toFixed(3), "±", error.toFixed(3));
  });'
```

The last command prints the change's time as a ratio to `main`'s. When 1 lies
within the error, no slowdown is shown. `main` against `main` under a third
name shows how far the measurement itself is off. The procedures of one object
stay together, so code within an object keeps most of its distances in these
layouts too.

## Stack places

A benchmark file runs on a thread of its own. glibc puts the thread's variables
at the top of its stack, so their total size decides where in a 4,096-byte page
the stack starts. That is one place for a given binary, and another once a
change adds a few bytes of thread variables. On the hosted runners' AMD
processors, a few places run a benchmark more than 20% slower or 10% faster
than all others, with the same instructions
([#3723](https://github.com/frostney/GocciaScript/issues/3723)).

`scripts/benchmark-ab.js` therefore gives each repetition a place of its own:
the first runs the program as it starts by itself, and each later one starts
the stack 832 bytes further into the page, for both builds. One bad or lucky
place then touches one of five runs: it widens the benchmark's range and barely
moves its median, so it makes no mark.
It sets `GLIBC_TUNABLES=glibc.rtld.optional_static_tls=<512 + shift>`, the
space glibc keeps free between the variables and the stack (512 bytes without
it). The same variable shows whether a difference seen elsewhere is the stack's
place: run both programs over several shifts.

```bash
for shift in 0 832 1664 2496 3328; do
  GLIBC_TUNABLES=glibc.rtld.optional_static_tls=$((512 + shift)) \
    ./build/GocciaBenchmarkRunner benchmarks/closures.js --jobs=1
done
```

It moves the stacks of threads the program starts, not the main thread's, which
Linux places at random. `GocciaRunner` also runs each script on a thread of its
own, so the variable moves that stack too. The AWFY, JetStream and Web Tooling
drivers run it and do not vary the place.

## Hardware counters

Where the hardware counts events, the AWFY driver separates work from
placement directly. Four driver options do it:

- `--counters` records Linux `perf_event` counters for every Goccia sample, in
  user space: instructions retired, cycles, branch misses, L1 instruction-cache
  misses and iTLB misses. The report keeps them per sample and summarizes them
  per engine (`engineStats.<engine>.counters`, median/min/max) and as
  candidate/baseline ratios (`summary.counterRatios`). Instructions retired do
  not depend on placement: they repeat to within a few thousand per run, so
  their delta is the change in work. A time delta with no instruction delta
  and a moved L1i miss count is placement. Where `perf` is missing, the
  platform is not Linux, or `perf_event_paranoid` forbids user-space counting,
  the run goes on without counters and `metadata.counters.reason` says why.
  Five events fit in the hardware counters at once; a count perf had to
  multiplex is flagged `multiplexed`, since it is scaled rather than exact.
- `--fresh-copies` runs every repetition from a new copy of each Goccia
  binary, so that each repetition samples a new page placement instead of
  measuring one.
- `--cpu <n>` pins every sample to one CPU with `taskset`; pick one whose SMT
  sibling is idle, since the sibling shares the instruction cache.
- `--engine-order alternate` (the default; `--alternate-order` is the same)
  reverses the engine order on every other repetition, and `--warmup <n>` runs
  unrecorded repetitions first.

`scripts/awfy-comment.js` turns such a report into the PR comment's table, with
`Instructions` and `L1i misses` columns next to the time delta when both
Goccia binaries were counted. The PR workflow runs its AWFY report with
`--counters`, but GitHub's hosted runners cannot count hardware events, so its
comment has no counter columns and its footnote says why; the numbers come
from a local run on a machine that can count them.

```bash
node scripts/awfy-driver.js \
  --awfy-dir /path/to/are-we-fast-yet/benchmarks/JavaScript \
  --engines goccia \
  --goccia-baseline build-main/GocciaRunner \
  --goccia-candidate build/GocciaRunner \
  --benchmark Richards:10 --benchmark Bounce:200 --benchmark Mandelbrot:500 \
  --repetitions 12 --warmup 1 \
  --counters --fresh-copies --alternate-order --cpu 2 \
  --output tmp/ab.json
node scripts/awfy-comment.js tmp/ab.json
```

Read the instruction delta first. A per-opcode change that removes work shows
fewer instructions in the benchmarks that run the opcode and none elsewhere;
its time deltas elsewhere are placement.
