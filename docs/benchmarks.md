# Benchmarks

*For contributors measuring performance or adding new benchmarks.*

## Executive Summary

- **Module-only benchmark API** — Import `bench`, `group`, `run`, `summary`, and `boxplot` from `"goccia:microbench"`; no benchmark helpers are ambient globals
- **Distribution-aware reports** — Five output formats report p75/p99/p999 and interquartile bars; scoped `boxplot()` and `summary()` wrappers add charts and uncertainty-aware comparisons, with reproducible statistics in structured output
- **Profiler-backed runs** — Bytecode benchmark runs can emit opcode/function profiles with `--profile`, including deterministic single-run capture
- **CI integration** — PR workflow posts benchmark comparison comments from interleaved runs, marking only changes beyond each benchmark's measured noise floor; main CI retains deterministic profile reports
- **Environment tuning** — Calibration time, warmup iterations, and measurement rounds configurable via environment variables
- **Cross-engine AWFY lane** — `scripts/awfy-driver.js` runs pinned AWFY and `perf/probes/` diagnostics under GocciaScript (with its JIT and as the interpreter), QuickJS, `node --jitless`, JavaScriptCore with its JIT off and on, and Node, timed warm with the engine order alternating, without mixing them into the benchmark-runner corpus
- **Work and placement** — The PR comparison runs each build over five code layouts and stack places, and the AWFY driver's `--counters` records instructions retired and cache misses per Goccia sample, so an A/B tells work from code layout ([Code Placement](code-placement.md))
- **JetStream 3 reference lane** — `scripts/jetstream-driver.js` runs a frozen, shell-portable subset of the pinned JetStream 3 corpus under the same engines while preserving upstream workload source
- **Performance page** — Main-branch AWFY and JetStream reports feed [`/performance`](https://www.gocciascript.dev/performance), which shows GocciaScript with its JIT and as the interpreter relative to QuickJS, for each hosted CPU on its own ([ADR 0318](adr/0318-the-performance-page-compares-on-one-cpu-and-sends-one-view.md))
- **Web Tooling Goccia lane** — `scripts/web-tooling-driver.js` runs every pinned V8 Web Tooling workload under GocciaScript only and publishes retained JSON artifacts

GocciaScript includes a benchmark runner for measuring execution performance. Benchmarks live in the `benchmarks/` directory and import the benchmark API from `"goccia:microbench"`.

## Running Benchmarks

```bash
# Build the GocciaBenchmarkRunner
lwpt build benchmarkrunner

# Run all benchmarks
./build/GocciaBenchmarkRunner benchmarks

# Run a specific benchmark
./build/GocciaBenchmarkRunner benchmarks/fibonacci.js

# Run a benchmark from stdin
printf 'import { bench, group } from "goccia:microbench"; group("stdin", () => { bench("sum", () => 1 + 1); });\n' | ./build/GocciaBenchmarkRunner --source-type=module
printf 'import { bench, group } from "goccia:microbench"; group("stdin", () => { bench("sum", () => 1 + 1); });\n' | ./build/GocciaBenchmarkRunner - --source-type=module

# Run 2 files at once (default: one at a time; files side by side share the
# processors and only one holds the JIT, so their timings move between runs)
./build/GocciaBenchmarkRunner benchmarks --jobs=2

# Run bytecode benchmarks with VM profiler data
./build/GocciaBenchmarkRunner benchmarks --profile=all --profile-output=bench-profile.json --jobs=1

# Capture a deterministic opcode/allocation profile for CI-style diffing
./build/GocciaBenchmarkRunner benchmarks/numbers.js --profile-deterministic --profile-output=profile.json

# Export results in different formats
./build/GocciaBenchmarkRunner benchmarks --format=json --output=results.json
./build/GocciaBenchmarkRunner benchmarks --format=compact-json --output=compact-results.json
./build/GocciaBenchmarkRunner benchmarks --format=csv --output=results.csv
./build/GocciaBenchmarkRunner benchmarks --format=text
```

When no path is provided, `GocciaBenchmarkRunner` reads benchmark source from stdin. Use `-` explicitly when you want stdin alongside other CLI options and still make the input source obvious.

## Output Formats

The GocciaBenchmarkRunner supports five output formats via the `--format` option:

| Format | Description |
|--------|-------------|
| `console` (default) | Pretty-printed output with group headers, throughput, variance, p75/p99/p999, per-benchmark interquartile bars, scoped boxplots, relative summaries, and setup/teardown times |
| `text` | Compact one-line-per-benchmark output followed by any scoped boxplots and relative summaries |
| `csv` | Scalar throughput and sample statistics, wrapper-scope identifiers, and derived relative-comparison fields |
| `json` | Structured JSON with the common CLI envelope and per-benchmark throughput, sample statistics, wrapper scopes, and uncertainty-aware relative comparison data |
| `compact-json` | Same structured JSON shape, omitting `build`, `memory`, `stdout`, and `stderr` for smaller machine-readable output |

Use `--output=<file>` to write results to a file instead of stdout.

When `csv`, `json` or `compact-json` goes to stdout, the report is all stdout holds: the progress lines are left out and the benchmark files' `console` output is written to stderr. These reports are UTF-8 whatever the locale ([JSON Output](json-output.md)).

## Profiling Benchmark Runs

`GocciaBenchmarkRunner` accepts the same VM profiling options as `GocciaRunner`:
`--profile=opcodes|functions|all|compile`, `--profile-output=<path>`, and
`--profile-format=flamegraph`. Profiling forces serial execution
because profiler state is per thread. `compile` profiles the parse and compile
of each file instead of its execution ([Compile Profile](profiling.md#compile-profile---profilecompile));
`all` does not include it.

Use profiler-backed benchmark runs when a benchmark ratio is ambiguous and you need
to see the opcode mix, scalar fast-path hit rate, JS function self-time, or
allocation attribution:

```bash
./build/GocciaBenchmarkRunner benchmarks/numbers.js \
  --profile=all \
  --profile-output=tmp/numbers-profile.json \
  --format=json \
  --output=tmp/numbers-bench.json \
  --jobs=1
```

For deterministic CI signals, add `--profile-deterministic`. This skips warmup,
calibration, and repeated measurement rounds, then runs each registered benchmark
once through the same setup/measurement/teardown lifecycle used by normal
benchmark runs. If `--profile` is not provided, it defaults to `--profile=all`.
The benchmark report remains structurally valid, but throughput fields are
placeholders; use the profile JSON for deterministic comparisons.

```bash
./build/GocciaBenchmarkRunner benchmarks/numbers.js \
  --profile-deterministic \
  --profile-output=tmp/numbers-deterministic-profile.json \
  --format=compact-json \
  --output=tmp/numbers-deterministic-report.json
```

## Configuring Benchmark Parameters

Benchmark calibration and measurement parameters can be configured via environment variables:

| Environment Variable | Default | Description |
|---------------------|---------|-------------|
| `GOCCIA_BENCH_WARMUP` | 5 | Number of warmup iterations before calibration |
| `GOCCIA_BENCH_CALIBRATION_MS` | 200 | Target calibration time in milliseconds |
| `GOCCIA_BENCH_CALIBRATION_BATCH` | 5 | Initial batch size for calibration |
| `GOCCIA_BENCH_ROUNDS` | 7 | Number of measurement rounds (1–50; median of IQR-filtered data is reported) |

Example:

```bash
# Fast local run with shorter calibration and fewer rounds
GOCCIA_BENCH_CALIBRATION_MS=50 GOCCIA_BENCH_ROUNDS=3 ./build/GocciaBenchmarkRunner benchmarks

# Thorough serial run with longer calibration and more rounds
GOCCIA_BENCH_CALIBRATION_MS=500 GOCCIA_BENCH_ROUNDS=15 ./build/GocciaBenchmarkRunner benchmarks
```

## Writing Benchmarks

Import benchmark helpers from `"goccia:microbench"`:

```javascript
import { bench, group, summary, boxplot } from "goccia:microbench";

group("collections", () => {
  const setIteration = {
    *run() {
      const set = new Set(Array.from({ length: 50 }, (_, i) => i));
      try {
        yield () => {
          let sum = 0;
          set.forEach((v) => { sum = sum + v; });
        };
      } finally {
        set.clear();
      }
    },
  }.run;

  bench("Set iteration", setIteration);

  bench("simple computation", () => {
    const result = 1 + 2 + 3;
  });
});

summary(() => {
  boxplot(() => {
    group("numbers", () => {
      bench("addition", () => 1 + 1);
    });
  });
});
```

### API

The primary benchmark form is `bench(name, fn)`, where `fn` is called many times during measurement. Generator callbacks provide setup and teardown without including that setup cost in the measured body:

```javascript
import { bench, group } from "goccia:microbench";

group("collections", () => {
  const setIteration = {
    *run() {
      const set = new Set(Array.from({ length: 50 }, (_, i) => i));
      try {
        yield () => {
          let sum = 0;
          set.forEach((v) => { sum = sum + v; });
        };
      } finally {
        set.clear();
      }
    },
  }.run;

  bench("Set iteration", setIteration);

  bench("simple computation", () => {
    const result = 1 + 2 + 3;
  });
});
```

- Code before the generator's first `yield` is setup.
- The yielded function is the timed benchmark body.
- Cleanup that must run during generator close belongs in a `finally` block around the `yield`.
- Setup and teardown are independently timed and reported as `setupMs`, `teardownMs`, and the main `opsPerSec`/`meanMs` metrics.
- `summary(fn)` creates a comparison scope. Its measured benchmarks are ordered by median invocation time and compared with the fastest member. The central ratio uses medians; the displayed range divides the competitor's p25/p75 by the fastest member's p75/p25. A range crossing `1.0x` is reported as inconclusive.
- `boxplot(fn)` creates a visualization scope. Its measured benchmarks share an interquartile chart scale from the fastest observed sample through the slowest p99.
- Nested `summary()` and `boxplot()` wrappers retain both memberships. Benchmarks outside a wrapper still receive percentile statistics and an individual interquartile bar, but do not participate in that scoped view.
- Wrapper callbacks may be async; the wrapper waits for the returned promise before closing its reporting scope.
- `run(opts?)` executes the currently registered benchmarks from script code. `GocciaBenchmarkRunner` also auto-runs registered benchmarks after loading a file, but a script-callable `run()` consumes the pending registry so the runner does not measure the same benchmarks twice.

### Data flow

```text
setup before yield → yielded run function → warmup/calibrate → throughput rounds → bounded samples → close generator
        ↓                         ↓                         ↓                  ↓                 ↓
     setupMs                iterations          ops/sec, CV, range     percentiles       teardownMs
```

### Guidelines

- Use generator setup to create data structures that the yielded benchmark function operates on. This isolates allocation cost from the operation being measured.
- Put cleanup in a generator `finally` block when setup creates resources that should be explicitly released.
- When the benchmark IS the creation (e.g., measuring `Array.from` speed), use a plain benchmark function with no setup.
- The benchmark function can be `async` for benchmarking async/await operations.

## How the GocciaBenchmarkRunner Works

The `GocciaBenchmarkRunner` program:

1. Parses CLI inputs (`--format`, `--output`, and the benchmark path or stdin marker).
2. Scans the provided path for script files (`.js`, `.jsx`, `.ts`, `.tsx`, `.mjs`, `.mts`), skipping anything under a `helpers/` directory.
3. For each file, creates a fresh `TGocciaEngine` (`Goccia.Embed`) on a thread of its own, with the loader's host (no timer globals) and the benchmark API (`InstallBenchmarkAPI`, which `Goccia.HostAPI` implements with the `goccia:microbench` prelude, `source/engine/prelude/microbench.js`).
4. Loads and executes the source so benchmark files import `"goccia:microbench"` and register groups and benchmarks.
5. Measures compile time (lexing and parsing included) and execution time (the script and its benchmarks) with nanosecond precision via `Goccia.TimingUtils.GetNanoseconds`. Lexing and parsing are not timed on their own, so the report's lex and parse fields are 0.
6. `group()` calls execute immediately, registering nested `bench()` entries.
7. After the script finishes, the runner auto-runs any benchmarks that were registered but not already consumed by a script-callable `run()`:
   - **Setup:** Advances generator callbacks to their first `yield` (timed) when a benchmark uses generator-style setup.
   - **Warmup:** Configurable iterations to stabilize (default 5). The yielded function or plain benchmark function is called for each iteration.
   - **Calibrate:** Scales batch size until it runs for at least the target calibration time (default 200ms). Uses nanosecond-resolution timing via `Goccia.TimingUtils` (`clock_gettime` with `CLOCK_MONOTONIC` on Linux and `CLOCK_MONOTONIC_RAW` on macOS, where `CLOCK_MONOTONIC` only advances in whole microseconds; `QueryPerformanceCounter` on Windows).
   - **Measure:** Runs multiple measurement rounds (default 7, `GOCCIA_BENCH_ROUNDS`, at most 50). A full collection runs before the warm-up and again after calibration, so the rounds start from a collected heap; the collector is not paused during the rounds. After all rounds, IQR-based outlier filtering removes noise spikes before computing the coefficient of variation (CV%) and median values.
   - **Sample:** Individually times at most 10,000 calibrated invocations. This separate pass leaves historical ops/sec and variance semantics unchanged and cannot add more invocations than calibration selected.
   - **Teardown:** Closes generator callbacks after measurement (timed), running `finally` cleanup when present.
8. After each file completes, its engine is freed with its heap, so the next file starts on a fresh one.
9. Collects all results into a `TBenchmarkReporter`, which renders the chosen output format.
10. After rendering, checks for failures via `TBenchmarkReporter.HasFailures`. If a file registered no benchmarks, or any benchmark entry has a non-empty `Error` field or zero `OpsPerSec`/`MeanMs` (outside `--profile-deterministic`, where throughput fields are placeholders), the process exits with code 1.

### Exit Codes

| Exit Code | Meaning |
|-----------|---------|
| `0` | All benchmarks completed successfully with non-zero measurements (under `--profile-deterministic`, throughput fields are placeholders and are not checked) |
| `1` | One or more benchmarks failed — an error occurred (access violation, exception), a benchmark produced zero ops/sec or zero mean ms (outside `--profile-deterministic`), or an input file registered no benchmarks. Also an unknown option or a missing path |
| `2` | A removed pre-0.14 option, such as `--allow-node-modules` |

The non-zero exit code ensures CI pipelines fail when benchmarks crash or produce empty results.

## Script API

| Function | Description |
|----------|-------------|
| `bench(name, fn)` | Register a benchmark function. `fn` is called many times during measurement; generator callbacks use pre-yield setup, a yielded measured function, and `finally` cleanup on close. |
| `group(name, fn)` | Group benchmarks (like `describe` in tests). Executes `fn` immediately. |
| `run(opts?)` | Execute registered benchmarks from script code and return results. Calling `run()` prevents the runner's post-load auto-run from measuring the same registry again. |
| `summary(fn)` | Register a comparison scope that reports median relative speed, a conservative interquartile ratio range, and inconclusive overlap. |
| `boxplot(fn)` | Register a visualization scope whose benchmarks share an interquartile chart scale. |

## Available Benchmarks

| File | Covers |
|------|--------|
| `benchmarks/fibonacci.js` | Recursive vs iterative computation |
| `benchmarks/atomics.js` | Atomics load/store, read-modify-write operations, compareExchange, wait/notify, waitAsync synchronous path |
| `benchmarks/arrays.js` | Array.from, map, filter, reduce, forEach, find, sort, flat, flatMap |
| `benchmarks/objects.js` | Object creation, property access, Object.keys/entries, spread |
| `benchmarks/strings.js` | Concatenation, template literals, split/join, indexOf, trim, replace, pad |
| `benchmarks/regexp.js` | RegExp construction, prototype methods, and string integration hooks |
| `benchmarks/intl.js` | Intl.NumberFormat, Intl.DateTimeFormat, and Intl.Collator construction-free hot formatting/comparison paths |
| `benchmarks/temporal.js` | Temporal PlainDate arithmetic, Duration balancing, ZonedDateTime construction, and DST-aware difference paths |
| `benchmarks/classes.js` | Instantiation, method dispatch, inheritance, private fields, getters/setters, decorators (class, method, field, getter/setter, static, private, auto-accessor, metadata) |
| `benchmarks/closures.js` | Closure capture, higher-order functions, call/apply/bind, recursion |
| `benchmarks/collections.js` | Set add/has/delete/forEach, Map set/get/has/delete/forEach/keys/values |
| `benchmarks/weak-collections.js` | WeakMap/WeakSet construction, mutation, lookup, non-registered symbol keys/values, upsert methods, and GC smoke cases |
| `benchmarks/json.js` | JSON.parse, JSON.stringify, roundtrip with nested and mixed data |
| `benchmarks/csv.js` | CSV parse/stringify named module imports, delimiter options, revivers, and roundtrips |
| `benchmarks/tsv.js` | TSV parse/stringify named module imports, escaped fields, and roundtrips |
| `benchmarks/destructuring.js` | Array/object/parameter/callback destructuring, rest, defaults, nesting |
| `benchmarks/promises.js` | Promise.resolve/reject, then chains, catch/finally, all/race/allSettled/any |
| `benchmarks/numbers.js` | Integer/float arithmetic, coercion, prototype methods, static methods |
| `benchmarks/iterators.js` | Iterator.from, user-defined iterables, lazy iterator helpers, built-in iterator chaining |
| `benchmarks/for-of.js` | for...of with arrays, strings, Sets, Maps, destructuring, for-await-of |
| `benchmarks/async-await.js` | Single/multiple awaits, await non-Promise, try/catch, Promise.all, nested async |
| `benchmarks/generators.js` | Manual next, for...of, yield delegation, object/class generator methods |
| `benchmarks/async-generators.js` | for-await-of over async generators and await inside async generator bodies |
| `benchmarks/arraybuffer.js` | ArrayBuffer creation, `slice`, property access, and `structuredClone` |
| `benchmarks/typed-arrays.js` | TypedArray creation, element access, methods, buffer sharing, and iteration |
| `benchmarks/float16array.js` | Float16Array creation, element access, methods, buffer sharing, iteration, read/write against Float32Array and Float64Array, and `Math.f16round` |
| `benchmarks/uint8array-encoding.js` | Uint8Array `toBase64`/`fromBase64`, `toHex`/`fromHex`, `setFrom*`, and round-trips |
| `benchmarks/base64.js` | `btoa`, `atob`, and round-trips |
| `benchmarks/file.js` | Blob and File construction, `slice`, and `structuredClone` |
| `benchmarks/error-event.js` | `ErrorEvent` construction and member reads, and `reportError` to a cancelling global `error` listener |
| `benchmarks/promise-rejection-event.js` | `PromiseRejectionEvent` construction and member reads, and dispatching one to a cancelling global `unhandledrejection` listener |
| `benchmarks/property-access.js` | Cross-instance field reads and method dispatch (shape-sensitive patterns) |
| `benchmarks/for-in/for-in.js` | for...in enumeration and prototype-chain key dedup; its directory's `goccia.json` enables `compat-for-in-loop` |
| `benchmarks/ast/ast.js` | `goccia:ast` `parse` of a TypeScript module and a TSX component, with and without tokens; its directory's `goccia.json` enables `experimental-ast` |
| `benchmarks/jsx.jsx` | JSX element creation, children, components, fragments, spread and shorthand props, and complex trees |
| `benchmarks/modules.js` | Script and JSON module imports from `benchmarks/helpers/` |

## Sample Output

Console format (default). This excerpt is from a run of a scratch file with three benchmarks, using the default calibration and rounds:

```text
Running 1 files
[1/1] sample.js
  [1/3] fibonacci > recursive fib(15)
  [2/3] fibonacci > iterative fib(20) via reduce
  [3/3] collections > Set iteration

  Lex: 352.17µs | Parse: 277.01µs | Execute: 10.04s | Total: 10.04s

  fibonacci
    recursive fib(15)                        160 ops/sec  ± 0.88%      6.2487 ms/op  (50 iterations)
                                    range: 157 .. 161 ops/sec
                                    p75   6.27 ms  p99   6.63 ms  p999   6.63 ms  (50 samples)
                                    |--[=|]----------------|
    iterative fib(20) via reduce           8,609 ops/sec  ± 1.65%      0.1162 ms/op  (3480 iterations)
                                    range: 8,277 .. 8,705 ops/sec
                                    p75 110.32 us  p99 176.74 us  p999 477.18 us  (3480 samples)
                                    ||]--------------------|
  collections
    Set iteration                          7,722 ops/sec  ± 0.46%      0.1295 ms/op  (1580 iterations)
                                    range: 7,652 .. 7,750 ops/sec
                                    p75 124.88 us  p99 167.77 us  p999 206.84 us  (1580 samples)
                                    |]---------------------|
                                    setup: 0.3037ms  teardown: 0.0503ms

Benchmark Summary
  Total benchmarks: 3
  Total duration: 10.04s
```

The excerpt comes from the old engine. The phase line now also shows `Compile:`, a figure
that includes lexing and parsing, and its `Lex:` and `Parse:` figures are zero.

Phase durations are auto-formatted by `FormatDuration` from `Goccia.TimingUtils`: values below 0.5µs display as `ns`, values below 0.5ms as `µs`, values below 10s as `ms` with two decimal places, and larger values as `s`.

The `±X.XX%` column shows the coefficient of variation across measurement rounds. It is omitted when variance is zero (e.g., with a single measurement round).

When a benchmark uses generator setup or teardown, the last line of its block displays their durations (e.g., `setup: 0.3037ms  teardown: 0.0503ms`).

## CI Integration

Benchmarks run as part of the CI pipeline. The PR workflow's comparison is
described under [PR Benchmark Comparison](#pr-benchmark-comparison). Full CI (`ci.yml`) runs every
benchmark on every target for one round, since nothing reads those timings and
one round shows each benchmark still runs. On pushes to `main`, the
ubuntu-latest x64 runner emits JSON and validates the report shape. PR comparison builds and benchmarks `main` on the PR's own runner
rather than reading a cached baseline ([ADR 0076](adr/0076-same-runner-benchmark-comparison.md)).
See [testing.md](testing.md#ci-integration) for the full pipeline overview.

Main bytecode benchmark runs also retain deterministic VM profile reports. The
GitHub Actions artifact is named `benchmark-profile` and contains:

- `benchmark-profile-aggregate.json`: aggregate opcode, opcode-pair, scalar
  fast-path, function, allocation, and benchmark-file hotspot data.
- `benchmark-profile-aggregate.md`: a human-readable summary with the same
  provenance and ranked tables.
- `profile-baseline/`: the detailed per-benchmark-file profile JSON directory
  used by PR profile diffs and deeper investigation.

When `BLOB_READ_WRITE_TOKEN` is configured, main CI publishes the same payloads
to Vercel Blob under the separate `benchmark-profiles/` namespace. The default
paths are `benchmark-profiles/runs/<artifactId>/aggregate.json.gz`,
`benchmark-profiles/runs/<artifactId>/summary.md`,
`benchmark-profiles/runs/<artifactId>/details.tar.gz`, and
`benchmark-profiles/daily/<YYYY-MM-DD>.json`.

### PR Benchmark Comparison

The PR workflow (`.github/workflows/pr.yml`) builds the benchmark runner of `main` and of the PR in a `benchmark-layouts` job and benchmarks both **on the same runner**, so deltas reflect the diff rather than cross-runner variance (issue #815, [ADR 0076](adr/0076-same-runner-benchmark-comparison.md)). The PR's build is the merge commit GitHub makes for the PR, and `main`'s is that merge's first parent, the commit of `main` that the PR is merged into, so the two differ by the PR alone however far `main` has moved ([ADR 0406](adr/0406-the-pr-benchmark-comparison-builds-main-at-the-commit-the-pr-is-merged.md)). [`scripts/benchmark-ab.js`](../scripts/benchmark-ab.js) runs each file in a process of its own, one at a time, the two builds alternating over five runs on fresh binary copies (`GOCCIA_BENCH_CALIBRATION_MS=50`, one round), as the AWFY driver does ([ADR 0240](adr/0240-pr-micro-benchmarks-run-one-file-at-a-time-interleaved-with-a-measured.md)). The `benchmark-layouts` job also links each runner four more times with its code at other addresses, and run *r* of both builds runs layout *r* ([Code Placement](code-placement.md#code-layouts), [ADR 0243](adr/0243-pr-benchmark-runs-measure-other-code-layouts.md)). Each run also starts the benchmark thread's stack at another place ([Stack places](code-placement.md#stack-places), [ADR 0397](adr/0397-each-pr-benchmark-run-starts-its-stack-at-another-place.md)). The comparison logic lives in [`scripts/benchmark-compare.js`](../scripts/benchmark-compare.js) (unit-tested by `scripts/test-benchmark-compare.ts` and `scripts/test-benchmark-ab.ts`). It posts a collapsible comparison comment on the PR; each benchmark file gets its own table:

- Each table row shows a benchmark's same-runner `main` and PR median runs, each with its slowest and fastest run, in ops/sec, in the form `10,000 [9,500..10,500] → 9,200 [8,700..9,700]`, followed by the `Δ`
- A change is marked only when every PR run sits outside every `main` run **and** the medians differ by more than the benchmark's **noise floor**, the wider of the two builds' run-to-run ranges as measured in that PR run; anything else is unchanged noise
- Unchanged rows show their delta and floor as `~ +1.2% (±3.4%)`, and the summary the median benchmark's floor
- Because the runs cycle through each build's code layouts and stack places, a benchmark's range includes how far the sampled ones moved it, so a change within that range is not marked: a mark is a difference larger than both builds' ranges, placement included ([Code Placement](code-placement.md)). The layouts put the interpreter at each of its four places in a 64-byte cache line ([ADR 0429](adr/0429-four-benchmark-layouts-in-a-row-put-code-at-each-place-in-a-cache-line.md)); they sample placement otherwise rather than bound it, so a mark can still be placement now and then. A change smaller than a benchmark's range reads `~` however real it is; its floor says how large a change it would take. Without both builds' layouts, each build runs as one binary, `build-main`'s and `build`'s, and the comment says that a mark may then be placement. A failed `benchmark-layouts` leg also fails the run; layouts it built but the `benchmark` job could not download leave only that job's warning
- Each run gets 2 minutes. After 25 minutes `main` runs no more and each remaining file runs once on the PR build, so the PR's failures still count; rows `main` could not measure in time read `⏱ not measured on main`, apart from 🆕 benchmarks `main` lacks or fails, a benchmark with fewer than three runs a side reads `~ … (too few runs)`, and one that ran fewer layouts than the header names says how many, as `🔴 -20.0% (3 of 5 layouts)`
- Results are **grouped by file**, each in a collapsible `<details>` section, auto-expanded when it has an improvement or regression
- Each file summary counts improved, regressed, unchanged, new and not-measured benchmarks
- The **overall PR summary** shows the totals with the average percentage delta
- The comparison is **advisory** (comment-only, never merge-blocking)
- 🟢 marks improvements and 🔴 regressions beyond the noise floor, `~` marks noise, and 🆕 marks new benchmarks absent from the `main` build

## AWFY Cross-Engine Lane

The `benchmarks/` directory is reserved for `GocciaBenchmarkRunner` inputs that
import `"goccia:microbench"` and register `group()` / `bench()` cases. Cross-engine AWFY and diagnostic
probes live under `perf/` because they are plain shell-portable scripts driven by
Node tooling, not benchmark-runner files. This keeps CI's recursive benchmark
scan from treating diagnostic probes as missing benchmark-runner inputs.

Use `scripts/awfy-driver.js` for #856/#862 investigation:

```bash
# List pinned AWFY benchmark names and Goccia-owned probes
node scripts/awfy-driver.js --list

# Run one AWFY benchmark from a local upstream checkout, with its warm
# protocol from the manifest
node scripts/awfy-driver.js \
  --awfy-dir /path/to/are-we-fast-yet/benchmarks/JavaScript \
  --benchmark NBody \
  --repetitions 5 \
  --engines goccia,qjs,node,node-jitless \
  --output tmp/awfy-report.json

# Add JavaScriptCore with its JIT off and on, from a local jsc shell
node scripts/awfy-driver.js \
  --awfy-dir /path/to/are-we-fast-yet/benchmarks/JavaScript \
  --benchmark NBody \
  --engines goccia,qjs,node-jitless,jsc,jsc-jit \
  --jsc /path/to/jsc \
  --output tmp/awfy-jsc-report.json

# Run one diagnostic probe through the same normalized report schema
node scripts/awfy-driver.js \
  --probe generic-plus-scalars \
  --inner-iterations 1000 \
  --repetitions 1 \
  --engines goccia,qjs,node \
  --output tmp/probe-report.json
```

The drivers keep their bundles and counter files in a temp directory each run
owns and removes; [Benchmark Driver Temp Directories](contributing/temp-directories.md)
says how to remove a leftover without touching other runs' directories.

### Warm timing and engine order

AWFY samples are timed warm ([ADR 0178](adr/0178-awfy-is-timed-warm-engines-alternate-and-interpreter-class-comparators-run-beside-quickjs.md)).
Each sample is one process that creates one benchmark instance, runs
`warmupIterations` iterations timed one by one, and then runs
`measuredIterations` iterations timed as one window. An iteration is one
`innerBenchmarkLoop(innerIterations)` call, verified as upstream's harness
does. The sample's `durationMicros` is the window divided by
`measuredIterations`, the steady-state time of one iteration; the comment, the
ratios and the Performance page use it. `firstIterationMicros` is the first warm-up
iteration, the cold figure, and `warmupMicros` holds each warm-up iteration's
time. Each engine's stats add `medianFirstIterationMicros`.

The counts live per benchmark under `warmProtocol` in
`perf/awfy/manifest.json`, so a local `--benchmark NBody` runs the same
protocol as CI. `--inner-iterations`, `--warmup-iterations` and
`--measured-iterations` override them for every target, a `Name:inner`
suffix overrides one target's inner count, and a target with no protocol runs
one cold iteration. `--warmup <n>` is different: it runs whole unrecorded
process repetitions first. The manifest keeps each benchmark's problem size
(`innerIterations`), runs five warm-up iterations, and runs enough measured
iterations for QuickJS's window to last about 50 ms or more on a 2022 laptop
core (100 times the 0.5 ms floor); `Havlak`, at over 20 s per Goccia
iteration, runs one of each. The 0.5 ms timer floor applies to
the window, so a row's per-iteration time can be far below it.

Engines alternate their order by default (`--engine-order alternate`): the
first repetition runs the `--engines` order and every next one runs the
reverse of the one before, warm-up repetitions included.
`--engine-order fixed` runs one order every time. Every sample records
`engine`, `repetition` and `position`, its place in that repetition's order;
each target records `executionOrder`, and `metadata.options` names the order
mode and its base order. The JetStream driver alternates the same way.

### Comparator engines

| Engine | What runs | Role |
|---|---|---|
| `goccia` | The `--goccia` binary with no environment set: the default build, which on Linux x86-64 runs hot code through its JIT | The engine under test |
| `goccia-interpreter` | The same binary run as `env GOCCIA_JIT=0`, so each sample's command and the report's engine `env` show it: the bytecode interpreter alone. With `--goccia-baseline`/`--goccia-candidate` it runs for each binary, like `goccia` | The engine under test without its JIT ([ADR 0226](adr/0226-the-barometer-measures-goccia-with-its-jit-and-as-the-interpreter.md)); runs in CI, opt-in locally |
| `qjs` | QuickJS at the version `.github/scripts/install-quickjs.sh` pins | The main reference: the Performance page shows every engine relative to it |
| `node-jitless` | `node --jitless`: V8's Ignition interpreter, no JIT tier, from the `--node` binary | Interpreter-class context; runs in CI |
| `jsc` | The `--jsc` shell with `--useJIT=false` (as `JSC_useJIT=false`): JavaScriptCore's LLInt | Interpreter-class context; runs in CI, opt-in locally |
| `node` | `node` with its JIT | Outside reference, for scale |
| `jsc-jit` | The same `--jsc` shell with `--useJIT=true`, its default: JavaScriptCore with every JIT tier | Outside reference, for scale ([ADR 0234](adr/0234-the-barometer-also-measures-jsc-with-its-jit.md)); runs in CI, opt-in locally |

Both drivers run `goccia,qjs,node,node-jitless` unless `--engines` says otherwise, because a local machine may have no
JavaScriptCore shell. The CI reports run the engines each manifest's `ciReport.engines` lists, which adds `goccia-interpreter` (failing a report that does not record its `GOCCIA_JIT=0`), `jsc` and `jsc-jit`. Both JSC engines need a JavaScriptCore shell: on Ubuntu the
`libjavascriptcoregtk-bin` package installs one as `/usr/bin/jsc`, which is
how `.github/scripts/install-jsc.sh` provides it to every AWFY and JetStream CI
job. The script points apt at a sources list of its own, holding only the
Ubuntu archive for the runner's release, reached through the Ubuntu mirrors of
the runner image's mirror list (`/etc/apt/apt-mirrors.txt`) or the archive
itself, so a runner image's broken third-party source or missing archive line
cannot fail the install. When a download fails on every mirror, as when the EC2 mirror and the archive refuse AWS-hosted runners for 20 minutes and more, the script waits and runs the refresh and install again,
after 30 s, then every 60 s, until an attempt would start more than 12 minutes after the first, so the jobs that run it allow at least 30 minutes; any other apt error, such as an unknown package or a bad signature, fails the install at once.
macOS has a JavaScriptCore shell inside its JavaScriptCore framework (macOS runners stay
with [#2102](https://github.com/frostney/GocciaScript/issues/2102)). The JIT flags are passed as
arguments, so each sample's recorded command shows them, and both JSC engines start without the driver's `JSC_*` options. The report records the
JavaScriptCore version from the package or framework that provides the shell,
since the shell has no version option. The Ubuntu archive drops a version
once an update supersedes it, so CI records the version rather than pinning it,
and the CI reports fail when a report that measured either JSC engine records no version.
`geomeanRatios` holds one ratio for each
pair of engines, so Goccia's ratio against each comparator stands on its own.

`perf/awfy/manifest.json` records the upstream AWFY repository, pinned commit,
JavaScript corpus path, driver version, and diagnostic probe catalog. The driver
generates per-benchmark portable AWFY bundles from the selected benchmark's
CommonJS dependency graph instead of using upstream `harness.js` directly. That
avoids Node-only globals (`require`, `process.argv`, `process.hrtime`,
`process.stdout`) and prevents one unrelated benchmark parse failure from
blocking every other benchmark.

### Updating the AWFY Pin

The AWFY corpus SHA is pinned in `perf/awfy/manifest.json`. A weekly workflow
(`.github/workflows/awfy-bump.yml`) fetches the latest
`smarr/are-we-fast-yet` `master` SHA, runs `bun scripts/awfy-bump-pin.ts`, and
opens an automated PR when the manifest changes. The workflow no-ops when the
pin is already current, matching the test262 and TOML suite bump pattern.

Manual bump:

```bash
bun scripts/awfy-bump-pin.ts <40-hex-sha>
```

The normalized report records:

- raw samples for every engine/target/repetition, each with its place in the
  repetition's engine order, its warm-up times and its measured window
- medians, IQR-filtered medians, min/max, coefficient of variation, and
  geomean pairwise ratios
- checksum/verification results and cross-engine checksum agreement
- timeout, crash, OOM, missing-result, and verification-failed outcomes
- Goccia commit, FPC version, platform and runner hardware (OS, kernel release, architecture, vCPU count, CPU model/vendor/family/model ID/stepping, hypervisor, cloud/host class), reference-engine versions, AWFY corpus SHA, and driver version

Pull requests run an AWFY report lane from `.github/workflows/pr.yml`.
The target set is recorded in `perf/awfy/manifest.json` under `ciReport`: all
pinned AWFY benchmarks under the production-built PR `GocciaRunner` and the production-built `main` baseline `GocciaRunner`, each with its JIT and as the interpreter (`GOCCIA_JIT=0`), QuickJS, `node --jitless`, JavaScriptCore with its JIT off and on, and the latest Node Current
release resolved by `actions/setup-node` at workflow time, with six raw samples
per engine, so each engine order runs three times, each timed warm under the manifest's `warmProtocol`.
Sampling is interleaved as target -> repetition -> engine, so every repetition
runs the selected engines next to each other instead of collecting engine-sized
batches, and the engine order alternates from one repetition to the next. The
CI report fails when the report's driver version differs from the manifest's,
its engine order is not `alternate`, it measured a JSC engine without recording its
version, or a Goccia interpreter engine did not record `GOCCIA_JIT=0`. The workflow uploads the normalized JSON report and posts an
`AWFY Results` PR comment with main/PR Goccia medians in both modes, a per-target PR-vs-main
delta for each mode, and a median column per comparator; min/max/CV and raw samples stay in the
`awfy-report` artifact. Diagnostic probes remain available through the same
driver for focused engine work, but they are not mixed into the PR AWFY summary.

Under driver version 1, each sample timed one cold iteration, and rows with
sub-0.5ms medians were timer-floor sensitive. Under the warm protocol the floor
applies to each sample's measured window (`measuredTotalMicros`), not to the
per-iteration time a row shows. Before using a row as evidence for a broad
runtime claim, check that its window is well above the floor for every engine
and inspect the artifact's min/max/CV.

Full CI runs the same AWFY report on the ubuntu-latest x64 build. It uploads the
`awfy-report` artifact on every full CI run. On `main`, when
`BLOB_READ_WRITE_TOKEN` is configured, the workflow also publishes the compressed
report JSON to Vercel Blob under the separate `awfy/` namespace. New pointers are
written per run at `awfy/runs/<artifactId>/report.json.gz` and
`awfy/daily/<YYYY-MM-DD>/<runId>.json` (while older `awfy/daily/<YYYY-MM-DD>.json`
pointers remain readable), so same-day runs on different CI CPU classes do not
overwrite each other ([ADR 0254](adr/0254-barometer-records-runner-hardware-and-compares-within-cpu-classes.md)).

When comparing two Goccia binaries, pass `--goccia-baseline` and
`--goccia-candidate`; the driver interleaves baseline and candidate samples per
target and repetition. Runtime claims for #862 should use this interleaved
shape, not sequential baseline-then-candidate batches.

Profiler-backed runs stay separate from timing. For selected Goccia outliers or
diagnostic probes, add `--profile=opcodes|functions|all --profile-dir=<dir>` and
run a dedicated diagnostic pass; do not mix profiled timings into ratio claims.

### Judging a change by work and placement

A binary's speed depends on where its code sits ([#1917](https://github.com/frostney/GocciaScript/issues/1917))
and where its thread's stack starts ([#3723](https://github.com/frostney/GocciaScript/issues/3723)),
as well as on what it executes. [Code Placement](code-placement.md) describes
the code layouts and stack places the PR comparison runs over and the AWFY
driver's hardware counters, which tell work from placement.

### Issue Acceptance Criteria

Issue #856 is complete when AWFY JavaScript benchmarks run under GocciaScript
bytecode, QuickJS, and the latest Node Current release from the same driver;
reports retain raw samples and derived statistics; verification/checksum results
agree or fail explicitly; timeout, crash, and OOM are first-class outcomes;
metadata is sufficient to reproduce the run; and at least one Goccia AWFY outlier
can be rerun with opcode/function profiles attached.

Issue #862 should use `perf/probes/` as implementation gates for dispatch,
primitive lowering, call path, string/RegExp cliffs, typed-array call/return
boxing, and inline-cache shape behavior. AWFY and web-tooling remain
roadmap-level transfer proof. Allocation reductions are supporting evidence
only; they do not prove a runtime win without interleaved timing movement and
profile evidence for the mechanism.

## JetStream 3 Reference Lane

The JetStream lane supplements AWFY with a frozen set of modern, pure-JavaScript
workloads from [`WebKit/JetStream`](https://github.com/WebKit/JetStream). It is
one of the two lanes (with AWFY) that measure GocciaScript against QuickJS, not
an attempt to reproduce the official browser suite.

```bash
# List the frozen workload set
node scripts/jetstream-driver.js --list

# Run one workload from the pinned upstream checkout
node scripts/jetstream-driver.js \
  --jetstream-dir /path/to/JetStream \
  --benchmark hash-map \
  --repetitions 1 \
  --engines goccia,qjs,node,node-jitless \
  --output tmp/jetstream-report.json

# Run the retained CI report contract: the manifest's ciReport engines,
# which include jsc and jsc-jit, so a JavaScriptCore shell must be on PATH or given
node scripts/jetstream-ci-report.js \
  --jetstream-dir /path/to/JetStream \
  --jsc /usr/bin/jsc \
  --output tmp/jetstream-report.json
```

`perf/jetstream/manifest.json` pins JetStream 3.0 commit
`19027ebd82a40f3a39ab2b3c1ef5ad87118d4147`, driver version, process
repetitions, and these six workloads: `hash-map`, `ai-astar`, `gaussian-blur`,
`raytrace-public-class-fields`, `sync-fs`, and `lazy-collections`. The selection
covers collections, control flow, numeric/array work, public class fields,
generators, and iterators without requiring Wasm, DOM, workers, a host filesystem,
or a second copy of the Web Tooling lane. The private-field raytrace variant is
excluded because it does not complete inside the diagnostic time budget.

### Updating the JetStream Pin

`.github/workflows/jetstream-bump.yml` checks WebKit/JetStream `main` weekly,
updates the manifest and current pin reference with
`scripts/jetstream-bump-pin.ts`, and opens an automated PR only when
the SHA changes. PR CI runs the complete frozen subset before merge on a pull
request that changes the engine or the subset.

The driver concatenates the listed upstream files unchanged into one generated
shell entry per workload. The generic adapter supplies timing, deterministic
randomness where the manifest requests it, and result serialization. Each suite
iteration uses JetStream's First/Worst/Average subscore formula; CI deliberately
uses three suite iterations and six process repetitions. Therefore the result is
a stable GocciaScript project measurement, not an official full-suite JetStream
score.

Reports retain raw scores, subscores, medians, IQR/min/max/CV, explicit upstream
validation availability and outcomes, failure stdout/stderr, corpus and driver
versions, per-binary Goccia source revisions/FPC, runner hardware metadata (CPU
model, CPUID family/model, vCPU count, hypervisor, cloud/host class), and the QuickJS, Node.js and
JavaScriptCore package versions.
Driver version 2 runs `node-jitless` by default, accepts `jsc`, `jsc-jit`, `goccia-interpreter`, and `--cpu <n>` like the AWFY
driver (CI adds the extra engines through the manifest's `ciReport.engines`; merging shards compares each engine's recorded `env` and marks mixed-CPU shard merges), and alternates the engine order from one repetition to the next; each
sample records its `position` and each target its `executionOrder`
([ADR 0178](adr/0178-awfy-is-timed-warm-engines-alternate-and-interpreter-class-comparators-run-beside-quickjs.md)).
Workloads without an upstream `validate()` hook are labeled `execution-only`; the
adapter does not invent a checksum or claim that validation passed. Timeouts,
crashes, OOMs, missing results, and verification failures remain structurally
valid report rows and fail the CI gate after the artifact and main-branch Blob
pointer have been written. CI runs all six pinned workloads on one runner so
every workload in a published report shares the same CPU model and machine class
([ADR 0254](adr/0254-barometer-records-runner-hardware-and-compares-within-cpu-classes.md)),
preserving repetition-to-engine interleaving inside each workload and
checkpointing the report after every sample so an outer cancellation still
leaves diagnostic report data.

### The Performance Page

<!-- search: how fast, speed, compared with other engines, V8 -->
[`/performance`](https://www.gocciascript.dev/performance) shows the AWFY and JetStream results of the main branch.

- **What a figure is** — An engine's time for the same work, with QuickJS as `1.00×`: lower is faster (AWFY: `engine time / QuickJS time`). A JetStream score is higher when the engine is faster, so there it is `QuickJS score / engine score`, which reads the same way. A suite's figure is the geometric mean over its workloads.
- **Engines** — GocciaScript is measured twice: as the default build, which on Linux x86-64 runs hot code through its JIT, and as the interpreter alone (`GOCCIA_JIT=0`). Node.js (`--jitless`) and JavaScriptCore are also measured with and without their JIT ([ADR 0226](adr/0226-the-barometer-measures-goccia-with-its-jit-and-as-the-interpreter.md), [ADR 0234](adr/0234-the-barometer-also-measures-jsc-with-its-jit.md)).
- **One CPU at a time** — Hosted runners have different CPUs, and the ratios differ between them, so no figure or line mixes two ([ADR 0254](adr/0254-barometer-records-runner-hardware-and-compares-within-cpu-classes.md)). A CPU's figure is the median of its complete runs on the latest complete run's UTC day and the three days before it, as far as they were measured in the same way as its newest run, and for Node.js and JavaScriptCore with the same version of that engine. "A CPU" is the machine with it: the CPU model, family and model number, the number of vCPUs, the operating system and architecture, and the host. The page opens with every CPU; the comparison with other engines and the trend open on the one with the most retained complete runs, or on the one the address names (`?cpu=`). The workloads are those of the latest run ([ADR 0318](adr/0318-the-performance-page-compares-on-one-cpu-and-sends-one-view.md)).
- **Where a line stops** — A trend line stops, and a new one starts, where the corpus, the workloads, the driver, the QuickJS version, the set of measured engines or the protocol (`protocolKey`: the engine order and each target's iteration counts) changed, and at a run in which a workload failed. The page names the days its figures cover, and says so when a newer run is not complete.
- **Every run** — [`/api/performance/dashboard`](https://www.gocciascript.dev/api/performance/dashboard) has all retained runs as JSON. Those from before [#2615](https://github.com/frostney/GocciaScript/pull/2615) (3 December 2026, 23:38 UTC) have no recorded CPU (`Unrecorded runner CPU`) and are not on the page. The default build has a JIT since [#2187](https://github.com/frostney/GocciaScript/pull/2187) (26 November 2026, 19:53 UTC), so a `goccia` result from an earlier run counts as the interpreter.

Main publishes JetStream reports under the `jetstream/` Blob namespace and AWFY
reports under `awfy/`, each with a pointer for every run at
`daily/<YYYY-MM-DD>/<runId>.json`. A pointer carries the run's summary: its
`quickjsRatios` and the runner's `hardware`. The website reads the history from
those and fetches only the latest report in full, for its workloads. For
summaries older than `quickjsRatios` it derives the ratios, except
JavaScriptCore's with its JIT, which they did not measure.

## Web Tooling Goccia Lane

The Web Tooling lane runs the pinned
[`v8/web-tooling-benchmark`](https://github.com/v8/web-tooling-benchmark)
corpus under GocciaScript only. Unlike AWFY, this is not a reference-engine
comparison lane: it is a real-world tooling viability probe for GocciaScript.
Node is used only as the upstream build tool for Webpack, not as a measured
engine.

Use `scripts/web-tooling-driver.js` for #857 investigation. The upstream
checkout needs its npm dependencies first; install them the way CI does, with
`npm install --ignore-scripts --no-audit --no-fund` in the checkout.

```bash
# List pinned Web Tooling workload names
node scripts/web-tooling-driver.js --list

# Run one workload from a local upstream checkout
node scripts/web-tooling-driver.js \
  --web-tooling-dir /path/to/web-tooling-benchmark \
  --workload acorn \
  --repetitions 1 \
  --output tmp/web-tooling-report.json

# Run the CI report set, which includes every pinned upstream workload
node scripts/web-tooling-ci-report.js \
  --web-tooling-dir /path/to/web-tooling-benchmark \
  --output tmp/web-tooling-report.json
```

`perf/web-tooling/manifest.json` records the upstream repository, pinned commit,
driver version, and the full workload list. The CI report set is intentionally
all pinned upstream workloads: `acorn`, `babel`, `babel-minify`, `babylon`,
`buble`, `chai`, `coffeescript`, `espree`, `esprima`, `jshint`, `lebab`,
`postcss`, `prepack`, `prettier`, `source-map`, `terser`, `typescript`, and
`uglify-js`.

### Updating the Web Tooling Pin

`.github/workflows/web-tooling-bump.yml` checks
`v8/web-tooling-benchmark` `master` weekly, updates the manifest with
`scripts/web-tooling-bump-pin.ts`, and opens an automated PR only when the SHA
changes. PR CI runs every pinned workload before merge on a pull request that
changes the engine or the workloads.

The driver prepares upstream's generated Terser/UglifyJS self-bundles, then
generates one static entry and payload-only `fs.readFile`/`fs.readFileSync` adapter per
workload. Webpack therefore includes only the selected upstream benchmark
module, its tooling dependency, and the `third_party` files named by that
module. The generated entry times one direct call to the module's exported
`fn()`; process repetitions provide the raw samples, so Benchmark.js and its
Lodash-based measurement machinery are not part of the measured bundle.

Each bundle runs with `GocciaRunner` with every `--compat-*`
flag and `--unsafe-function-constructor`. Workloads share a five-minute process
ceiling (`ciReport.timeoutMs`); `ciReport.timeoutMsByWorkload` pins documented
exceptions (currently `babel`, ten minutes).
PostCSS also runs with a 512 MiB managed-heap ceiling
(`webTooling.maxMemoryBytesByWorkload`) so VM pressure collections
occur before the hosted runner's process-memory limit.
A workload build failure, timeout, crash,
OOM, or missing benchmark result is recorded as data in the JSON report and
also fails the CI runner, which requires an `ok` build and all-`ok` samples for
every manifest workload; `runs/s` is not gated.

The normalized report records:

- raw Goccia samples for every workload/repetition
- median, IQR-filtered median, min/max, and coefficient of variation for
  reported `runs/s`
- build-failed, timeout, syntax-error, runtime-error, crash, OOM, missing-result outcomes
- Goccia commit, FPC version, platform, architecture, compatibility flags, Web
  Tooling corpus SHA, direct-invocation harness metadata, and driver version

Pull requests run the same all-workload report on the PR x64 build, with one
workload per CI matrix job and a final merge step. The workflow uploads the
normalized `web-tooling-report` JSON artifact and posts a
`Web Tooling Benchmark` PR comment with per-workload status and Goccia `runs/s`
where available. Full CI uploads the same artifact on every run. On `main`, when
`BLOB_READ_WRITE_TOKEN` is configured, the workflow also publishes the compressed
report JSON to Vercel Blob under the separate `web-tooling/` namespace. The
default paths are `web-tooling/runs/<artifactId>/report.json.gz` and
`web-tooling/daily/<YYYY-MM-DD>.json`.
