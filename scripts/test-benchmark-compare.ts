#!/usr/bin/env bun
/**
 * test-benchmark-compare.ts
 *
 * Unit tests for scripts/benchmark-compare.js — the PR "Benchmark Results"
 * comment builder. Locks the classifier (disjoint run-to-run ranges and a
 * median change beyond the benchmark's measured noise floor, ADR 0240) and
 * proves the issue #815 failure mode: when the PR and `main` ranges overlap,
 * a benchmark untouched by the diff reads as `unchanged`, not
 * improved/regressed — even when its point-estimate delta is positive.
 *
 * Run: bun run scripts/test-benchmark-compare.ts
 */

import { createRequire } from "node:module";

const require = createRequire(import.meta.url);
const {
  classify,
  noiseFloor,
  buildBenchmarkComparison,
} = require("./benchmark-compare.js");

let passed = 0;

function assert(condition: unknown, message: string): void {
  if (!condition) throw new Error(`Assertion failed: ${message}`);
  passed++;
}

function assertEqual<T>(actual: T, expected: T, message: string): void {
  if (actual !== expected) {
    throw new Error(`${message}\n  expected: ${JSON.stringify(expected)}\n  actual:   ${JSON.stringify(actual)}`);
  }
  passed++;
}

// A benchmark entry: the median run's opsPerSec plus its slowest and fastest run.
const bench = (
  suite: string,
  name: string,
  opsPerSec: number,
  min: number,
  max: number,
  variancePercentage = 0,
) => ({ suite, name, opsPerSec, minOpsPerSec: min, maxOpsPerSec: max, variancePercentage });

const report = (fileName: string, benchmarks: object[]) => ({
  files: [{ fileName, benchmarks }],
  totalBenchmarks: benchmarks.length,
});

// -- classify(): disjoint ranges and a change beyond the noise floor --------------

const entry = (opsPerSec: number, min: number, max: number) => ({ opsPerSec, minOpsPerSec: min, maxOpsPerSec: max });

console.log("classify()...");
{
  // PR range entirely above main range, by more than either range's width → improved.
  assertEqual(classify(entry(105, 100, 110), entry(125, 120, 130)), "improved", "PR min above main max is improved");
  // PR range entirely below main range → regressed.
  assertEqual(classify(entry(125, 120, 130), entry(105, 100, 110)), "regressed", "PR max below main min is regressed");
  // Overlapping ranges → unchanged noise.
  assertEqual(classify(entry(115, 100, 130), entry(125, 110, 140)), "unchanged", "overlapping ranges are unchanged");
  // Medians 20% apart, beyond both 10% ranges, but the ranges touch: unchanged.
  assertEqual(classify(entry(100, 100, 110), entry(120, 109, 120)), "unchanged", "overlap alone keeps a change above the floor unmarked");
  // Disjoint, but the medians differ by less than the wider range: noise, as
  // tight runs of one build next to a wide spread of the other.
  assertEqual(classify(entry(100, 99, 101), entry(110, 102, 125)), "unchanged", "a change inside the noise floor is unchanged");
  assertEqual(noiseFloor(entry(100, 99, 101), entry(110, 102, 125)), (23 / 110) * 100, "the floor is the wider relative range");
  // A side without a measured throughput is not a change, whatever its bounds.
  assertEqual(classify(entry(100, 100, 100), entry(NaN, 110, 120)), "unchanged", "an unmeasured PR side is unchanged");
  assertEqual(classify(entry(0, 0, 0), entry(10, 10, 10)), "unchanged", "an unmeasured main side is unchanged");
  // Fewer than three runs a side (a file the time budget cut short): no spread to judge by.
  assertEqual(classify({ ...entry(100, 100, 100), runs: 1 }, { ...entry(50, 50, 50), runs: 1 }), "unchanged", "one run a side marks nothing");
  assertEqual(classify({ ...entry(100, 99, 101), runs: 3 }, { ...entry(50, 49, 51), runs: 3 }), "regressed", "three runs a side can mark");
  // No main entry → new.
  assertEqual(classify(undefined, entry(125, 110, 140)), "new", "missing main entry is new");
}

// -- Issue #815: same-runner overlap must NOT misclassify an untouched benchmark ---

console.log("issue #815: untouched benchmark reads as unchanged...");
{
  // Mirrors the real PR #805 evidence: a regex-only change reported arraybuffer
  // (which uses no regex) as "improved" purely from cross-runner offset. With a
  // same-runner `main` build the ranges overlap, so it reads as unchanged even
  // though the point estimate ticked up +2.5%.
  const main = { opsPerSec: 120000, minOpsPerSec: 111000, maxOpsPerSec: 127000 };
  const pr = { opsPerSec: 123000, minOpsPerSec: 110000, maxOpsPerSec: 127052 };
  assertEqual(classify(main, pr), "unchanged", "same-runner overlap is unchanged, not improved");
}

// -- buildBenchmarkComparison(): with a same-runner main build ---------------------

console.log("buildBenchmarkComparison() with main build...");
{
  const bytecodeData = report("benchmarks/arraybuffer.js", [
    bench("arraybuffer", "create", 123000, 110000, 127052, 5),
    bench("arraybuffer", "brand new", 5000, 4900, 5100, 3),
  ]);
  const bytecodeMain = report("benchmarks/arraybuffer.js", [
    bench("arraybuffer", "create", 120000, 111000, 127000, 5),
    // "brand new" intentionally absent from main → should render as 🆕.
  ]);

  const { body } = buildBenchmarkComparison({
    bytecodeData,
    bytecodeMain,
    runnerLabel: "ubuntu-latest x64",
  });

  assert(body.includes("PR vs same-runner `main` build"), "header names the same-runner main build");
  assert(body.includes("main → PR"), "table columns show main → PR direction");
  assert(body.includes("Noise floor:"), "noise floor line is present");
  assert(body.includes("docs/adr/0076") && body.includes("docs/adr/0240"), "footnote references the ADRs");
  assert(body.includes("without code layouts to run"), "reports without a layout count read as one binary a side");
  assert(body.includes("🆕"), "benchmark missing from main renders as new");
  // The untouched 'create' benchmark overlaps → must read as unchanged overlap,
  // never a green improvement.
  assert(body.includes("~ +2.5% (±13.9%)"), "overlapping benchmark renders as noise with its floor");
  assert(!body.includes("🟢 1 improved"), "no spurious improvement from same-runner overlap");
  assert(body.includes("1 unchanged") && body.includes("🆕 1 new"), "totals count the overlap and the new benchmark");
  assert(!/interp/i.test(body), "no interpreted column or totals");
}

// -- buildBenchmarkComparison(): a significant change opens its file -------------

console.log("buildBenchmarkComparison() with a regression...");
{
  const { body } = buildBenchmarkComparison({
    bytecodeData: report("benchmarks/a.js", [bench("a", "slow", 80, 75, 85, 2)]),
    bytecodeMain: report("benchmarks/a.js", [bench("a", "slow", 100, 95, 105, 2)]),
  });
  assert(body.includes("🔴 1 regressed"), "a disjoint lower range is a regression");
  assert(body.includes("<details open>"), "a file with a significant change starts expanded");
  assert(body.includes("(median ±12.5%)"), "the noise floor line is the median benchmark's floor");
}

// -- buildBenchmarkComparison(): two benchmarks with one name ---------------------

console.log("buildBenchmarkComparison() with a repeated benchmark name...");
{
  const { body } = buildBenchmarkComparison({
    bytecodeData: report("benchmarks/a.js", [bench("a", "same", 1000, 990, 1010), bench("a", "same", 10, 9.9, 10.1)]),
    bytecodeMain: report("benchmarks/a.js", [bench("a", "same", 1000, 990, 1010), bench("a", "same", 10, 9.9, 10.1)]),
  });
  assert(body.includes("2 unchanged") && !body.includes("regressed"), "each of two same-named benchmarks is compared with its own main entry");

  // A literal name that reads like an occurrence suffix is a benchmark of its own.
  const rows = [bench("a", "same", 300, 297, 303), bench("a", "same", 100, 99, 101), bench("a", "same #2", 50, 49.5, 50.5)];
  const collide = buildBenchmarkComparison({ bytecodeData: report("benchmarks/a.js", rows), bytecodeMain: report("benchmarks/a.js", rows) });
  assert(collide.body.includes("3 unchanged") && !collide.body.includes("improved"), "identical reports mark nothing, whatever the names");
}

// -- buildBenchmarkComparison(): main runs cut short by time -----------------------

console.log("buildBenchmarkComparison() with main not measured in time...");
{
  const pr = report("benchmarks/a.js", [bench("a", "x", 100, 99, 101), bench("a", "y", 10, 9.9, 10.1)]);
  const wholeFile = buildBenchmarkComparison({
    bytecodeData: pr,
    bytecodeMain: { files: [{ fileName: "benchmarks/a.js", ok: false, unmeasured: "timed out after 120000 ms", benchmarks: [] }] },
  });
  assert(wholeFile.body.includes("⏱ 2 not measured on `main` in time") && !wholeFile.body.includes("🆕"), "a main file cut short by time is not new");
  const oneRow = buildBenchmarkComparison({
    bytecodeData: pr,
    bytecodeMain: report("benchmarks/a.js", [bench("a", "x", 100, 99, 101), { suite: "a", name: "y", error: "failed or not run in a repetition", unmeasured: true }]),
  });
  assert(oneRow.body.includes("| y |") && oneRow.body.includes("⏱ not measured on `main`") && oneRow.body.includes("1 unchanged"), "one benchmark main could not measure in time says so");
  const added = buildBenchmarkComparison({
    bytecodeData: pr,
    bytecodeMain: report("benchmarks/a.js", [bench("a", "x", 100, 99, 101), { suite: "a", name: "y", error: "SyntaxError" }]),
  });
  assert(added.body.includes("🆕 1 new"), "a benchmark main fails to run is new to it");
  const failedThenCut = buildBenchmarkComparison({
    bytecodeData: pr,
    bytecodeMain: { files: [{ fileName: "benchmarks/a.js", ok: false, unmeasured: "timed out after 120000 ms", benchmarks: [{ suite: "a", name: "x", error: "SyntaxError" }] }] },
  });
  assert(failedThenCut.body.includes("🆕 1 new") && failedThenCut.body.includes("⏱ 1 not measured"), "a known main failure stays new when a later run timed out");
  assert(added.body.includes("#1917"), "the comment says what a mark cannot separate");
}

// -- buildBenchmarkComparison(): runs over code layouts ------------------------------

console.log("buildBenchmarkComparison() over code layouts...");
{
  const withProtocol = (data: object, layouts: number) => ({ ...data, protocol: { repetitions: 5, layouts } });
  const pr = report("benchmarks/a.js", [bench("a", "x", 100, 99, 101)]);
  const main = report("benchmarks/a.js", [bench("a", "x", 100, 99, 101)]);
  const laid = buildBenchmarkComparison({ bytecodeData: withProtocol(pr, 5), bytecodeMain: withProtocol(main, 5) }).body;
  assert(laid.includes("5 interleaved runs each, the runs cycling through 5 code layouts of each build"), "the header says the runs cycle through the layouts");
  assert(laid.includes("starts its stack at another place") && laid.includes("how far both moved the benchmark") && laid.includes("#1917"), "the floor line says the range includes placement");
  assert(laid.includes("docs/adr/0243") && laid.includes("docs/adr/0397"), "the footnote names the ADRs on layouts and stack places");
  assert(laid.includes("the `main` commit the PR is merged into") && laid.includes("docs/adr/0406"), "the footnote says which main was built");
  // A file the budget cut short after three runs: its rows say they ran three layouts.
  const runs = (ops: number[]) => ({ ...bench("a", "x", ops[1], Math.min(...ops), Math.max(...ops)), repetitionOpsPerSec: ops });
  const cut = buildBenchmarkComparison({
    bytecodeData: withProtocol(report("benchmarks/a.js", [runs([80, 81, 82])]), 5),
    bytecodeMain: withProtocol(report("benchmarks/a.js", [runs([100, 101, 102])]), 5),
  }).body;
  assert(cut.includes("🔴 -19.8% (3 of 5 layouts)"), "a mark on a short row says how many layouts it ran");
  assert(cut.includes("a row the time budget cut short says how many it ran"), "and the header says rows do");
  const cutQuiet = buildBenchmarkComparison({
    bytecodeData: withProtocol(report("benchmarks/a.js", [runs([99, 100, 101, 100])]), 5),
    bytecodeMain: withProtocol(report("benchmarks/a.js", [runs([100, 101, 102, 101])]), 5),
  }).body;
  assert(/~ -1\.0% \(±[0-9.]+%, 4 of 5 layouts\)/.test(cutQuiet), "an unchanged short row says so beside its floor");
  const full = buildBenchmarkComparison({
    bytecodeData: withProtocol(report("benchmarks/a.js", [runs([80, 81, 82, 81, 80])]), 5),
    bytecodeMain: withProtocol(report("benchmarks/a.js", [runs([100, 101, 102, 101, 100])]), 5),
  }).body;
  assert(full.includes("🔴") && !full.includes("of 5 layouts)"), "a row that ran every layout names none");
  const one = buildBenchmarkComparison({ bytecodeData: withProtocol(pr, 5), bytecodeMain: withProtocol(main, 1) }).body;
  assert(!one.includes("code layouts of each build") && one.includes("without code layouts to run"), "a side run as one binary gives the note without layouts");
}

// -- buildBenchmarkComparison(): GitHub's comment limit ----------------------------

console.log("buildBenchmarkComparison() within the comment limit...");
{
  const many = (n: number, slow: number) =>
    report("benchmarks/big.js", Array.from({ length: n }, (_, i) => bench("big", `case ${i}`, i === 0 ? slow : 1000, i === 0 ? slow - 1 : 990, i === 0 ? slow + 1 : 1010)));
  const input = { bytecodeData: many(400, 500), bytecodeMain: many(400, 1000), profileDiff: "## Deterministic profile diff\n\n" + "x".repeat(3000) };
  const full = buildBenchmarkComparison(input).body;
  assert(full.includes("| case 399 |") && full.includes("xxx"), "a body under the limit keeps every row and the profile diff");
  const fitted = buildBenchmarkComparison({ ...input, maxLength: full.length - 100 }).body;
  assert(fitted.length <= full.length - 100, "a body over the limit is brought under it");
  assert(fitted.includes("| case 0 |") && fitted.includes("🔴"), "the marked row stays");
  assert(!fitted.includes("| case 399 |") && fitted.includes("399 unchanged rows left out"), "unchanged rows go first, with a count and where to find them");
  assert(fitted.includes("xxx"), "the profile diff stays while the rows make room");
  const tighter = buildBenchmarkComparison({ ...input, maxLength: 2500 }).body;
  assert(tighter.length <= 2500 && !tighter.includes("xxx") && tighter.includes("profile diff was left out"), "then the profile diff goes");
  const tiny = buildBenchmarkComparison({ ...input, maxLength: 900 }).body;
  assert(tiny.length <= 900 && tiny.includes("cut to fit"), "what still overflows is cut, saying so");
}

// -- buildBenchmarkComparison(): no main build to compare --------------------------

console.log("buildBenchmarkComparison() without main build...");
{
  const bytecodeData = report("benchmarks/arraybuffer.js", [bench("arraybuffer", "create", 162000, 140000, 190000)]);

  const { body } = buildBenchmarkComparison({
    bytecodeData,
    bytecodeMain: null,
  });

  assert(body.includes("no same-runner `main` build to compare"), "states that no main build was available");
  assert(!body.includes("Δ"), "no delta column without a main build");
  // The footnote must not claim a comparison that did not happen (issue #815 review).
  assert(!body.includes("back-to-back"), "no-main footnote does not claim a back-to-back comparison");
  assert(body.includes("| create | 140,000..190,000 |"), "raw PR range is listed per benchmark");
}

console.log(`\nbenchmark-compare: ${passed} assertions passed.`);
