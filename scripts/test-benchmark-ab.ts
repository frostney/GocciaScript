#!/usr/bin/env bun
/**
 * test-benchmark-ab.ts
 *
 * Unit tests for scripts/benchmark-ab.js, which measures the PR and `main`
 * benchmark runners interleaved for the PR "Benchmark Results" comment
 * (ADR 0240): its options, the files it runs, and how a file's repetitions
 * become one report.
 *
 * Run: bun run scripts/test-benchmark-ab.ts
 */

import { createRequire } from "node:module";
import { mkdtempSync, mkdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const require = createRequire(import.meta.url);
const { parseArgs, benchmarkFiles, mergeRepetitions, report } = require("./benchmark-ab.js");

let passed = 0;

function assert(condition: unknown, message: string): void {
  if (!condition) throw new Error(`Assertion failed: ${message}`);
  passed++;
}

function assertEqual<T>(actual: T, expected: T, message: string): void {
  const a = JSON.stringify(actual);
  const e = JSON.stringify(expected);
  if (a !== e) throw new Error(`${message}\n  expected: ${e}\n  actual:   ${a}`);
  passed++;
}

function throws(fn: () => unknown, pattern: RegExp, message: string): void {
  try {
    fn();
  } catch (error) {
    assert(pattern.test((error as Error).message), `${message}: ${(error as Error).message}`);
    return;
  }
  throw new Error(`Assertion failed: ${message} (no error)`);
}

const required = ["--baseline", "a", "--candidate", "b", "--baseline-output", "a.json", "--candidate-output", "b.json"];

console.log("parseArgs()...");
{
  const options = parseArgs([...required, "benchmarks"]);
  assertEqual(options.repetitions, 5, "five repetitions by default");
  assertEqual(options.paths, ["benchmarks"], "paths are kept");
  throws(() => parseArgs([...required, "--repetitions", "4", "benchmarks"]), /odd/, "an even count has no single median run");
  throws(() => parseArgs(["--baseline", "a", "benchmarks"]), /--candidate is required/, "both binaries are required");
  throws(() => parseArgs(required), /at least one/, "a path is required");
  throws(() => parseArgs([...required, "--jobs=4", "x"]), /unknown option/, "unknown options are refused");
  throws(() => parseArgs([...required, "--timeout-ms", "0", "x"]), /positive/, "a zero timeout, which would turn it off, is refused");
  assertEqual(parseArgs([...required, "--budget-ms", "5000", "x"]).budgetMs, 5000, "a time budget is kept");
}

console.log("benchmarkFiles()...");
{
  const dir = mkdtempSync(join(tmpdir(), "goccia-bench-ab-test-"));
  try {
    mkdirSync(join(dir, "helpers"));
    mkdirSync(join(dir, "nested"));
    for (const file of ["b.js", "a.jsx", "notes.md", "helpers/h.js", "nested/c.ts"]) writeFileSync(join(dir, file), "");
    const files = benchmarkFiles([dir]).map((file: string) => file.slice(dir.length + 1));
    assertEqual(files, ["a.jsx", "b.js", "nested/c.ts"], "sorted script files, helpers/ skipped");
    throws(() => benchmarkFiles([join(dir, "notes.md")]), /not a benchmark file/, "a named file the runner does not take is refused");
    mkdirSync(join(dir, "empty"));
    throws(() => benchmarkFiles([join(dir, "empty")]), /no benchmark files/, "a selection without benchmark files is refused");
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

const bench = (name: string, opsPerSec: number, extra: object = {}) => ({ suite: "s", name, opsPerSec, meanMs: 1 / opsPerSec, ...extra });
const run = (benchmarks: object[], totalNs = 10, collections = 1, exitCode = 0) => ({
  exitCode,
  fileReport: { fileName: "benchmarks/a.js", ok: true, benchmarks, timing: { total_ns: totalNs } },
  memory: { gc: { liveBytes: 5, peakLiveBytes: collections * 10, allocatedDuringRunBytes: 100, limitBytes: 1000, collections, collectedObjects: 3 } },
});

console.log("mergeRepetitions()...");
{
  const merged = mergeRepetitions("benchmarks/a.js", [
    run([bench("x", 100), bench("y", 10)], 30, 3),
    run([bench("x", 120), bench("y", 12)], 10, 1),
    run([bench("x", 90), bench("y", 11)], 20, 2),
  ]);
  const [x, y] = merged.benchmarks;
  assertEqual(x.opsPerSec, 100, "the median run's throughput");
  assertEqual([x.minOpsPerSec, x.maxOpsPerSec], [90, 120], "the slowest and fastest run");
  assertEqual(x.repetitionOpsPerSec, [100, 120, 90], "every run, in run order");
  assertEqual(x.meanMs, 1 / 100, "the other fields come from the median run");
  assertEqual(y.opsPerSec, 11, "each benchmark takes its own median run");
  assertEqual(merged.timing.total_ns, 20, "one pass's time is the median run's");
  assertEqual(merged.memory.gc.collections, 2, "and its memory is that run's");

  const twins = mergeRepetitions("benchmarks/a.js", [
    run([bench("x", 100), bench("x", 10)]),
    run([bench("x", 110), bench("x", 11)]),
    run([bench("x", 90), bench("x", 9)]),
  ]);
  assertEqual(twins.benchmarks.map((b: { opsPerSec: number }) => b.opsPerSec), [100, 10], "two benchmarks with one name keep their own runs");

  const reordered = mergeRepetitions("benchmarks/a.js", [run([bench("x", 100), bench("y", 10)]), run([bench("y", 10), bench("x", 100)])]);
  assert(reordered.benchmarks.every((b: { error?: string }) => b.error), "a run whose benchmarks moved is not matched by position");
  assert(merged.ok, "a file every run measured is ok");

  const failed = mergeRepetitions("benchmarks/a.js", [
    run([bench("x", 100)]),
    run([bench("x", 0, { error: "boom" })]),
    run([bench("x", 90)]),
  ]);
  assertEqual(failed.benchmarks[0].error, "boom", "a failure in any run is the benchmark's error");

  const missing = mergeRepetitions("benchmarks/a.js", [run([bench("x", 100)]), { fileReport: null, diagnostic: "crashed" }, run([bench("x", 90)])]);
  assert(missing.benchmarks[0].error, "a run that wrote no report fails its benchmarks");
  assert(!missing.ok, "and its file");

  const exited = mergeRepetitions("benchmarks/a.js", [run([bench("x", 100)]), { ...run([bench("x", 110)], 10, 1, 70), diagnostic: "abort" }, run([bench("x", 90)])]);
  assertEqual([exited.ok, exited.error], [false, "abort"], "a run that exited non-zero fails its file, with its diagnostic");
  assertEqual(exited.benchmarks[0].opsPerSec, 100, "while the benchmarks it measured keep their numbers");

  const different = mergeRepetitions("benchmarks/a.js", [run([bench("x", 100)]), run([bench("x", 100), bench("y", 5)]), run([bench("x", 100)])]);
  assert(!different.ok && different.benchmarks.every((b: { error?: string }) => b.error), "runs that registered different benchmarks are not compared");

  const none = mergeRepetitions("benchmarks/a.js", [{ fileReport: null, diagnostic: "no such file" }]);
  assertEqual([none.ok, none.error, none.benchmarks.length], [false, "no such file", 0], "a file no run measured reports why");

  const full = report([merged], 3);
  assertEqual([full.totalBenchmarks, full.jobCount, full.totalDurationNanoseconds], [2, 1, 20], "report totals");
  const two = report([merged, { ...merged, memory: { gc: { ...merged.memory.gc, peakLiveBytes: 99, collections: 5 } } }], 3);
  assertEqual([two.memory.gc.peakLiveBytes, two.memory.gc.collections, two.memory.gc.allocatedDuringRunBytes], [99, 7, 200], "a pass's memory: peaks are the largest, counts are summed");
  assertEqual(report([none], 1).memory, null, "no memory without a measured file");
  assertEqual(full.protocol.repetitions, 3, "the report records its repetitions");
}

console.log(`\nbenchmark-ab: ${passed} assertions passed.`);
