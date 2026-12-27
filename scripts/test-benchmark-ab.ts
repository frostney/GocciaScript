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
import { chmodSync, mkdtempSync, mkdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "./test-cli/spawn";

const require = createRequire(import.meta.url);
const { parseArgs, benchmarkFiles, runOnce, mergeRepetitions, report, layoutFor, stackPlacement } = require("./benchmark-ab.js");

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
  assertEqual([options.baseline, options.candidate], [["a"], ["b"]], "one binary a build");
  const laid = parseArgs([...required, "--baseline", "a1", "--candidate", "b1", "x"]);
  assertEqual([laid.baseline, laid.candidate], [["a", "a1"], ["b", "b1"]], "a repeated binary adds a layout, in order");
  throws(() => parseArgs([...required, "--baseline", "a1", "x"]), /each repetition runs one layout of each/, "the builds need as many layouts");
}

console.log("layoutFor()...");
{
  assertEqual([0, 1, 2, 3, 4].map((r) => layoutFor(["l0", "l1", "l2"], r)), ["l0", "l1", "l2", "l0", "l1"], "repetition r runs layout r, wrapping around");
  assertEqual(layoutFor(["only"], 3), "only", "one binary runs every repetition");
}

console.log("stackPlacement()...");
{
  const env = { PATH: "/bin" };
  assertEqual(stackPlacement(0, env), env, "the first repetition runs the program as it starts by itself");
  const shifts = [1, 2, 3, 4].map((r) => Number(/^glibc\.rtld\.optional_static_tls=(\d+)$/.exec(stackPlacement(r, env).GLIBC_TUNABLES)?.[1]) - 512);
  assert(shifts.every((shift) => shift > 0 && shift < 4096 && shift % 64 === 0), `whole cache lines within a page: ${shifts}`);
  const places = [0, ...shifts].sort((a, b) => a - b);
  assert(places.every((place, i) => (places[i + 1] ?? 4096) - place >= 768), `five places far from each other: ${places}`);
  assertEqual(stackPlacement(1, { GLIBC_TUNABLES: "glibc.malloc.arena_max=1" }).GLIBC_TUNABLES, "glibc.malloc.arena_max=1:glibc.rtld.optional_static_tls=1344", "the caller's own tunables stay");
  assertEqual(
    stackPlacement(1, { GLIBC_TUNABLES: "glibc.rtld.optional_static_tls=2048:glibc.malloc.arena_max=1" }).GLIBC_TUNABLES,
    "glibc.rtld.optional_static_tls=2048:glibc.malloc.arena_max=1:glibc.rtld.optional_static_tls=2880",
    "the caller's own size is where the first repetition starts, and the shift adds to it",
  );
  assertEqual(stackPlacement(1, env).PATH, "/bin", "and the rest of the environment");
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
    assertEqual(benchmarkFiles([join(dir, "nested")]).length, 1, "a named directory is searched");
    throws(() => benchmarkFiles([join(dir, "helpers")]), /no benchmark files/, "a helpers/ directory named outright has none, as the runner sees it");
    mkdirSync(join(dir, "empty"));
    throws(() => benchmarkFiles([join(dir, "empty")]), /no benchmark files/, "a selection without benchmark files is refused");
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

// The stand-in runner is a shebang script, which Windows cannot start directly.
if (process.platform !== "win32") {
  console.log("runOnce()...");
  const dir = mkdtempSync(join(tmpdir(), "goccia-bench-ab-test-"));
  try {
    // A stand-in runner: writes the report the test names to --output and exits with its code.
    const fake = (name: string, reportJson: object | null, exitCode: number, stderr = "") => {
      const file = join(dir, name);
      writeFileSync(
        file,
        `#!/usr/bin/env node\nconst out = process.argv.find((a) => a.startsWith("--output=")).slice(9);\n` +
          (reportJson ? `require("fs").writeFileSync(out, ${JSON.stringify(JSON.stringify(reportJson))});\n` : "") +
          (stderr ? `process.stderr.write(${JSON.stringify(stderr)});\n` : "") +
          `process.exit(${exitCode});\n`,
      );
      chmodSync(file, 0o755);
      return file;
    };
    const out = join(dir, "out.json");
    const one = { fileName: "a.js", ok: false, error: null, benchmarks: [{ suite: "s", name: "x", opsPerSec: 0, error: "TypeError: boom" }] };
    const thrown = runOnce(fake("throws", { files: [one], memory: null }, 1), "a.js", out, 10000);
    assertEqual([thrown.exitCode, thrown.fileReport !== null], [1, true], "a benchmark that throws exits 1 with its report");
    assert(thrown.diagnostic.includes("TypeError: boom"), "with empty stderr, the diagnostic is the report's own error");
    // The runner's file error is an object (BuildCLIErrorObjectJSON).
    const fileError = { ...one, error: { type: "BenchmarkError", message: "Benchmark file produced no valid measurements" }, benchmarks: [] };
    const empty = runOnce(fake("empty", { files: [fileError] }, 1), "a.js", out, 10000);
    assert(empty.diagnostic.includes("produced no valid measurements") && !empty.diagnostic.includes("[object Object]"), "a file error object gives its message");
    const split = runOnce(fake("split", { files: [one, one] }, 0), "a.js", out, 10000);
    assert(split.fileReport === null && split.exitCode === null && /2 entries/.test(split.diagnostic), "a source reported as several entries is refused");
    const silent = runOnce(fake("silent", null, 0), "a.js", out, 10000);
    assert(silent.fileReport === null && /exited 0 without/.test(silent.diagnostic), "exit 0 without a report says so");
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

  const cut = mergeRepetitions("benchmarks/a.js", [
    { ...run([bench("x", 0, { error: "boom" })], 10, 1, 1), diagnostic: "boom" },
    { exitCode: null, timedOut: true, fileReport: null, diagnostic: "timed out after 5 ms" },
  ]);
  assertEqual([cut.unmeasured, cut.benchmarks[0].error, cut.benchmarks[0].unmeasured], ["timed out after 5 ms", "boom", undefined], "the reason is the cut-short run's, and a benchmark that threw stays failed");
  const cutClean = mergeRepetitions("benchmarks/a.js", [run([bench("x", 100)]), { exitCode: null, timedOut: true, fileReport: null, diagnostic: "timed out after 5 ms" }]);
  assertEqual(cutClean.benchmarks[0].unmeasured, true, "a benchmark a cut-short run left out is unmeasured");
  const skipped = mergeRepetitions("benchmarks/a.js", [{ exitCode: null, notRun: true, fileReport: null, diagnostic: "not run: the budget was spent" }]);
  assertEqual([skipped.ok, skipped.unmeasured, skipped.benchmarks.length], [false, "not run: the budget was spent", 0], "a file the budget skipped is unmeasured");

  const none = mergeRepetitions("benchmarks/a.js", [{ fileReport: null, diagnostic: "no such file" }]);
  assertEqual([none.ok, none.error, none.benchmarks.length], [false, "no such file", 0], "a file no run measured reports why");

  const full = report([merged], 3);
  assertEqual([full.totalBenchmarks, full.jobCount, full.totalDurationNanoseconds], [2, 1, 20], "report totals");
  const two = report([merged, { ...merged, memory: { gc: { ...merged.memory.gc, peakLiveBytes: 99, collections: 5 } } }], 3);
  assertEqual([two.memory.gc.peakLiveBytes, two.memory.gc.collections, two.memory.gc.allocatedDuringRunBytes], [99, 7, 200], "a pass's memory: peaks are the largest, counts are summed");
  assertEqual(report([none], 1).memory, null, "no memory without a measured file");
  assertEqual(full.protocol.repetitions, 3, "the report records its repetitions");
  assertEqual([full.protocol.layouts, report([merged], 5, 5).protocol.layouts], [1, 5], "and its layouts");
}

// The driver end to end: each stand-in layout reports its own index as its
// throughput, so a build's runs show which layout each repetition ran, and
// notes where glibc was told to start its threads' stacks.
if (process.platform !== "win32") {
  console.log("benchmark-ab.js over layouts...");
  const dir = mkdtempSync(join(tmpdir(), "goccia-bench-ab-test-"));
  try {
    const layout = (name: string, ops: number) => {
      const file = join(dir, name);
      writeFileSync(
        file,
        `#!/usr/bin/env node\nconst out = process.argv.find((a) => a.startsWith("--output=")).slice(9);\n` +
          `const b = { suite: "s", name: "x", opsPerSec: ${ops} };\n` +
          `require("fs").appendFileSync(${JSON.stringify(join(dir, `${name.replace(/\d$/, "")}.stacks`))}, (process.env.GLIBC_TUNABLES ?? "") + "\\n");\n` +
          `require("fs").writeFileSync(out, JSON.stringify({ files: [{ fileName: process.argv[2], ok: true, benchmarks: [b], timing: { total_ns: 1 } }] }));\n`,
      );
      chmodSync(file, 0o755);
      return file;
    };
    const benchFile = join(dir, "a.js");
    writeFileSync(benchFile, "");
    const args = [join(import.meta.dir, "benchmark-ab.js")];
    for (const i of [1, 2, 3]) args.push("--baseline", layout(`main${i}`, i), "--candidate", layout(`pr${i}`, 10 * i));
    args.push("--baseline-output", join(dir, "main.json"), "--candidate-output", join(dir, "pr.json"), "--repetitions", "5", benchFile);
    const proc = spawnSync(["node", ...args]);
    assertEqual(proc.exitCode, 0, `the driver runs the layouts: ${proc.stderr.toString()}`);
    const runs = (file: string) => JSON.parse(require("fs").readFileSync(join(dir, file), "utf8")).files[0].benchmarks[0].repetitionOpsPerSec;
    assertEqual(runs("main.json"), [1, 2, 3, 1, 2], "main's repetitions run its layouts in turn");
    assertEqual(runs("pr.json"), [10, 20, 30, 10, 20], "and the PR's, repetition r on layout r of both");
    assertEqual(JSON.parse(require("fs").readFileSync(join(dir, "pr.json"), "utf8")).protocol.layouts, 3, "the report records the layouts");
    const stacks = (build: string) => require("fs").readFileSync(join(dir, `${build}.stacks`), "utf8").trimEnd().split("\n");
    assertEqual(new Set(stacks("main")).size, 5, "each repetition starts its stack at another place");
    assertEqual(stacks("pr"), stacks("main"), "the same one for both builds");
    const fewer = spawnSync(["node", ...args.slice(0, -3), "--repetitions", "1", benchFile]);
    assertEqual(fewer.exitCode, 0, `one repetition over three layouts runs: ${fewer.stderr.toString()}`);
    assertEqual(JSON.parse(require("fs").readFileSync(join(dir, "pr.json"), "utf8")).protocol.layouts, 1, "and records the one layout it ran");
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

console.log(`\nbenchmark-ab: ${passed} assertions passed.`);
