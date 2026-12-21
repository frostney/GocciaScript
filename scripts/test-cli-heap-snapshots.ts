#!/usr/bin/env bun
import { mkdtempSync, readFileSync, rmSync, statSync, utimesSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { FUZZHARNESS, TESTRUNNER } from "./test-cli/binaries";
import { recordSpawned, spawnSync } from "./test-cli/spawn";

// Each accepted root must restore into a fresh engine. Module records are not
// written: the restore compiles the entry's imported module without evaluating
// it, and the closures carry the module bindings they use.
const modules = spawnSync([
  TESTRUNNER, "-P", "tests/language/modules/heap-snapshot-round-trip.js",
  "--heap-snapshots", "--silent", "--no-progress", "--output=json",
], { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
if (modules.exitCode !== 0 || JSON.parse(modules.stdout.toString()).ok !== true)
  throw new Error(`Module round trip failed: ${modules.stderr}`);
if (!/Heap snapshots: observations=2 objects=2 passed=2 refused=0 failed=0/.test(
  modules.stderr.toString(),
))
  throw new Error(`Unexpected module round-trip counts: ${modules.stderr}`);

// Touch the imported file only after its first load, then acknowledge the
// request. This forces a same-content reload without sleeps or guest host-module
// imports (host-module records intentionally refuse snapshots).
const reloadDir = mkdtempSync(join(tmpdir(), "goccia-snapshot-reload-"));
const reloadModule = join(reloadDir, "state.js");
writeFileSync(reloadModule, "export const state = { value: 42 }; export const readState = () => state.value;\n");
const reloadServer = Bun.serve({
  hostname: "127.0.0.1", port: 0,
  fetch() {
    const stat = statSync(reloadModule);
    utimesSync(reloadModule, stat.atime, new Date(stat.mtimeMs + 2000));
    return new Response("touched");
  },
});
try {
  const entry = join(reloadDir, "reload.test.js");
  writeFileSync(entry, `
import { readState } from "./state.js";
test("same-content module reload round trips", async () => {
  const before = readState;
  await fetch("http://127.0.0.1:${reloadServer.port}/touch");
  const current = await import("./state.js");
  expect(current.readState === before).toBe(false);
  const root = { state: current.state, readState: current.readState };
  expect(root).toBe(root);
});
`);
  const command = [
    TESTRUNNER, "-P", entry, "--allow-net=127.0.0.1", "--heap-snapshots",
    "--silent", "--no-progress", "--output=json",
  ];
  const proc = Bun.spawn(command, { stdout: "pipe", stderr: "pipe" });
  const timer = setTimeout(() => proc.kill(), 120_000);
  try {
    const [exitCode, stdout, stderr] = await Promise.all([
      proc.exited, new Response(proc.stdout).text(), new Response(proc.stderr).text(),
    ]);
    recordSpawned(command, proc, stdout, stderr);
    if (exitCode !== 0 || JSON.parse(stdout).ok !== true ||
        !/Heap snapshots: observations=1 objects=1 passed=1 refused=0 failed=0/.test(stderr))
      throw new Error(`Same-content reload round trip failed: ${exitCode} ${stderr} ${stdout}`);
  } finally {
    clearTimeout(timer);
  }
} finally {
  reloadServer.stop(true);
  rmSync(reloadDir, { recursive: true, force: true });
}

const body = `
test("observed objects", () => {
  const shared = { value: 1 };
  const object = { a: shared, b: shared, list: [1, , undefined, -0] };
  object.self = object;
  expect(object).toBe(object);
  expect(object).toBe(object);
  object.final = 42;
  expect(new Map()).toBeInstanceOf(Map);
  expect(new ArrayBuffer(1)).toBeInstanceOf(ArrayBuffer);
  expect(1).toBe(1);
});
`;

for (const moduleOnly of [false, true]) {
  const source = moduleOnly
    ? 'import { test, expect } from "goccia:test";\n' + body
    : body;
  const result = spawnSync([
    TESTRUNNER, "-P", "--heap-snapshots", "--jobs=2", "--silent",
    "--no-progress", "--output=json",
    ...(moduleOnly ? ["--no-vitest-compat", "--source-type=module"] : []), "-",
  ], {
    stdin: new TextEncoder().encode(source), stdout: "pipe", stderr: "pipe",
    timeout: 120_000,
  });
  const report = JSON.parse(result.stdout.toString());
  const diagnostics = result.stderr.toString();
  if (result.exitCode !== 0 || report.ok !== true || report.jobCount !== 1)
    throw new Error(`Round-trip CLI failed: ${result.exitCode} ${diagnostics}`);
  if (!/Heap snapshots: observations=4 objects=3 passed=1 refused=2 failed=0/.test(diagnostics))
    throw new Error(`Unexpected round-trip counts: ${diagnostics}`);
  const refusals = diagnostics.split(/\r?\n/)
    .filter((line) => line.startsWith("Heap snapshot refusal:"));
  const expectedRefusals = [
    "Heap snapshot refusal: 1 no snapshot codec for TGocciaArrayBufferValue",
    "Heap snapshot refusal: 1 no snapshot codec for TGocciaMapValue",
  ];
  if (JSON.stringify(refusals) !== JSON.stringify(expectedRefusals))
    throw new Error(`Unexpected refusal counts or order: ${diagnostics}`);
}
const collected = spawnSync([
  TESTRUNNER, "-P", "tests/built-ins/Promise/try.js",
  "tests/built-ins/Function/constructor/scope.js",
  "tests/language/classes/static-prototype-field-throws.js", "--heap-snapshots",
  "--silent", "--no-progress", "--output=json",
], { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
if (collected.exitCode !== 0 || JSON.parse(collected.stdout.toString()).ok !== true)
  throw new Error(`GC, dynamic-function or class-template round trip failed: ${collected.stderr}`);
// A snapshot whose value slot names an internal cell (a value array, an
// upvalue, an accessor) used to restore, and String() of it then converted
// that cell forever without polling the deadline: the fuzz job's hangs. Every
// one-bit change of a stretch of a seed that holds such references must be
// refused or restored and exercised under the harness's own limits.
//
// What is checked is work, not time. A value array's capacity, once read from
// the input, let a one-bit change of a 318-byte seed allocate 128 MB: 0.16 s
// on a Linux host, 6.5 s on a macOS CI runner short of memory. The harness's
// limits bound the program it runs, not what the reader allocates, so the
// harness reports that (--verbose), and it must follow the input's size: at
// most HEAP_BYTES_PER_INPUT_BYTE heap bytes per input byte (the seeds' own
// restores take under 2). The untouched seed must restore first, so a sweep
// that refuses every change cannot pass without reaching the cells.
//
// The harness runs with --no-deadline: its instruction, frame and memory
// limits hold, but not its 1 s wall deadline, which a stalled runner could
// pass before or after the restore. A run that does not end by itself, such
// as native code that never polls those limits, is still running at HANG_MS
// and fails; a run that ends under them takes milliseconds. After MAX_HANGS
// hangs the sweep stops, so a regression that hangs every change fails in
// minutes rather than hours.
{
  const HEAP_BYTES_PER_INPUT_BYTE = 16;
  const HANG_MS = 30_000;
  const MAX_HANGS = 3;
  const WORK = /restore allocated (\d+) heap bytes for (\d+) input bytes/;
  // One restore: its stderr, a failure's description when it failed, and
  // whether it was still running at HANG_MS.
  const restore = (file: string): { failure?: string; hung: boolean; stderr: string } => {
    const run = spawnSync([FUZZHARNESS, "--verbose", "--no-deadline", "--heap-snapshot", file], { stdout: "pipe", stderr: "pipe", timeout: HANG_MS });
    const stderr = run.stderr.toString();
    const hung = run.exitedDueToTimeout === true;
    if (hung) return { failure: `still running after ${HANG_MS} ms`, hung, stderr };
    if (run.exitCode === null) return { failure: `killed by ${run.signalCode}: ${stderr}`, hung, stderr };
    if (run.exitCode !== 0) return { failure: `exit ${run.exitCode}: ${stderr}`, hung, stderr };
    const work = WORK.exec(stderr);
    if (work === null) return { failure: `the reader did not return: ${stderr}`, hung, stderr };
    if (Number(work[1]) > HEAP_BYTES_PER_INPUT_BYTE * Number(work[2]))
      return { failure: `the restore allocated ${work[1]} heap bytes for ${work[2]} input bytes`, hung, stderr };
    return { hung, stderr };
  };
  const dir = mkdtempSync(join(tmpdir(), "goccia-snapshot-flips-"));
  try {
    const seeds = spawnSync([FUZZHARNESS, "--no-deadline", "--write-heap-snapshot-seeds", dir], { stdout: "pipe", stderr: "pipe", timeout: 120_000 });
    if (seeds.exitCode !== 0) throw new Error(`Writing the heap snapshot seeds failed: ${seeds.stderr}`);
    const seedFile = join(dir, "heap-snapshot-1.ghsn");
    const untouched = restore(seedFile);
    if (untouched.failure !== undefined || !/^\[heap-snapshot\] completed\r?$/m.test(untouched.stderr))
      throw new Error(`The untouched heap snapshot seed did not restore: ${untouched.failure ?? untouched.stderr}`);
    const seed = readFileSync(seedFile);
    const mutant = join(dir, "mutant.ghsn");
    const failures: string[] = [];
    let hangs = 0;
    for (let pos = 150; pos < Math.min(seed.length, 260) && hangs < MAX_HANGS; pos++) {
      for (let bit = 0; bit < 8 && hangs < MAX_HANGS; bit++) {
        const bytes = Buffer.from(seed);
        bytes[pos] ^= 1 << bit;
        writeFileSync(mutant, bytes);
        const { failure, hung } = restore(mutant);
        if (failure === undefined) continue;
        failures.push(`byte ${pos} bit ${bit}: ${failure}`);
        if (hung) hangs++;
      }
    }
    if (failures.length > 0) throw new Error(`One-bit changes of a heap snapshot seed hang, fail or overallocate:\n${failures.join("\n")}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}
console.log("Heap snapshot CLI: module, global and module-only expectations passed");
