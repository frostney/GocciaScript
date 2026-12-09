#!/usr/bin/env bun
/**
 * test-cli-apps.ts
 *
 * App-specific features: GocciaRunner (JSON output, --global/--globals,
 * JavaScript host environments, coverage, source maps; and its sandbox mode:
 * copied inputs, sandbox fs, shell, nested execution, diffs, write-back, the
 * config `sandbox` section), GocciaScriptLoaderBare (core-engine-only
 * stdin/file execution, CLI print, and runtime-global absence), GocciaBundler
 * (compile, roundtrip, stdin, directory, .gbc rejection, source maps),
 * GocciaBenchmarkRunner (file, stdin, microbench API), GocciaREPL (banner,
 * evaluation, ASI, error recovery, uncaught throws).
 *
 * Usage: bun run scripts/test-cli-apps.ts [--section=<text>]... [--list]
 *
 *   --section=<text>  Run only the sections whose name contains <text>,
 *                     ignoring case. Repeat it to run every section any of
 *                     the texts matches. A text that matches no section
 *                     fails the run.
 *   --list            Print the section names, in run order, and run none.
 *
 * With no option every section runs. Each check sits in a section() call,
 * so a selection runs only what it names and needs only the binaries those
 * sections start.
 */

import { $ } from "bun";
import {
  writeFileSync,
  readFileSync,
  existsSync,
  mkdirSync,
  realpathSync,
  chmodSync,
  rmSync,
  symlinkSync,
  readdirSync,
  renameSync,
  unlinkSync,
} from "fs";
import { dirname, join, resolve, sep } from "path";
import { fileURLToPath } from "url";
import {
  RUNNER,
  BARE,
  REPL,
  TESTRUNNER,
  TEST262RUNNER,
  BUNDLER,
  BENCHRUNNER,
  FUZZHARNESS,
} from "./test-cli/binaries";
import { containsLine, normalizeLineEndings, runLoaderJson } from "./test-cli/assertions";
import { ASCII_LOCALE } from "./test-cli/host-paths";
import { verifySandboxFileEncoding } from "./test-cli-output-encoding";
import { makeTmpFactory, clean } from "./test-cli/tmpdir";
import { parseSectionArgs, SectionRunner } from "./test-cli/sections";
import { runWithPeakRss, assertPeakRssBelow } from "./test-cli/rss";
import { verifyAllocationProfiles, verifyArrowProbeBound, verifyCompileCounterGrowth, verifyCompileProfiles, verifyDirectoryProfiles, verifyModuleProfiles, verifyRecursiveTotals, verifyTypeArgumentProbeBound } from "./test-cli-profiling";
import { verifyAotModules } from "./test-cli-aot";
import { verifyBundlerLayout } from "./test-cli-bundler-layout";
import { verifyBundlerReproducibility, verifyBundlerPrivateIsolation } from "./test-cli-bundler-reproducibility";

import { verifyTestSummary } from "./test-cli-test-summary";

const makeTmp = makeTmpFactory("goccia-apps-");
// The runner reports canonical host paths. On Windows the temp directory's
// own spelling can be the 8.3 short form (RUNNER~1), so sandbox-mode tests
// build their expected paths from the long, native form.
const makeNativeTmp = (): string => realpathSync.native(makeTmp());

/**
 * A sandbox layout written to the host, for GocciaRunner's sandbox mode to
 * copy in: each file lands under `<tmp>/<name>` at its sandbox path, so
 * `--copy <tree>=/` reproduces the layout at the sandbox root. Paths may be
 * written Windows-style (`\main.js`); they are stored with `/`. Returns the
 * tree's host path.
 */
type SandboxTreeFile = { path: string; text: string } | { path: string; base64: string };

function writeSandboxTree(
  tmp: string,
  files: SandboxTreeFile[] | Record<string, string>,
  name = "tree",
): string {
  const tree = join(tmp, name);
  mkdirSync(tree, { recursive: true });
  const entries: SandboxTreeFile[] = Array.isArray(files)
    ? files
    : Object.entries(files).map(([path, text]) => ({ path, text }));
  for (const file of entries) {
    const relative = file.path.replace(/\\/g, "/").replace(/^\/+/, "");
    const target = join(tree, ...relative.split("/"));
    mkdirSync(dirname(target), { recursive: true });
    writeFileSync(target, "base64" in file ? Buffer.from(file.base64, "base64") : file.text);
  }
  return tree;
}

const USAGE = "Usage: bun run scripts/test-cli-apps.ts [--section=<text>]... [--list]";
const sectionOptions = parseSectionArgs(process.argv.slice(2));
if ("error" in sectionOptions) {
  console.error(`${sectionOptions.error}\n${USAGE}`);
  process.exit(2);
}
const sections = new SectionRunner(sectionOptions);

/** Runs one named section; see SectionRunner in scripts/test-cli/sections.ts. */
const section = (name: string, body: () => Promise<void> | void): Promise<void> =>
  sections.section(name, body);


/**
 * Re-key a coverage report by basename.
 *
 * Report keys are canonical coverage paths: repo-relative when the file sits
 * under a repository root, absolute otherwise, always with '/' separators. A
 * test that knows only the native path it passed on the command line cannot
 * reconstruct that key — on Windows the separators differ, and whether the
 * key is relative depends on where the temp directory happens to live. The
 * basename is the one part both spellings agree on. Splitting on both
 * separators keeps the helper honest if a key ever reaches it unnormalized.
 *
 * Basenames are only unique because every fixture in this file gives its
 * sources distinct names. Nothing enforces that, so a later test adding
 * `helpers/shared.js` next to `shared.js` would land both on one key and every
 * assertion after it would silently read whichever the report happened to list
 * last — a passing test measuring the wrong file. Collisions therefore throw
 * here rather than resolving arbitrarily.
 *
 * Null-prototype maps with own-property checks, not `in` on a plain object: a
 * source named `constructor` or `toString` would otherwise inherit a truthy
 * hit and be reported as a collision that never happened, and a `__proto__`
 * key assigned onto a plain object sets the prototype instead of an entry.
 */
function readCoverageByBasename(path: string): Record<string, any> {
  const raw = JSON.parse(readFileSync(path, "utf-8"));
  const byBasename: Record<string, any> = Object.create(null);
  const sources: Record<string, string> = Object.create(null);
  for (const [file, entry] of Object.entries(raw)) {
    const basename = file.split(/[\\/]/).pop() as string;
    if (Object.hasOwn(byBasename, basename)) {
      throw new Error(
        `Coverage report ${path} has two files named ${basename} ` +
          `(${sources[basename]} and ${file}); this helper keys by basename, ` +
          `so give the fixtures distinct names or match on the full key.`,
      );
    }
    byBasename[basename] = entry;
    sources[basename] = file;
  }
  return byBasename;
}

function coverageEntryFor(reportPath: string, sourcePath: string): any {
  const basename = sourcePath.split(/[\\/]/).pop() as string;
  return readCoverageByBasename(reportPath)[basename];
}

const MICROBENCH_MODULE_IMPORT = 'import { bench, group } from "goccia:microbench";';

function microbenchModule(lines: string[]): string {
  return [MICROBENCH_MODULE_IMPORT, ...lines, ""].join("\n");
}

function microbenchModuleWithExports(exports: string, lines: string[]): string {
  return [`import { ${exports} } from "goccia:microbench";`, ...lines, ""].join("\n");
}

async function withFetchTestServer(
  callback: (baseUrl: string) => void | Promise<void>,
): Promise<void> {
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    fetch(request) {
      if (request.method === "HEAD")
        return new Response(null, { status: 200 });
      return new Response("ok", { status: 200 });
    },
  });
  try {
    await callback(`http://127.0.0.1:${server.port}`);
  } finally {
    server.stop(true);
  }
}

async function runLoaderJsonAsync(
  source: string,
  extraArgs?: string[],
  opts?: { timeout?: number },
): Promise<{ exitCode: number | null; json: any; stderr: string }> {
  const hasOutputFlag = extraArgs?.some((a) => a.startsWith("--output="));
  const proc = Bun.spawn(
    [
      RUNNER,
      ...(hasOutputFlag ? [] : ["--output=json"]),
      ...(extraArgs ?? []),
    ],
    {
      stdin: "pipe",
      stdout: "pipe",
      stderr: "pipe",
    },
  );
  proc.stdin.write(source);
  proc.stdin.end();

  let timeout: ReturnType<typeof setTimeout> | undefined;
  if (opts?.timeout != null)
    timeout = setTimeout(() => proc.kill(), opts.timeout);
  try {
    const [exitCode, stdout, stderr] = await Promise.all([
      proc.exited,
      new Response(proc.stdout).text(),
      new Response(proc.stderr).text(),
    ]);
    let json: any;
    try {
      json = JSON.parse(stdout);
    } catch (e: any) {
      throw new Error(
        `runLoaderJsonAsync: failed to parse JSON (exitCode=${exitCode}): ${e.message}\nstderr: ${stderr}\nstdout: ${stdout}`,
      );
    }
    return { exitCode, json, stderr };
  } finally {
    if (timeout !== undefined)
      clearTimeout(timeout);
  }
}

function assertValidSourceMap(path: string): void {
  const raw = readFileSync(path, "utf-8");
  const map = JSON.parse(raw);
  if (map.version !== 3) throw new Error(`Source map version should be 3, got ${map.version}`);
  if (!Array.isArray(map.sources) || map.sources.length === 0) throw new Error("Source map should have non-empty sources");
  if (typeof map.mappings !== "string" || map.mappings.length === 0) throw new Error("Source map should have non-empty mappings");
}

function readJsonLines(path: string): any[] {
  return readFileSync(path, "utf-8")
    .split(/\r?\n/)
    .filter(Boolean)
    .map((line) => JSON.parse(line));
}

/**
 * Reads a capability audit log. Every root engine reports its effective
 * capability set once, before any other event (ADR 0122); this checks that
 * event and returns the ones after it.
 */
function readCapabilityEvents(path: string): { effective: any[]; events: any[] } {
  const all = readJsonLines(path);
  const effective = all.filter((event) => event.kind === "capabilities.effective");
  if (all.length === 0 || all[0].kind !== "capabilities.effective")
    throw new Error(`Audit log should open with capabilities.effective: ${JSON.stringify(all)}`);
  for (const event of effective) {
    if (event.decision !== "allow" || typeof JSON.parse(event.subject).layers !== "object")
      throw new Error(`capabilities.effective should carry the set as JSON: ${JSON.stringify(event)}`);
  }
  return { effective, events: all.filter((event) => event.kind !== "capabilities.effective") };
}

function assertCommonJsonReport(json: any, label: string, expectedFileCount: number): void {
  if (json.fileName !== undefined) throw new Error(`${label} top-level fileName should be omitted`);
  if (typeof json.build?.version !== "string") throw new Error(`${label} build.version should be present`);
  if (typeof json.build?.date !== "string") throw new Error(`${label} build.date should be present`);
  if (typeof json.stdout !== "string") throw new Error(`${label} stdout should always be present`);
  if (typeof json.stderr !== "string") throw new Error(`${label} stderr should always be present`);
  if (!Array.isArray(json.output)) throw new Error(`${label} output should be an array`);
  if (!Array.isArray(json.files)) throw new Error(`${label} files should be an array`);
  if (json.files.length !== expectedFileCount) throw new Error(`${label} files length should be ${expectedFileCount}, got ${json.files.length}`);
  if (typeof json.timing?.total_ns !== "number") throw new Error(`${label} top-level timing.total_ns should be present`);
  if ("total_ms" in json.timing) throw new Error(`${label} top-level timing should not include millisecond fields`);
  if (typeof json.memory?.gc?.liveBytes !== "number") throw new Error(`${label} top-level memory.gc.liveBytes should be present`);
  if (typeof json.memory?.heap?.endAllocatedBytes !== "number") throw new Error(`${label} top-level memory.heap.endAllocatedBytes should be present`);
  if (typeof json.workers?.used !== "number") throw new Error(`${label} workers.used should be present`);
  if (typeof json.workers?.available !== "number") throw new Error(`${label} workers.available should be present`);
}

function assertCommonJsonFile(file: any, label: string, fileName: string, ok = true): void {
  if (file?.fileName !== fileName) throw new Error(`${label} fileName mismatch: ${file?.fileName}`);
  if ("file" in file) throw new Error(`${label} per-file should not include duplicate "file" alias`);
  if (file?.ok !== ok) throw new Error(`${label} ok should be ${ok}, got ${file?.ok}`);
  if (typeof file?.stdout !== "string") throw new Error(`${label} stdout should always be present`);
  if (typeof file?.stderr !== "string") throw new Error(`${label} stderr should always be present`);
  if (!Array.isArray(file?.output)) throw new Error(`${label} output should be an array`);
  if (typeof file?.timing?.total_ns !== "number") throw new Error(`${label} timing.total_ns should be present`);
  if ("total_ms" in file.timing) throw new Error(`${label} timing should not include millisecond fields`);
  if (ok && file.error !== null) throw new Error(`${label} error should be null`);
}

function assertPreservesBodyFailure(outputPath: string, label: string): void {
  const json = JSON.parse(readFileSync(outputPath, "utf-8"));
  const message = json.files?.[0]?.benchmarks?.[0]?.error;
  if (typeof message !== "string" || !message.includes("body failure") || message.includes("cleanup failure"))
    throw new Error(`${label} should preserve body failure, got ${JSON.stringify(message)}`);
}

// ============================================================================
// GocciaRunner
// ============================================================================

// -- JSON output ----------------------------------------------------------------

await section("Loader: JSON output...", async () => {
  const { json } = runLoaderJson("console.log('hi'); 2 + 2;\n");
  const file = json.files?.[0];
  if (json.ok !== true) throw new Error(`JSON ok should be true, got ${json.ok}`);
  if (json.fileName !== undefined) throw new Error(`JSON fileName should only be present per-file, got ${json.fileName}`);
  if (file?.result !== 4) throw new Error(`JSON file result should be 4, got ${file?.result}`);
  if (file?.fileName !== "<stdin>") throw new Error(`JSON fileName should be <stdin>, got ${file?.fileName}`);
  if (!json.output?.includes("hi")) throw new Error(`JSON output should contain "hi"`);
  if (!json.stdout?.includes("hi")) throw new Error(`JSON stdout should contain "hi"`);
  if (typeof json.stderr !== "string") throw new Error("JSON stderr should always be present");
  if (typeof json.build?.version !== "string") throw new Error("JSON build.version should be present");
  if (typeof json.build?.date !== "string") throw new Error("JSON build.date should be present");
  if (typeof json.memory?.gc?.liveBytes !== "number") throw new Error("JSON memory.gc.liveBytes should be present");
  if (typeof json.memory?.gc?.allocatedDuringRunBytes !== "number") throw new Error("JSON memory.gc.allocatedDuringRunBytes should be present");
  if (typeof json.memory?.gc?.limitBytes !== "number") throw new Error("JSON memory.gc.limitBytes should be present");
  if (typeof json.memory?.gc?.peakLiveBytes !== "number") throw new Error("JSON memory.gc.peakLiveBytes should be present");
  if ("maxBytes" in json.memory.gc) throw new Error("JSON memory.gc.maxBytes should not be present; use limitBytes");
  if (typeof json.memory?.heap?.endAllocatedBytes !== "number") throw new Error("JSON memory.heap.endAllocatedBytes should be present");
  if (typeof json.workers?.used !== "number") throw new Error("JSON workers.used should be present");
  if (typeof json.timing?.total_ns !== "number") throw new Error("JSON timing.total_ns should be present");
  if ("total_ms" in json.timing) throw new Error("JSON timing should not include millisecond fields");
  if (typeof file?.timing?.total_ns !== "number") throw new Error("JSON per-file timing.total_ns should be present");
  if ("total_ms" in file.timing) throw new Error("JSON per-file timing should not include millisecond fields");
});

await section("Loader: TypedArray.from roots mapper during iterator GC...", async () => {
  const source = `
let i = 0;
const iterable = {
  [Symbol.iterator]() {
    return {
      next() {
        i++;
        Goccia.gc();
        if (i > 2) return { done: true };
        return { done: false, value: { value: i } };
      }
    };
  }
};
const ta = Uint8Array.from(
  iterable,
  ({ mapper(item) { return item.value + this.offset; } }).mapper,
  { offset: 0 },
);
ta[0] * 10 + ta[1];
`;
  const { exitCode, json, stderr } = runLoaderJson(source);
  if (exitCode !== 0) throw new Error(`TypedArray.from GC repro exited ${exitCode}: ${stderr}`);
  const result = json.files?.[0]?.result;
  if (result !== 12) throw new Error(`TypedArray.from GC repro expected 12, got ${result}`);
});

await section("Loader: JSON undefined result...", async () => {
  const { json } = runLoaderJson("undefined;\n");
  if (json.ok !== true) throw new Error(`JSON undefined run should succeed, got ${json.ok}`);
  if (json.files?.[0]?.error !== null) throw new Error("JSON undefined result should not imply an error");
  if (json.files?.[0]?.result !== null) throw new Error(`JSON undefined result should serialize as null, got ${json.files?.[0]?.result}`);
});

await section("Loader: JSON stdout/stderr split...", async () => {
  const { json } = runLoaderJson("console.log('out'); console.error('err'); 1;\n");
  if (!json.stdout?.includes("out")) throw new Error(`JSON stdout should contain "out", got ${json.stdout}`);
  if (!json.stderr?.includes("err")) throw new Error(`JSON stderr should contain "err", got ${json.stderr}`);
  if (!json.output?.includes("out") || !json.output?.includes("Error: err")) {
    throw new Error(`JSON output should include both streams, got ${json.output}`);
  }
});

await section("Loader: JSON multi-file structure...", async () => {
  const tmp = makeTmp();
  try {
    const first = join(tmp, "first.js");
    const second = join(tmp, "second.js");
    writeFileSync(first, "console.log('first out'); 11;\n");
    writeFileSync(second, "console.error('second err'); 22;\n");

    const proc = Bun.spawnSync([RUNNER, "--output=json", "--jobs=2", first, second], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Loader multi-file JSON exited ${proc.exitCode}: ${proc.stderr.toString()}`);

    const json = JSON.parse(proc.stdout.toString());
    assertCommonJsonReport(json, "Loader multi-file JSON", 2);
    if (json.ok !== true) throw new Error(`Loader multi-file top-level ok should be true, got ${json.ok}`);
    if (json.error !== null) throw new Error("Loader multi-file top-level error should be null");
    if (!json.stdout.includes("first out")) throw new Error(`Loader multi-file stdout should include first file output, got ${json.stdout}`);
    if (!json.stderr.includes("second err")) throw new Error(`Loader multi-file stderr should include second file error output, got ${json.stderr}`);
    if (!json.output.includes("first out") || !json.output.includes("Error: second err"))
      throw new Error(`Loader multi-file output should include both streams, got ${json.output}`);
    if (json.workers.used !== 2) throw new Error(`Loader multi-file workers.used should be 2, got ${json.workers.used}`);

    assertCommonJsonFile(json.files[0], "Loader first file", first);
    assertCommonJsonFile(json.files[1], "Loader second file", second);
    if (json.files[0].result !== 11) throw new Error(`Loader first result should be 11, got ${json.files[0].result}`);
    if (json.files[1].result !== 22) throw new Error(`Loader second result should be 22, got ${json.files[1].result}`);
    if (!json.files[0].output.includes("first out")) throw new Error(`Loader first file output mismatch: ${json.files[0].output}`);
    if (!json.files[1].stderr.includes("second err")) throw new Error(`Loader second file stderr mismatch: ${json.files[1].stderr}`);
    if (typeof json.files[0].memory?.gc?.liveBytes !== "number")
      throw new Error("Loader first file worker memory should be present");
    if (typeof json.files[1].memory?.gc?.liveBytes !== "number")
      throw new Error("Loader second file worker memory should be present");
    if (json.memory.gc.allocatedDuringRunBytes <= 0)
      throw new Error("Loader multi-file top-level memory should include worker GC allocations");
    if (json.memory.gc.liveBytes > json.memory.gc.limitBytes * (json.workers.used + 1))
      throw new Error("Loader multi-file top-level live memory should not double-count per-file worker snapshots");
  } finally {
    clean(tmp);
  }
});

await section("Loader: JSON source-load failure stays per-file...", async () => {
  const tmp = makeTmp();
  try {
    const unreadable = join(tmp, "unreadable.js");
    const valid = join(tmp, "valid.js");
    writeFileSync(unreadable, "1;\n");
    writeFileSync(valid, "2 + 2;\n");
    if (process.platform !== "win32") {
      chmodSync(unreadable, 0o000);
      const proc = Bun.spawnSync([RUNNER, "--output=json", "--jobs=1", unreadable, valid], {
        stdout: "pipe",
        stderr: "pipe",
      });
      chmodSync(unreadable, 0o600);
      if (proc.exitCode === 0) throw new Error("Unreadable source file should fail the run");
      const json = JSON.parse(proc.stdout.toString());
      const unreadableFile = json.files?.[0];
      const validFile = json.files?.[1];
      if (json.ok !== false) throw new Error(`Unreadable source JSON run should fail, got ${json.ok}`);
      if (unreadableFile?.ok !== false) throw new Error(`Unreadable source file should be marked failed, got ${unreadableFile?.ok}`);
      if (unreadableFile?.fileName !== unreadable) throw new Error(`Unreadable source fileName mismatch: ${unreadableFile?.fileName}`);
      if (typeof unreadableFile?.error?.message !== "string") throw new Error("Unreadable source file should include shared error object");
      if (validFile?.ok !== true || validFile?.result !== 4) throw new Error("Valid file should still run after unreadable source file");
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: compact-json omits build, memory, stdout, stderr...", async () => {
  const { exitCode, json, stderr } = runLoaderJson("console.log('hi'); console.error('warn'); 2 + 2;\n", ["--output=compact-json"]);
  if (exitCode !== 0) throw new Error(`compact-json exited ${exitCode}: ${stderr}`);
  if ("build" in json) throw new Error("compact-json should omit top-level build");
  if ("memory" in json) throw new Error("compact-json should omit top-level memory");
  if ("stdout" in json) throw new Error("compact-json should omit top-level stdout");
  if ("stderr" in json) throw new Error("compact-json should omit top-level stderr");
  if (json.ok !== true) throw new Error(`compact-json ok should be true, got ${json.ok}`);
  if (!Array.isArray(json.output)) throw new Error("compact-json output should be an array");
  if (!json.output.includes("hi") || !json.output.includes("Error: warn")) {
    throw new Error(`compact-json output should preserve normalized lines, got ${JSON.stringify(json.output)}`);
  }
  if (json.error !== null) throw new Error("compact-json error should be null");
  if (typeof json.timing?.total_ns !== "number") throw new Error("compact-json timing should be present");
  if (typeof json.workers?.used !== "number") throw new Error("compact-json workers should be present");
  if (!Array.isArray(json.files) || json.files.length !== 1) throw new Error("compact-json files should have one entry");
  const file = json.files[0];
  if ("memory" in file) throw new Error("compact-json per-file memory should be omitted");
  if ("stdout" in file) throw new Error("compact-json per-file stdout should be omitted");
  if ("stderr" in file) throw new Error("compact-json per-file stderr should be omitted");
  if ("file" in file) throw new Error("compact-json per-file should not include duplicate \"file\" alias");
  if (file.fileName !== "<stdin>") throw new Error(`compact-json fileName should be <stdin>, got ${file.fileName}`);
  if (file.result !== 4) throw new Error(`compact-json file result should be 4, got ${file.result}`);
  if (typeof file.timing?.total_ns !== "number") throw new Error("compact-json per-file timing should be present");
});

await section("Loader: output keeps an empty last console line...", async () => {
  // One element per console line, empty lines included, at the top level and
  // in files[] alike.
  const cases: { source: string; expected: string[] }[] = [
    { source: 'console.log("a"); console.log("");\n', expected: ["a", ""] },
    { source: 'console.log("a"); console.log(""); console.log("");\n', expected: ["a", "", ""] },
    { source: 'console.log("a"); console.log(""); console.log("b");\n', expected: ["a", "", "b"] },
    { source: 'console.log("");\n', expected: [""] },
    { source: 'console.log("a\\n");\n', expected: ["a", ""] },
    { source: "const quiet = 1;\n", expected: [] },
  ];
  for (const format of ["json", "compact-json"]) {
    for (const { source, expected } of cases) {
      const { exitCode, json, stderr } = runLoaderJson(source, [`--output=${format}`]);
      const label = `${format} ${JSON.stringify(source.trim())}`;
      if (exitCode !== 0) throw new Error(`${label} exited ${exitCode}: ${stderr}`);
      if (JSON.stringify(json.output) !== JSON.stringify(expected))
        throw new Error(`${label} output should be ${JSON.stringify(expected)}, got ${JSON.stringify(json.output)}`);
      if (JSON.stringify(json.files?.[0]?.output) !== JSON.stringify(expected))
        throw new Error(`${label} files[0].output should be ${JSON.stringify(expected)}, got ${JSON.stringify(json.files?.[0]?.output)}`);
    }
  }
});

await section("Loader: compact-json error path omits build, memory, stdout, stderr...", async () => {
  const { exitCode, json } = runLoaderJson("throw new Error('boom');\n", ["--output=compact-json"]);
  if (exitCode === 0) throw new Error("compact-json error path should set non-zero exit code");
  if ("build" in json) throw new Error("compact-json error should omit top-level build");
  if ("memory" in json) throw new Error("compact-json error should omit top-level memory");
  if ("stdout" in json) throw new Error("compact-json error should omit top-level stdout");
  if ("stderr" in json) throw new Error("compact-json error should omit top-level stderr");
  if (json.ok !== false) throw new Error(`compact-json error ok should be false, got ${json.ok}`);
  if (json.error?.type !== "Error") throw new Error(`compact-json error type should be Error, got ${json.error?.type}`);
  if (json.error?.message !== "boom") throw new Error(`compact-json error message should be boom, got ${json.error?.message}`);
  const file = json.files?.[0];
  if (!file) throw new Error("compact-json error should still include per-file entry");
  if ("memory" in file) throw new Error("compact-json error per-file memory should be omitted");
  if ("stdout" in file) throw new Error("compact-json error per-file stdout should be omitted");
  if ("stderr" in file) throw new Error("compact-json error per-file stderr should be omitted");
  if ("file" in file) throw new Error("compact-json error per-file should not include duplicate \"file\" alias");
  if (file.ok !== false) throw new Error(`compact-json error per-file ok should be false, got ${file.ok}`);
  if (file.result !== null) throw new Error(`compact-json error per-file result should be null, got ${file.result}`);
});

await section("Loader: compact-json multi-file omits build, memory, stdout, stderr...", async () => {
  const tmp = makeTmp();
  try {
    const first = join(tmp, "first.js");
    const second = join(tmp, "second.js");
    writeFileSync(first, "11;\n");
    writeFileSync(second, "22;\n");

    const proc = Bun.spawnSync([RUNNER, "--output=compact-json", "--jobs=2", first, second], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`compact-json multi-file exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const json = JSON.parse(proc.stdout.toString());
    if ("build" in json) throw new Error("compact-json multi-file should omit top-level build");
    if ("memory" in json) throw new Error("compact-json multi-file should omit top-level memory");
    if ("stdout" in json) throw new Error("compact-json multi-file should omit top-level stdout");
    if ("stderr" in json) throw new Error("compact-json multi-file should omit top-level stderr");
    if (!Array.isArray(json.files) || json.files.length !== 2) throw new Error("compact-json multi-file should have two entries");
    for (const [idx, file] of (json.files as any[]).entries()) {
      if ("memory" in file) throw new Error(`compact-json multi-file files[${idx}] memory should be omitted`);
      if ("stdout" in file) throw new Error(`compact-json multi-file files[${idx}] stdout should be omitted`);
      if ("stderr" in file) throw new Error(`compact-json multi-file files[${idx}] stderr should be omitted`);
      if ("file" in file) throw new Error(`compact-json multi-file files[${idx}] should not include duplicate "file" alias`);
    }
    const byFileName = new Map<string, any>(
      (json.files as any[]).map((f) => [f.fileName, f]),
    );
    const firstFile = byFileName.get(first);
    const secondFile = byFileName.get(second);
    if (!firstFile) throw new Error(`compact-json multi-file missing entry for ${first}`);
    if (!secondFile) throw new Error(`compact-json multi-file missing entry for ${second}`);
    if (firstFile.result !== 11) throw new Error(`compact-json multi-file ${first} result should be 11, got ${firstFile.result}`);
    if (secondFile.result !== 22) throw new Error(`compact-json multi-file ${second} result should be 22, got ${secondFile.result}`);
    if (json.workers?.used !== 2) throw new Error(`compact-json multi-file workers.used should be 2, got ${json.workers?.used}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: parallel human-readable output preserves console output...", async () => {
  const tmp = makeTmp();
  try {
    const first = join(tmp, "parallel-first.js");
    const second = join(tmp, "parallel-second.js");
    writeFileSync(first, "console.log('parallel first out'); 1;\n");
    writeFileSync(second, "console.log('parallel second out'); 2;\n");

    const proc = Bun.spawnSync([RUNNER, "--jobs=2", first, second], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Loader parallel output exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const stdout = proc.stdout.toString();
    if (!stdout.includes("parallel first out")) throw new Error(`Loader parallel stdout should include first file output, got ${stdout}`);
    if (!stdout.includes("parallel second out")) throw new Error(`Loader parallel stdout should include second file output, got ${stdout}`);
  } finally {
    clean(tmp);
  }
});

// -- --print --------------------------------------------------------------------

await section("Loader: silent (no result line) by default...", async () => {
  const proc = Bun.spawnSync([RUNNER], {
    stdin: new TextEncoder().encode("const r = 'this contains the word error'; r;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Loader default exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  const out = proc.stdout.toString();
  if (out.includes("Result:"))
    throw new Error(`Loader should not print "Result:" prefix anymore, got: ${out}`);
  if (out.includes("this contains the word error"))
    throw new Error(`Loader default should not print script value, got: ${out}`);
  if (!out.includes("Running script"))
    throw new Error(`Loader default should still print timing banner, got: ${out}`);
});

await section("Loader: --print emits bare value (no 'Result:' prefix)...", async () => {
  const proc = Bun.spawnSync([RUNNER, "--print"], {
    stdin: new TextEncoder().encode("const r = 'this contains the word error'; r;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Loader --print exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  const out = proc.stdout.toString();
  if (out.includes("Result:"))
    throw new Error(`Loader --print must not prefix with "Result:", got: ${out}`);
  if (!containsLine(out, "this contains the word error"))
    throw new Error(`Loader --print should emit bare value on its own line, got: ${out}`);
});

await section("Loader: --print emits 'undefined' when result is undefined...", async () => {
  const proc = Bun.spawnSync([RUNNER, "--print"], {
    stdin: new TextEncoder().encode("undefined;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Loader --print undefined exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  const out = proc.stdout.toString();
  if (!containsLine(out, "undefined"))
    throw new Error(`Loader --print should emit "undefined" (matches node -p), got: ${out}`);
});

await section("Loader: --print and --output=json convert the last value before its engine is freed...", async () => {
  // The conversion can run the value's own methods and the realm's
  // built-ins, so it happens while the run's engine is alive. Converting
  // after the engine was freed ended in "Range check error" for these, and
  // in an access violation for a toJSON value.
  const printOf = (source: string) => {
    const proc = Bun.spawnSync([RUNNER, "--print"], {
      stdin: new TextEncoder().encode(source),
      stdout: "pipe",
      stderr: "pipe",
    });
    return {
      exitCode: proc.exitCode,
      lines: normalizeLineEndings(proc.stdout.toString()).split("\n").filter((l) => !l.startsWith("Running script") && !l.trimStart().startsWith("Lex:") && l !== ""),
      stderr: proc.stderr.toString(),
    };
  };
  const cases: Array<[string, string, string[]]> = [
    ["own toString", '({ toString() { return "custom"; } });\n', ["custom"]],
    ["toString that logs", 'const x = { toString: () => { console.log("side"); return "y"; } };\nx;\n', ["side", "y"]],
    ["Symbol.toPrimitive", '({ [Symbol.toPrimitive]: () => "prim" });\n', ["prim"]],
    ["arrow function", "(() => 1);\n", ["() => 1"]],
  ];
  for (const [label, source, expected] of cases) {
    const run = printOf(source);
    if (run.exitCode !== 0 || JSON.stringify(run.lines) !== JSON.stringify(expected))
      throw new Error(`--print of ${label} should print ${JSON.stringify(expected)}, got (exit ${run.exitCode}) ${JSON.stringify(run.lines)}\n${run.stderr}`);
  }
  const date = printOf("new Date(0);\n");
  if (date.exitCode !== 0 || date.lines.length !== 1 || !/^\w{3} \w{3} \d{2} 19(69|70) \d{2}:\d{2}:\d{2} GMT[+-]\d{4}/.test(date.lines[0]))
    throw new Error(`--print of a Date should print its string, got (exit ${date.exitCode}) ${JSON.stringify(date.lines)}\n${date.stderr}`);

  const toJson = await runLoaderJsonAsync("({ toJSON() { return 7; } });\n");
  if (toJson.exitCode !== 0 || toJson.json.files?.[0]?.result !== 7)
    throw new Error(`--output=json of a toJSON value should report 7, got (exit ${toJson.exitCode}) ${JSON.stringify(toJson.json.files?.[0]?.result)}\n${toJson.stderr}`);
  const dateJson = await runLoaderJsonAsync("new Date(0);\n");
  if (dateJson.exitCode !== 0 || dateJson.json.files?.[0]?.result !== "1970-01-01T00:00:00.000Z")
    throw new Error(`--output=json of a Date should report its ISO string, got (exit ${dateJson.exitCode}) ${JSON.stringify(dateJson.json.files?.[0]?.result)}\n${dateJson.stderr}`);

  // The error report is built after the engine was freed, so it reads only
  // string data properties of the thrown value: a `message` getter, a Proxy
  // trap or a deferred namespace must not run (it crashed this report).
  const getterJson = await runLoaderJsonAsync(
    'const e = new Error("x");\n' +
      'Object.defineProperty(e, "message", { get() { return "m"; } });\n' +
      "[1].forEach(() => { throw e; });\n",
  );
  if (getterJson.json?.ok !== false || getterJson.json?.error?.type !== "Error" || getterJson.json?.error?.message !== "")
    throw new Error(`--output=json of a throw with a message getter should report an Error with no message, got (exit ${getterJson.exitCode}) ${JSON.stringify(getterJson.json?.error)}\n${getterJson.stderr}`);
  const proxyJson = await runLoaderJsonAsync(
    "const p = new Proxy(new Error('x'), { get() { throw new Error('trap'); }, getOwnPropertyDescriptor() { throw new Error('trap'); } });\n" +
      "[1].forEach(() => { throw p; });\n",
  );
  if (proxyJson.json?.ok !== false || proxyJson.json?.error?.message === "trap")
    throw new Error(`--output=json of a thrown Proxy should not run its traps, got (exit ${proxyJson.exitCode}) ${JSON.stringify(proxyJson.json?.error)}\n${proxyJson.stderr}`);

  // Parallel workers print no value, so they do not convert one either: a
  // toString that throws does not fail a --jobs run.
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "a.js"), '({ toString() { throw new Error("boom"); } });\n');
    writeFileSync(join(tmp, "b.js"), "1;\n");
    const proc = Bun.spawnSync([RUNNER, tmp, "--jobs=2", "--print"], { stdout: "pipe", stderr: "pipe" });
    if (proc.exitCode !== 0)
      throw new Error(`--jobs=2 --print should not convert values it does not print, got exit ${proc.exitCode}:\n${proc.stdout.toString()}${proc.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --print honored from goccia.json...", async () => {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), '{"print": true}\n');
    const file = join(tmp, "test.js");
    writeFileSync(file, "1 + 1;\n");
    const proc = Bun.spawnSync([RUNNER, file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Loader config print exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const out = proc.stdout.toString();
    if (!containsLine(out, "2"))
      throw new Error(`goccia.json print=true should emit value, got: ${out}`);
  } finally {
    clean(tmp);
  }
});

// ============================================================================
// GocciaScriptLoaderBare
// ============================================================================

await section("Bare Loader: stdin default path...", async () => {
  const proc = Bun.spawnSync([BARE, "--print"], {
    stdin: new TextEncoder().encode("const x = 2 + 2; x;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare stdin exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "4") throw new Error(`Bare stdin expected 4, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: stdin dash path...", async () => {
  const proc = Bun.spawnSync([BARE, "--print", "-"], {
    stdin: new TextEncoder().encode("21 * 2;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare stdin dash exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "42") throw new Error(`Bare stdin dash expected 42, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: quoted source names survive argv parsing...", async () => {
  const sourceName = 'quoted "source".js';
  const proc = Bun.spawnSync([BARE, `--source-name=${sourceName}`], {
    stdin: new TextEncoder().encode("const = ;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  const output = proc.stdout.toString() + proc.stderr.toString();
  if (proc.exitCode === 0 || !output.includes(sourceName))
    throw new Error(`Bare quoted source name was not preserved: ${output}`);
});

await section("Bare Loader: input file...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "bare.js");
    writeFileSync(file, "40 + 2;\n");
    const proc = Bun.spawnSync([BARE, "--print", file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Bare file exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (proc.stdout.toString().trim() !== "42") throw new Error(`Bare file expected 42, got: ${proc.stdout.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Bare Loader: print global...", async () => {
  const proc = Bun.spawnSync([BARE], {
    stdin: new TextEncoder().encode("print('hello', 7); undefined;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare print exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "hello 7") throw new Error(`Bare print expected hello 7, got: ${proc.stdout.toString()}`);
});

// RefuseModuleLoading decorates the error it throws (#2662): the code, and the host suggestion an uncaught one prints
await section("Bare Loader: an import that finds its file fails with ERR_MODULE_LOADING_UNSUPPORTED...", async () => {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "dep.js"), "export const x = 1;\n");
    const caught = join(tmp, "caught.js");
    writeFileSync(
      caught,
      'import("./dep.js").then(() => print("loaded"), (e) => print(e.name, e.code, e.message));\n',
    );
    let proc = Bun.spawnSync([BARE, caught], { stdout: "pipe", stderr: "pipe" });
    const out = proc.stdout.toString().trim();
    if (out !== "Error ERR_MODULE_LOADING_UNSUPPORTED Cannot load module: no module content provider is configured")
      throw new Error(`Bare dynamic import refusal printed: ${out} (stderr: ${proc.stderr.toString()})`);
    const uncaught = join(tmp, "uncaught.js");
    writeFileSync(uncaught, 'import { x } from "./dep.js";\nprint(x);\n');
    proc = Bun.spawnSync([BARE, uncaught], { stdout: "pipe", stderr: "pipe" });
    const output = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode === 0 || !output.includes("no module content provider is configured") ||
        !output.includes("Install a module content provider on the engine"))
      throw new Error(`Bare static import refusal exited ${proc.exitCode} with: ${output}`);
  } finally {
    clean(tmp);
  }
});

await section("Bare Loader: --max-stack bounds deep non-tail recursion with RangeError...", async () => {
  const src =
    "const f = (n) => (n === 0 ? 0 : 1 + f(n - 1)); try { f(100000); print('NO THROW'); } catch (e) { print(e.constructor.name); }\n";
  const proc = Bun.spawnSync([BARE, "--max-stack=1000"], {
    stdin: new TextEncoder().encode(src),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare --max-stack exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "RangeError")
    throw new Error(`Bare --max-stack expected RangeError, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: proper tail calls reuse the frame (deep strict tail recursion completes)...", async () => {
  // Without proper tail calls this 100k-deep recursion would exceed --max-stack;
  // a tail call in strict-mode code reuses the current frame, so it runs in O(1)
  // stack and completes well under the 1000-frame limit.
  const src =
    "const f = (n) => { 'use strict'; return n === 0 ? 'done' : f(n - 1); }; print(f(100000));\n";
  const proc = Bun.spawnSync([BARE, "--max-stack=1000"], {
    stdin: new TextEncoder().encode(src),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare tail-call exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "done")
    throw new Error(`Bare tail-call expected 'done', got: ${proc.stdout.toString()} / ${proc.stderr.toString()}`);
});

await section("Bare Loader: tail-call optimization stays strict-mode only...", async () => {
  // The same tail recursion in sloppy-mode code is NOT a proper tail call, so it
  // is bounded by --max-stack and throws RangeError.
  const src =
    "const f = (n) => (n === 0 ? 'done' : f(n - 1)); try { print(f(100000)); } catch (e) { print(e.constructor.name); }\n";
  const proc = Bun.spawnSync([BARE, "--max-stack=1000", "--compat-non-strict-mode"], {
    stdin: new TextEncoder().encode(src),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare sloppy tail-call exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "RangeError")
    throw new Error(`Bare sloppy tail-call expected RangeError, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: removed --stack-size names --max-stack...", async () => {
  const proc = Bun.spawnSync([BARE, "--stack-size=1000"], {
    stdin: new TextEncoder().encode("print(1);\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  const stderr = proc.stderr.toString();
  if (proc.exitCode !== 2) throw new Error(`Bare --stack-size should exit 2, got ${proc.exitCode}: ${stderr}`);
  if (!stderr.includes("--stack-size was removed") || !stderr.includes("--max-stack"))
    throw new Error(`Bare --stack-size should name its --max-stack replacement, got: ${stderr}`);
});

await section("Bare Loader: native re-entry recursion throws RangeError instead of crashing...", async () => {
  // Recursion through a native callback (Array.prototype.forEach) and through a
  // generator resume re-enters the VM on a native stack frame. Both must be
  // bounded (RangeError), not overflow the native stack (SIGSEGV / non-zero
  // signal exit).
  const cases = [
    "let d = 0; const rec = () => { d++; [0].forEach(rec); }; try { rec(); print('NO THROW'); } catch (e) { print(e.constructor.name); }\n",
    "let d = 0; function* g() { d++; for (const x of g()) {} yield 1; } try { for (const x of g()) {} print('NO THROW'); } catch (e) { print(e.constructor.name); }\n",
  ];
  for (const src of cases) {
    const proc = Bun.spawnSync(
      [BARE, "--compat-function", "--compat-traditional-for-loop"],
      { stdin: new TextEncoder().encode(src), stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Bare native re-entry exited ${proc.exitCode} (signal ${proc.signalCode}): ${proc.stderr.toString()}`);
    if (proc.stdout.toString().trim() !== "RangeError")
      throw new Error(`Bare native re-entry expected RangeError, got: ${proc.stdout.toString()}`);
  }
});

await section("Bare Loader: no runtime globals...", async () => {
  const source = [
    "typeof print + ':' +",
    "typeof globalThis.print + ':' +",
    "typeof console + ':' +",
    "typeof FFI + ':' +",
    "typeof Goccia + ':' +",
    "(Goccia.semver === undefined);",
    "",
  ].join("\n");
  const proc = Bun.spawnSync([BARE, "--print"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare runtime-global check exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  const output = proc.stdout.toString().trim();
  if (output !== "function:function:undefined:undefined:object:true")
    throw new Error(`Bare runtime-global check mismatch, got: ${output}`);
});

await section("Bare Loader: module source type...", async () => {
  const proc = Bun.spawnSync([BARE, "--print", "--source-type=module"], {
    stdin: new TextEncoder().encode("this === undefined;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare module source exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "true") throw new Error(`Bare module source expected true, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: .mjs module inference...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "entry.mjs");
    writeFileSync(file, "this === undefined;\n");

    const proc = Bun.spawnSync([BARE, "--print", file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Bare .mjs source exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (proc.stdout.toString().trim() !== "true") throw new Error(`Bare .mjs source expected true, got: ${proc.stdout.toString()}`);

    const scriptOverride = Bun.spawnSync([BARE, "--print", file, "--source-type=script"], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (scriptOverride.exitCode !== 0)
      throw new Error(`Bare .mjs script override exited ${scriptOverride.exitCode}: ${scriptOverride.stderr.toString()}`);
    if (scriptOverride.stdout.toString().trim() !== "false")
      throw new Error(`Bare .mjs script override expected false, got: ${scriptOverride.stdout.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Bare Loader: for-in scope survives Goccia.gc...", async () => {
  const source = [
    "function f() {",
    "  let obj = { p: 1, r: 3, s: 4 };",
    "  let seen = '';",
    "  for (let key in obj) {",
    "    Goccia.gc();",
    "    seen = seen + key;",
    "  }",
    "  return seen;",
    "}",
    "print(f());",
    "",
  ].join("\n");
  const proc = Bun.spawnSync([
    BARE,
    "--compat-asi",
    "--compat-function",
    "--compat-for-in-loop",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare for-in Goccia.gc exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "prs")
    throw new Error(`Bare for-in Goccia.gc expected prs, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: bytecode top-level declarations back globalThis...", async () => {
  const source = [
    "var x = 1;",
    "function f() {}",
    "print(",
    "  Object.prototype.hasOwnProperty.call(globalThis, 'x') + ':' +",
    "  Object.prototype.hasOwnProperty.call(globalThis, 'f') + ':' +",
    "  typeof f",
    ");",
    "",
  ].join("\n");
  const proc = Bun.spawnSync([
    BARE,
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode global-backed top-level exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "true:true:function")
    throw new Error(`Bare bytecode global-backed top-level mismatch, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: test262 host marker is hidden by default...", async () => {
  const proc = Bun.spawnSync([BARE], {
    stdin: new TextEncoder().encode("print(typeof $262); print(typeof globalThis.$262);\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare default test262 marker probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== "undefined\nundefined")
    throw new Error(`Bare default should hide test262 host hooks, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: Test262 host option belongs to GocciaTest262Runner...", async () => {
  const proc = Bun.spawnSync([BARE, "--test262-host"], {
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode === 0 ||
      !proc.stderr.toString().includes("Unknown option: --test262-host")) {
    throw new Error(
      `Bare should reject the Test262-only option: ${proc.stderr.toString()}`,
    );
  }
});

await section("Test262 Runner: --eval-host exposes the test262 host hooks as $262...", async () => {
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host", "--compat-loose-equality"], {
    stdin: new TextEncoder().encode([
      "print(typeof $262);",
      "print(typeof $262.createRealm);",
      "print(typeof $262.evalScript);",
      "const htmlDDA = $262.IsHTMLDDA;",
      "print(typeof htmlDDA);",
      "print(Boolean(htmlDDA));",
      "print(htmlDDA == null);",
      "print(htmlDDA == undefined);",
      "print(htmlDDA === undefined);",
      "const realm = $262.createRealm();",
      "print(realm.global.Object !== Object);",
      "print(typeof realm.global.eval);",
      "print(realm.global.eval('1 + 2'));",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = [
    "object",
    "function",
    "function",
    "undefined",
    "false",
    "true",
    "true",
    "false",
    "true",
    "function",
    "3",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 hook probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 runner should expose realm hooks, got: ${proc.stdout.toString()}`);
});

await section("test262 runner: computed imports and importValue may read the suite...", async () => {
  // test262 loads its fixtures through computed import() specifiers and
  // ShadowRealm.prototype.importValue, neither of which is part of the static
  // module graph; the case engine's capability set has to grant reads of the
  // suite (ADR 0122).
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "language");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), "");
    writeFileSync(join(harness, "assert.js"), "");
    writeFileSync(join(harness, "doneprintHandle.js"), [
      "function $DONE(error) {",
      "  if (error) print('Test262:AsyncTestFailure:' + error.name + ': ' + error.message);",
      "  else print('Test262:AsyncTestComplete');",
      "}",
      "",
    ].join("\n"));
    writeFileSync(join(tests, "value_FIXTURE.js"), "export const value = 1;\n");
    writeFileSync(join(tests, "computed-import.js"), [
      "/*---",
      "flags: [async]",
      "---*/",
      "const name = './value' + '_FIXTURE.js';",
      "import(name).then((ns) => {",
      "  if (ns.value !== 1) throw new Error('wrong value');",
      "}).then($DONE, $DONE);",
      "",
    ].join("\n"));
    writeFileSync(join(tests, "import-value.js"), [
      "/*---",
      "flags: [async]",
      "features: [ShadowRealm]",
      "---*/",
      "new ShadowRealm().importValue('./value_FIXTURE.js', 'value').then((v) => {",
      "  if (v !== 1) throw new Error('wrong value');",
      "}).then($DONE, $DONE);",
      "",
    ].join("\n"));
    const out = join(tmp, "computed.json");
    const proc = Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "language",
        "--jobs=1",
        "--output", out,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
    );
    const report = JSON.parse(readFileSync(out, "utf8"));
    // Two files, each run twice (non-strict, then strict): four passing runs.
    if (proc.exitCode !== 0 || report.summary.totalDiscovered !== 2 || report.summary.totalRun !== 4 ||
        report.summary.passed !== 4)
      throw new Error(`computed fixture imports should pass in both modes, got exit ${proc.exitCode}: ${JSON.stringify(report.results)}`);
    const byFile = test262RunsByFile(report);
    for (const id of ["language/computed-import.js", "language/import-value.js"])
      expectTest262Runs(byFile, id, ["async"], ["PASS", ""]);
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: annexB runs by default and $262 leaves a test's top-level names free...", async () => {
  // The annexB emulates-undefined tests declare IsHTMLDDA at the top level,
  // with var or const. A global lexical IsHTMLDDA from the runner's $262.js
  // would make that a SyntaxError (ES2026 §16.1.7 steps 3.a and 4.a), so
  // $262 is the only global binding the harness may create (#2069). The host
  // object is also callable and returns null, as INTERPRETING.md requires.
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "annexB");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), "");
    writeFileSync(join(harness, "assert.js"), "");
    writeFileSync(join(tests, "var-isHTMLDDA.js"), [
      "/*---",
      "features: [IsHTMLDDA]",
      "---*/",
      "var IsHTMLDDA = $262.IsHTMLDDA;",
      "var AbstractModuleSource = $262.AbstractModuleSource;",
      "if (typeof IsHTMLDDA !== 'undefined') throw new Error('typeof is ' + typeof IsHTMLDDA);",
      "if (!(IsHTMLDDA == null)) throw new Error('IsHTMLDDA should be loosely null');",
      "if (IsHTMLDDA === undefined) throw new Error('IsHTMLDDA should be an object');",
      "if (IsHTMLDDA() !== null || IsHTMLDDA('') !== null) throw new Error('IsHTMLDDA() should return null');",
      "if (typeof AbstractModuleSource !== 'function') throw new Error('AbstractModuleSource');",
      "",
    ].join("\n"));
    writeFileSync(join(tests, "const-isHTMLDDA.js"), [
      "/*---",
      "features: [IsHTMLDDA]",
      "---*/",
      "const IsHTMLDDA = $262.IsHTMLDDA;",
      "if (!(IsHTMLDDA == undefined)) throw new Error('IsHTMLDDA should be loosely undefined');",
      "",
    ].join("\n"));
    writeFileSync(join(tests, "no-harness-globals.js"), [
      "/*---",
      "---*/",
      "for (const name of ['IsHTMLDDA', 'AbstractModuleSource', 'installRealm262', 'host262']) {",
      "  let leaked = true;",
      "  try { $262.evalScript(name); } catch (e) {",
      "    if (!(e instanceof ReferenceError)) throw e;",
      "    leaked = false;",
      "  }",
      "  if (leaked) throw new Error('$262.js declared a global ' + name);",
      "}",
      "",
    ].join("\n"));
    const out = join(tmp, "annexb.json");
    // No --categories: the default set must include annexB.
    const proc = Bun.spawnSync(
      [TEST262RUNNER, "--suite-dir", suite, "--jobs=1", "--output", out],
      { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
    );
    const report = JSON.parse(readFileSync(out, "utf8"));
    const failures = report.results.filter((r: { status: string }) => r.status !== "PASS");
    // Each unflagged file runs once per mode.
    if (proc.exitCode !== 0 || report.summary.totalRun !== 6 || failures.length !== 0)
      throw new Error(`annexB fixtures should run by default and pass in both modes, got exit ${proc.exitCode}: ${JSON.stringify(report.results)}`);
    if (!report.run.categories.includes("annexB") ||
        !report.summary.byCategory.some((c: { category: string }) => c.category === "annexB"))
      throw new Error(`the default run should report annexB as a category, got ${JSON.stringify(report.run.categories)}`);
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: --filter takes brace sets and repeats, and a selection of nothing fails...", async () => {
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    mkdirSync(join(suite, "harness"), { recursive: true });
    writeFileSync(join(suite, "harness", "sta.js"), "");
    writeFileSync(join(suite, "harness", "assert.js"), "");
    for (const id of ["built-ins/RegExp/a.js", "built-ins/RegExp/sub/b.js", "built-ins/Array/c.js", "language/literals/regexp/d.js"]) {
      mkdirSync(dirname(join(suite, "test", id)), { recursive: true });
      writeFileSync(join(suite, "test", id), "1;\n");
    }
    const runWith = (args: string[]) => {
      const out = join(tmp, "report.json");
      rmSync(out, { force: true });
      const proc = Bun.spawnSync(
        [TEST262RUNNER, "--suite-dir", suite, "--categories", "built-ins,language", "--jobs=1", "--output", out, ...args],
        { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
      );
      const ids = existsSync(out)
        ? [...test262RunsByFile(JSON.parse(readFileSync(out, "utf8"))).keys()].sort()
        : null;
      return { proc, ids };
    };
    const regexp = ["built-ins/RegExp/a.js", "built-ins/RegExp/sub/b.js", "language/literals/regexp/d.js"];
    for (const args of [
      ["--filter", "{built-ins/RegExp/**,language/literals/regexp/**}"],
      ["--filter=built-ins/RegExp/**", "--filter", "language/literals/regexp/**"],
      ["--filter", "{built-ins/RegExp,language/literals/regexp}/**"],
    ]) {
      const { proc, ids } = runWith(args);
      if (proc.exitCode !== 0 || JSON.stringify(ids) !== JSON.stringify(regexp))
        throw new Error(`${args.join(" ")} should select ${JSON.stringify(regexp)}, got exit ${proc.exitCode} and ${JSON.stringify(ids)}: ${proc.stderr.toString()}`);
    }
    for (const [args, message] of [
      [["--filter", "built-ins/Nope/**"], "no test file in built-ins,language matches --filter built-ins/Nope/**"],
      [["--filter", "{built-ins/Nope/**,x/**}", "--filter", "y.js"], "matches --filter {built-ins/Nope/**,x/**} or y.js"],
      [["--filter", "{built-ins/RegExp/**"], "matches --filter {built-ins/RegExp/**"],
    ] as [string[], string][]) {
      const { proc, ids } = runWith(args);
      if (proc.exitCode !== 1 || !proc.stderr.toString().includes(message) || ids !== null)
        throw new Error(`${args.join(" ")} selects nothing and should fail with "${message}" and no report, got exit ${proc.exitCode}, report ${JSON.stringify(ids)}: ${proc.stderr.toString()}`);
    }
    // A filter past the expansion limits is an invalid value, not a filter
    // that matches nothing.
    const invalid = runWith(["--filter", "{a,b}".repeat(11)]);
    if (invalid.proc.exitCode !== 1 || !invalid.proc.stderr.toString().includes("Invalid value for --filter") ||
        !invalid.proc.stderr.toString().includes("expands to more than 1024 alternatives") || invalid.ids !== null)
      throw new Error(`a filter of 2048 alternatives should be refused as invalid with no report, got exit ${invalid.proc.exitCode}: ${invalid.proc.stderr.toString()}`);
    // A selection that leaves a shard no run is an ordinary run of that shard.
    const shard = runWith(["--filter", "built-ins/RegExp/a.js", "--shard-index=0", "--shard-count=2"]);
    const other = runWith(["--filter", "built-ins/RegExp/a.js", "--shard-index=1", "--shard-count=2"]);
    const shardRuns = [shard, other].map(({ ids }) => ids?.length);
    if (shard.proc.exitCode !== 0 || other.proc.exitCode !== 0 || JSON.stringify(shardRuns.sort()) !== JSON.stringify([0, 1]))
      throw new Error(`a one-file selection over two shards should run it in one and nothing in the other, both exiting 0; got exits ${shard.proc.exitCode}/${other.proc.exitCode} and runs ${JSON.stringify(shardRuns)}`);
    const empty = Bun.spawnSync(
      [TEST262RUNNER, "--suite-dir", suite, "--categories", "intl402", "--jobs=1"],
      { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
    );
    if (empty.exitCode !== 1 || !empty.stderr.toString().includes("no test file in intl402"))
      throw new Error(`a category with no test files should fail, got exit ${empty.exitCode}: ${empty.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: --isolation picks how each run gets its worker process, and the worker's options need --worker...", async () => {
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    mkdirSync(join(suite, "harness"), { recursive: true });
    mkdirSync(join(suite, "test", "built-ins"), { recursive: true });
    writeFileSync(join(suite, "harness", "sta.js"), "");
    writeFileSync(join(suite, "harness", "assert.js"), "");
    writeFileSync(join(suite, "test", "built-ins", "pass.js"), "1;\n");
    const runner = (...args: string[]) => {
      const proc = Bun.spawnSync([TEST262RUNNER, "--suite-dir", suite, ...args], { stdout: "pipe", stderr: "pipe", timeout: 30_000 });
      return { code: proc.exitCode, stdout: proc.stdout.toString(), stderr: proc.stderr.toString() };
    };
    const expectError = (r: { code: number | null; stderr: string }, code: number, text: string, what: string) => {
      if (r.code !== code || !r.stderr.includes(text))
        throw new Error(`${what} should exit ${code} naming "${text}", got exit ${r.code}: ${r.stderr}`);
    };
    // Windows has no fork, so process is its only isolation and its default
    const isolations = process.platform === "win32" ? ["process"] : ["fork", "process"];
    for (const isolation of isolations) {
      const out = join(tmp, `${isolation}.json`);
      const r = runner("--jobs=2", `--isolation=${isolation}`, "--output", out);
      const report = JSON.parse(readFileSync(out, "utf8"));
      if (r.code !== 0 || report.summary.totalRun !== 2 || report.summary.passed !== 2)
        throw new Error(`--isolation=${isolation} should pass both runs, got exit ${r.code}: ${JSON.stringify(report.summary)} ${r.stderr}`);
    }
    // A root passed on to a started worker still names the root: stripped of its separator it would be '' (or 'C:',
    // that drive's working directory). '/' cannot take the profile, so both isolations grade the run the same way.
    if (process.platform !== "win32" && process.getuid?.() !== 0) {
      const graded = ["fork", "process"].map((isolation) => {
        const out = join(tmp, `root-${isolation}.json`);
        runner("--jobs=1", `--isolation=${isolation}`, "--profile-dir=/", "--output", out);
        return JSON.stringify(JSON.parse(readFileSync(out, "utf8")).results.map(
          (r: { status: string; message: string }) => [r.status, r.message]));
      });
      if (graded[0] !== graded[1] || !graded[0].includes("profile write failed"))
        throw new Error(`--profile-dir=/ should grade the same under fork and process, got ${graded.join(" and ")}`);
    }
    if (process.platform === "win32")
      expectError(runner("--isolation=fork"), 1, "--isolation=fork needs POSIX fork", "--isolation=fork on Windows");
    expectError(runner("--isolation=thread"), 1, "--isolation requires fork or process", "an unknown isolation");
    expectError(runner("--case=x.js"), 2, "--case, --case-mode and --result are only for --worker", "--case without --worker");
    expectError(runner("--worker"), 2, "--worker requires --case, --case-mode and --result", "--worker without a case");
    expectError(runner("--worker=1"), 2, "--worker does not take a value", "--worker with a value");
    expectError(runner("--worker", "--case=x.js", "--case-mode=sloppy", "--result=r"), 1,
      "--case-mode requires non-strict or strict", "an unknown case mode");
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: every run and its agents take UTC as the local zone, whatever TZ says...", async () => {
  // CI's baseline was recorded on UTC runners, and a test may hold only in UTC
  // (built-ins/Date/prototype/toISOString/15.9.5.43-0-8.js), so a run in
  // another zone must still read UTC: in the case and in each agent it starts,
  // which runs an engine of its own on a thread of its own.
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    mkdirSync(join(suite, "harness"), { recursive: true });
    mkdirSync(join(suite, "test", "built-ins"), { recursive: true });
    writeFileSync(join(suite, "harness", "sta.js"), "");
    writeFileSync(join(suite, "harness", "assert.js"), "");
    const zone = "[new Date(2026, 6, 1).getTimezoneOffset(), Temporal.Now.timeZoneId(), " +
      "new Intl.DateTimeFormat().resolvedOptions().timeZone].join()";
    writeFileSync(join(suite, "test", "built-ins", "zone.js"), [
      "/*---",
      "features: [SharedArrayBuffer]",
      "---*/",
      `const main = ${zone};`,
      "$262.agent.start(`",
      "  $262.agent.receiveBroadcast(() => {",
      `    $262.agent.report(${zone});`,
      "    $262.agent.leaving();",
      "  });",
      "`);",
      "$262.agent.broadcast(new SharedArrayBuffer(4));",
      "let agent = null;",
      "for (const _ of Array.from({ length: 60000 })) {",
      "  agent = $262.agent.getReport();",
      "  if (agent !== null) break;",
      "  $262.agent.sleep(1);",
      "}",
      "if (main !== '0,UTC,UTC' || agent !== '0,UTC,UTC') throw new Error('main ' + main + ', agent ' + agent);",
      "",
    ].join("\n"));
    const isolations = process.platform === "win32" ? ["process"] : ["fork", "process"];
    for (const isolation of isolations) {
      const out = join(tmp, `${isolation}.json`);
      const proc = Bun.spawnSync([TEST262RUNNER, "--suite-dir", suite, "--jobs=1", `--isolation=${isolation}`, "--output", out], {
        stdout: "pipe", stderr: "pipe", timeout: 60_000, env: { ...process.env, TZ: "Europe/London" },
      });
      const report = JSON.parse(readFileSync(out, "utf8"));
      if (proc.exitCode !== 0 || report.summary.passed !== report.summary.totalRun || report.summary.totalRun === 0)
        throw new Error(`--isolation=${isolation} under TZ=Europe/London should read UTC, got exit ${proc.exitCode}: ` +
          `${JSON.stringify(report.results)} ${proc.stderr.toString()}`);
      if (!proc.stdout.toString().includes("Time zone:     UTC"))
        throw new Error(`the console summary should name the zone: ${proc.stdout.toString()}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: engine timeout is classified as TIMEOUT...", async () => {
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "built-ins");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), "");
    writeFileSync(join(harness, "assert.js"), "");

    const timeoutTest = join(tests, "timeout-loop.js");
    writeFileSync(timeoutTest, "while (true) {}\n");
    const timeoutOut = join(tmp, "timeout-result.json");
    const timeoutProc = Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "built-ins",
        "--filter", "built-ins/timeout-loop.js",
        "--jobs=1",
        "--timeout=50ms",
        "--output", timeoutOut,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    if (timeoutProc.exitCode !== 1)
      throw new Error(`test262 timeout fixture should exit 1, got ${timeoutProc.exitCode}: ${timeoutProc.stderr.toString()}`);
    const timeoutJson = JSON.parse(readFileSync(timeoutOut, "utf8"));
    // One file, run in both modes: the summary counts two timed-out runs.
    if (timeoutJson.summary.totalDiscovered !== 1 || timeoutJson.summary.totalRun !== 2 ||
        timeoutJson.summary.timeouts !== 2 || timeoutJson.summary.failed !== 0)
      throw new Error(`engine timeout should be TIMEOUT in both modes, got summary ${JSON.stringify(timeoutJson.summary)}`);
    expectTest262Runs(test262RunsByFile(timeoutJson), "built-ins/timeout-loop.js", [], ["TIMEOUT", ""]);

    const thrownErrorTest = join(tests, "timeout-like-error.js");
    writeFileSync(thrownErrorTest, 'throw new Error("file timed out after 50ms");\n');
    const thrownErrorOut = join(tmp, "timeout-like-error-result.json");
    const thrownErrorProc = Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "built-ins",
        "--filter", "built-ins/timeout-like-error.js",
        "--jobs=1",
        // Far above the fixture's runtime: only the engine-timeout fixture
        // above should ever time out, however loaded the machine is, and a
        // file now runs twice.
        "--timeout=5000ms",
        "--output", thrownErrorOut,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    if (thrownErrorProc.exitCode !== 1)
      throw new Error(`test262 thrown timeout-like error should exit 1, got ${thrownErrorProc.exitCode}: ${thrownErrorProc.stderr.toString()}`);
    const thrownErrorJson = JSON.parse(readFileSync(thrownErrorOut, "utf8"));
    if (thrownErrorJson.summary.totalRun !== 2 || thrownErrorJson.summary.failed !== 2 ||
        thrownErrorJson.summary.timeouts !== 0)
      throw new Error(`timeout-like user Error should remain FAIL in both modes, got summary ${JSON.stringify(thrownErrorJson.summary)}`);
    expectTest262Runs(test262RunsByFile(thrownErrorJson), "built-ins/timeout-like-error.js", [], ["FAIL", ""]);

    const markerErrorTest = join(tests, "timeout-marker-error.js");
    writeFileSync(markerErrorTest, 'throw new Error("\\nGocciaTest262:Timeout:50");\n');
    const markerErrorOut = join(tmp, "timeout-marker-error-result.json");
    const markerErrorProc = Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "built-ins",
        "--filter", "built-ins/timeout-marker-error.js",
        "--jobs=1",
        // Far above the fixture's runtime: only the engine-timeout fixture
        // above should ever time out, however loaded the machine is, and a
        // file now runs twice.
        "--timeout=5000ms",
        "--output", markerErrorOut,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    if (markerErrorProc.exitCode !== 1)
      throw new Error(`test262 marker-like user Error should exit 1, got ${markerErrorProc.exitCode}: ${markerErrorProc.stderr.toString()}`);
    const markerErrorJson = JSON.parse(readFileSync(markerErrorOut, "utf8"));
    if (markerErrorJson.summary.totalRun !== 2 || markerErrorJson.summary.failed !== 2 ||
        markerErrorJson.summary.timeouts !== 0)
      throw new Error(`marker-like user Error should remain FAIL in both modes, got summary ${JSON.stringify(markerErrorJson.summary)}`);
    expectTest262Runs(test262RunsByFile(markerErrorJson), "built-ins/timeout-marker-error.js", [], ["FAIL", ""]);

    const engineFaultTest = join(tests, "engine-fault.js");
    writeFileSync(engineFaultTest, [
      "const buffer = new ArrayBuffer(8);",
      "const view = new DataView(buffer);",
      "const index = {",
      "  valueOf() {",
      "    $262.detachArrayBuffer(buffer);",
      "    Goccia.gc();",
      "    return 7;",
      "  }",
      "};",
      "view.setUint8(index, 1);",
      "",
    ].join("\n"));
    const engineFaultOut = join(tmp, "engine-fault-result.json");
    const engineFaultProc = Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "built-ins",
        "--filter", "built-ins/engine-fault.js",
        "--jobs=1",
        "--output", engineFaultOut,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    if (engineFaultProc.exitCode !== 1)
      throw new Error(`test262 engine-fault fixture should exit 1, got ${engineFaultProc.exitCode}: ${engineFaultProc.stderr.toString()}`);
    const engineFaultJson = JSON.parse(readFileSync(engineFaultOut, "utf8"));
    if (engineFaultJson.summary.totalRun !== 2 || engineFaultJson.summary.failed !== 2 ||
        engineFaultJson.summary.wrapperInfraFailures !== 0) {
      throw new Error(
        `engine execution fault should remain FAIL in both modes, got summary ${JSON.stringify(engineFaultJson.summary)}`,
      );
    }
    expectTest262Runs(test262RunsByFile(engineFaultJson), "built-ins/engine-fault.js", [], ["FAIL", ""]);
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: a growable SharedArrayBuffer keeps one block while other agents write and grow it...", async () => {
  // #1767: ES2026 §25.2.5.3 SharedArrayBuffer.prototype.grow makes more of
  // the same Shared Data Block visible, and racing grows are totally ordered.
  // A grow that moved the bytes to a new block left another agent's
  // Atomics.add writing into the old one, and those increments were lost.
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "built-ins");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), "");
    writeFileSync(join(harness, "assert.js"), "");
    // Waits, a bounded number of times, until state[index] holds value.
    const waitFor = [
      "const waitFor = (state, index, value) => {",
      "  for (const _ of Array.from({ length: 60000 })) {",
      "    if (Atomics.load(state, index) === value) return;",
      "    $262.agent.sleep(1);",
      "  }",
      "  throw new Error(\"timed out waiting for state \" + index + \" = \" + value);",
      "};",
    ].join("\n");
    // The main agent grows the buffer while a second agent, whose view was
    // built before the first grow, keeps adding through it.
    writeFileSync(join(tests, "sab-grow-keeps-writes.js"), [
      "/*---",
      "features: [SharedArrayBuffer, Atomics, resizable-arraybuffer]",
      "---*/",
      waitFor,
      "const ITERATIONS = 20000;",
      "const STEP = 8;",
      "const MAX = 65536;",
      "const sab = new SharedArrayBuffer(16, { maxByteLength: MAX });",
      "// [0] the counter, [1] a value written before any grow,",
      "// [2] the agent's phase, [3] the main agent's phase.",
      "const state = new Int32Array(sab, 0, 4);",
      "Atomics.store(state, 1, 12345);",
      "$262.agent.start(`",
      "  $262.agent.receiveBroadcast((sab) => {",
      "    " + waitFor.split("\n").join("\n    "),
      "    const state = new Int32Array(sab, 0, 4);",
      "    const iterations = Array.from({ length: ${ITERATIONS} });",
      "    Atomics.store(state, 2, 1);",
      "    waitFor(state, 3, 1);",
      "    for (const _ of iterations) Atomics.add(state, 0, 1);",
      "    Atomics.store(state, 2, 2);",
      "    $262.agent.report(\"done\");",
      "    $262.agent.leaving();",
      "  });",
      "`);",
      "$262.agent.broadcast(sab);",
      "// Built before the agent starts adding, so the grows overlap its adds.",
      "const ticks = Array.from({ length: 200000 });",
      "waitFor(state, 2, 1);",
      "let size = 16 + STEP;",
      "sab.grow(size);",
      "Atomics.store(state, 3, 1);",
      "let mainAdds = 0;",
      "for (const _ of ticks) {",
      "  if (Atomics.load(state, 2) === 2) break;",
      "  Atomics.add(state, 0, 1);",
      "  mainAdds++;",
      "  if (size + STEP <= MAX) { size += STEP; sab.grow(size); }",
      "}",
      "let report = null;",
      "for (const _ of Array.from({ length: 60000 })) {",
      "  report = $262.agent.getReport();",
      "  if (report !== null) break;",
      "  $262.agent.sleep(1);",
      "}",
      "if (report !== \"done\") throw new Error(\"agent did not finish: \" + report);",
      "const total = Atomics.load(state, 0);",
      "if (total !== ITERATIONS + mainAdds) throw new Error(\"lost increments: \" + total + \" of \" + (ITERATIONS + mainAdds));",
      "if (Atomics.load(state, 1) !== 12345) throw new Error(\"a value written before the grows was lost\");",
      "if (sab.byteLength !== size) throw new Error(\"byteLength \" + sab.byteLength + \", expected \" + size);",
      "if (!new Uint8Array(sab, 16).every((b) => b === 0)) throw new Error(\"grown bytes are not zero\");",
      "",
    ].join("\n"));
    // Two agents race to grow one buffer through the same lengths: a grow
    // that returns leaves the buffer at least that long, and the length
    // never decreases.
    writeFileSync(join(tests, "sab-racing-grows.js"), [
      "/*---",
      "features: [SharedArrayBuffer, Atomics, resizable-arraybuffer]",
      "---*/",
      "const MAX = 32768;",
      "const sab = new SharedArrayBuffer(8, { maxByteLength: MAX });",
      "for (const _ of [0, 1]) {",
      "  $262.agent.start(`",
      "    $262.agent.receiveBroadcast((sab) => {",
      "      const state = new Int32Array(sab, 0, 2);",
      "      const steps = Array.from({ length: ${MAX / 8} }, (_, i) => i + 1);",
      "      Atomics.add(state, 0, 1);",
      "      for (const _ of Array.from({ length: 60000 })) {",
      "        if (Atomics.load(state, 0) === 2) break;",
      "        $262.agent.sleep(1);",
      "      }",
      "      let last = 0;",
      "      let problem = \"\";",
      "      for (const step of steps) {",
      "        const target = step * 8;",
      "        try {",
      "          sab.grow(target);",
      "          if (sab.byteLength < target) problem = \"grow(\" + target + \") left byteLength \" + sab.byteLength;",
      "        } catch (e) {",
      "          // A grow may fail only because another grow already passed target.",
      "          // grow belongs to the main agent's realm, so its RangeError does too.",
      "          if (e.name !== \"RangeError\" || sab.byteLength <= target) problem = String(e);",
      "        }",
      "        const length = sab.byteLength;",
      "        if (length < last) problem = \"byteLength went from \" + last + \" to \" + length;",
      "        last = length;",
      "        if (problem !== \"\") break;",
      "      }",
      "      $262.agent.report(problem === \"\" ? \"done\" : problem);",
      "      $262.agent.leaving();",
      "    });",
      "  `);",
      "}",
      "$262.agent.broadcast(sab);",
      "const reports = [];",
      "for (const _ of Array.from({ length: 60000 })) {",
      "  const report = $262.agent.getReport();",
      "  if (report !== null) reports.push(report);",
      "  if (reports.length === 2) break;",
      "  $262.agent.sleep(1);",
      "}",
      "if (reports.length !== 2 || reports.some((r) => r !== \"done\")) throw new Error(\"agents reported \" + JSON.stringify(reports));",
      "if (sab.byteLength !== MAX) throw new Error(\"byteLength \" + sab.byteLength + \", expected \" + MAX);",
      "",
    ].join("\n"));
    const out = join(tmp, "sab-grow-agents.json");
    const proc = Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "built-ins",
        "--jobs=1",
        "--output", out,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 120_000 },
    );
    const report = JSON.parse(readFileSync(out, "utf8"));
    const results = report.results ?? [];
    // Two files, each run twice (non-strict, then strict): four passing runs.
    if (proc.exitCode !== 0 || results.length !== 4 ||
        results.some((result: { status: string }) => result.status !== "PASS")) {
      throw new Error(
        `growing a SharedArrayBuffer under other agents should keep their writes and grows, got exit ${proc.exitCode}: ` +
        `${JSON.stringify(results)}\n${proc.stderr.toString()}`,
      );
    }
    const byFile = test262RunsByFile(report);
    for (const id of ["built-ins/sab-grow-keeps-writes.js", "built-ins/sab-racing-grows.js"])
      expectTest262Runs(byFile, id, [], ["PASS", ""]);
  } finally {
    clean(tmp);
  }
});

type Test262Run = { id: string; mode: string; status: string; message?: string; diagnostic?: string };

/** A report's runs, by file id and then by mode ("non-strict" or "strict"). */
function test262RunsByFile(report: { results: Test262Run[] }): Map<string, Map<string, Test262Run>> {
  const byFile = new Map<string, Map<string, Test262Run>>();
  for (const run of report.results) {
    if (run.mode !== "non-strict" && run.mode !== "strict")
      throw new Error(`test262 run has an invalid mode: ${JSON.stringify(run)}`);
    const modes = byFile.get(run.id) ?? new Map<string, Test262Run>();
    if (modes.has(run.mode)) throw new Error(`test262 run is duplicated: ${JSON.stringify(run)}`);
    modes.set(run.mode, run);
    byFile.set(run.id, modes);
  }
  return byFile;
}

/**
 * Checks every run of each file: an expectation is either one [status,
 * fragment] for every run, or one per mode, which also fixes the modes the
 * file runs in. Without per-mode expectations a file runs in both modes
 * unless its flags (module, raw, onlyStrict, noStrict) name one.
 */
type Test262Expectation = [string, string] | Record<string, [string, string]>;
function expectTest262Runs(
  byFile: Map<string, Map<string, Test262Run>>,
  id: string,
  flags: string[],
  expected: Test262Expectation,
): void {
  const runs = byFile.get(id);
  let modes: string[];
  if (!Array.isArray(expected)) modes = Object.keys(expected).sort();
  // The precedence docs/test262.md ("Strict mode") gives.
  else if (flags.includes("module")) modes = ["strict"];
  else if (flags.includes("raw")) modes = ["non-strict"];
  else if (flags.includes("onlyStrict")) modes = ["strict"];
  else if (flags.includes("noStrict")) modes = ["non-strict"];
  else modes = ["non-strict", "strict"];
  const actualModes = Array.from(runs?.keys() ?? []).sort();
  if (JSON.stringify(actualModes) !== JSON.stringify(modes))
    throw new Error(`${id}: expected runs ${JSON.stringify(modes)}, got ${JSON.stringify(actualModes)}`);
  for (const mode of modes) {
    const [status, fragment] = Array.isArray(expected) ? expected : expected[mode];
    const result = runs!.get(mode)!;
    if (result.status !== status || !(result.message ?? "").includes(fragment))
      throw new Error(`${id} (${mode}): expected ${status} "${fragment}", got ${JSON.stringify(result)}`);
  }
}

await section("test262 runner: negative tests need the expected error in the expected phase...", async () => {
  // #1571: a parse or resolution negative passes only when the source is
  // rejected before evaluation with negative.type. A body that runs reaches
  // the harness $DONOTEVALUATE() and fails instead of passing on its throw.
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "language");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), [
      "function $DONOTEVALUATE() {",
      '  throw "Test262: This statement should not be evaluated.";',
      "}",
      "",
    ].join("\n"));
    writeFileSync(join(harness, "assert.js"), "");
    const negative = (phase: string, type: string, flags: string[] = []) => [
      "/*---",
      "negative:",
      `  phase: ${phase}`,
      `  type: ${type}`,
      ...(flags.length > 0 ? [`flags: [${flags.join(", ")}]`] : []),
      "---*/",
    ];
    const cases: [string, string[], string, string][] = [
      // [file, source lines, expected status, expected message fragment]
      ["parse-rejected.js", [...negative("parse", "SyntaxError"), "$DONOTEVALUATE();", "var = ;"], "PASS", ""],
      ["parse-missed.js", [...negative("parse", "SyntaxError"), "$DONOTEVALUATE();", "var x = 1;"], "FAIL", "$DONOTEVALUATE reached"],
      ["parse-clean.js", [...negative("parse", "SyntaxError"), "var x = 1;"], "FAIL", "body executed cleanly"],
      ["parse-js-throw.js", [...negative("parse", "SyntaxError"), 'throw new SyntaxError("late");'], "FAIL", "thrown as a JS value during evaluation"],
      ["parse-wrong-type.js", [...negative("parse", "ReferenceError"), "$DONOTEVALUATE();", "var = ;"], "FAIL", "got SyntaxError"],
      ["parse-strict.js", [...negative("parse", "SyntaxError", ["onlyStrict"]), "$DONOTEVALUATE();", "var public = 1;"], "PASS", ""],
      ["parse-raw-missed.js", [...negative("parse", "SyntaxError", ["raw"]), 'throw "Test262: This statement should not be evaluated.";', "var x = 1;"], "FAIL", "$DONOTEVALUATE reached"],
      // raw gets no harness, so $DONOTEVALUATE is not even defined.
      ["parse-raw-no-harness.js", [...negative("parse", "SyntaxError", ["raw"]), "$DONOTEVALUATE();", "var x = 1;"], "FAIL", "ReferenceError was thrown as a JS value"],
      ["parse-module-missed.js", [...negative("parse", "SyntaxError", ["module"]), "$DONOTEVALUATE();", "export const a = 1;"], "FAIL", "$DONOTEVALUATE reached"],
      ["resolution-rejected.js", [...negative("resolution", "SyntaxError", ["module"]), "$DONOTEVALUATE();", "import { missing } from './resolution_FIXTURE.js';"], "PASS", ""],
      ["runtime-module.js", [...negative("runtime", "TypeError", ["module"]), "export {};", 'throw new TypeError("x");'], "PASS", ""],
      ["runtime-module-wrong-type.js", [...negative("runtime", "TypeError", ["module"]), "export {};", 'throw new RangeError("x");'], "FAIL", "got RangeError"],
      ["runtime-unresolvable.js", [...negative("runtime", "ReferenceError"), "unresolvable;"], "PASS", ""],
      ["runtime-none.js", [...negative("runtime", "ReferenceError"), "var x = 1;"], "FAIL", "none thrown"],
      // #2067: a runtime negative is graded on the test Script's own
      // completion, with no try wrapper to turn its top-level lexical
      // declarations into block-scoped ones, wherever the test lives.
      ["runtime-global-lexical.js", [...negative("runtime", "SyntaxError"), "let undefined;"], "PASS", ""],
      // raw source runs exactly as written: its own directive prologue
      // still opens the Script, which a wrapper in front of it would end.
      ["runtime-raw.js", ['"use strict";', ...negative("runtime", "ReferenceError", ["raw"]), "undeclaredInRaw = 1;"], "PASS", ""],
      // #2069: a runtime negative whose source does not parse is a
      // conformance failure, not wrapper-infra, raw or not.
      ["runtime-parse-error.js", [...negative("runtime", "Test262Error"), "var = ;"], "FAIL", "expected Test262Error, got SyntaxError"],
      ["runtime-raw-parse-error.js", [...negative("runtime", "Test262Error", ["raw"]), "var = ;"], "FAIL", "expected Test262Error, got SyntaxError"],
    ];
    writeFileSync(join(tests, "resolution_FIXTURE.js"), "export var present;\n");
    for (const [file, lines] of cases) writeFileSync(join(tests, file), lines.join("\n") + "\n");

    const out = join(tmp, "negative.json");
    Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "language",
        "--jobs=1",
        "--output", out,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
    );
    const report = JSON.parse(readFileSync(out, "utf8"));
    if (report.run?.gradingContract !== 4)
      throw new Error(`test262 report should publish gradingContract 4, got ${JSON.stringify(report.run)}`);
    const byFile = test262RunsByFile(report);
    for (const [file, lines, status, fragment] of cases) {
      const flagsLine = lines.find((line) => line.startsWith("flags: ")) ?? "";
      expectTest262Runs(byFile, `language/${file}`, flagsLine.slice("flags: ".length).replace(/[\[\]]/g, "").split(", "), [status, fragment]);
    }
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: harness includes run as separate non-strict Scripts before the test...", async () => {
  // #2067 (test262 INTERPRETING.md, "Strict Mode" and "includes"): each
  // harness file is a global Script of its own, evaluated before the test,
  // and a strict run puts "use strict" in front of the test's own source
  // only. A harness helper that relies on non-strict code keeps working
  // under onlyStrict and from a module test.
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "language");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), "function Test262Error(message) { this.message = message; }\n");
    writeFileSync(join(harness, "assert.js"), "");
    writeFileSync(join(harness, "doneprintHandle.js"), [
      "function $DONE(error) {",
      "  if (error) print('Test262:AsyncTestFailure:' + error.name + ': ' + error.message);",
      "  else print('Test262:AsyncTestComplete');",
      "}",
      "",
    ].join("\n"));
    writeFileSync(join(harness, "sloppyHelper.js"), [
      "var helperValue = 1;",
      "function sloppyAssign() {",
      "  sloppyGlobal = 7;",
      "  return this === globalThis;",
      "}",
      "",
    ].join("\n"));
    writeFileSync(join(harness, "brokenHelper.js"), "null.x;\n");
    writeFileSync(join(harness, "throwingHelper.js"), "function throwFromHelper() {\n  return null.x;\n}\n");
    writeFileSync(join(harness, "syntaxErrorHelper.js"), "var = ;\n");
    writeFileSync(join(harness, "lexicalA.js"), "let sharedLexical = 1;\n");
    writeFileSync(join(harness, "lexicalB.js"), "let sharedLexical = 2;\n");
    writeFileSync(join(harness, "countingHelper.js"), "globalThis.harnessRuns = (globalThis.harnessRuns || 0) + 1;\n");
    const test = (flags: string[], includes: string[], body: string[], frontmatter: string[] = []) => [
      "// Copyright",
      "/*---",
      "description: harness evaluation",
      ...(includes.length > 0 ? [`includes: [${includes.join(", ")}]`] : []),
      ...(flags.length > 0 ? [`flags: [${flags.join(", ")}]`] : []),
      ...frontmatter,
      "---*/",
      ...body,
    ];
    const harnessIsSloppy = [
      'if (!sloppyAssign()) throw new Error("harness this was not the global object");',
      'if (globalThis.sloppyGlobal !== 7) throw new Error("harness assignment did not create a global");',
      'if (globalThis.helperValue !== 1) throw new Error("harness var is not a global property");',
    ];
    const cases: [string, string[], string, string][] = [
      // [file, source lines, expected status, expected message fragment]
      ["strict-harness-sloppy.js", test(["onlyStrict"], ["sloppyHelper.js"], [
        ...harnessIsSloppy,
        "var threw = false;",
        "try { undeclaredInBody = 1; } catch (e) { threw = e instanceof ReferenceError; }",
        'if (!threw) throw new Error("the test body is not strict");',
      ]), "PASS", ""],
      ["module-harness-sloppy.js", test(["module"], ["sloppyHelper.js"], [...harnessIsSloppy, "export {};"]), "PASS", ""],
      // #2068: an unflagged test also runs strict, with the prefix on its
      // own source, where the assignment is a ReferenceError (see below).
      ["sloppy-body.js", test([], [], ["undeclaredInBody = 1;"]), "PASS", ""],
      // A harness Script that fails means the test never ran.
      ["broken-include.js", test([], ["brokenHelper.js"], ["var x = 1;"]), "WRAPPER_INFRA", "harness include brokenHelper.js failed"],
      // Positions are the test file's own lines, the frontmatter included.
      ["positions.js", test([], [], ["", "missingBinding;"]), "FAIL", "missingBinding"],
      // A module test is strict as module code: no prefix shifts its lines.
      ["positions-module.js", test(["module"], [], ["", "missingModuleBinding;"]), "FAIL", "missingModuleBinding"],
      ["helper-positions.js", test([], ["throwingHelper.js"], ["throwFromHelper();"]), "FAIL", "TypeError"],
      // A broken include is never the parse error a negative test expects.
      ["parse-broken-include.js", test([], ["syntaxErrorHelper.js"], ["var = ;"],
        ["negative:", "  phase: parse", "  type: SyntaxError"]), "WRAPPER_INFRA", "harness include syntaxErrorHelper.js failed"],
      // Each Script's global declarations are checked against the ones
      // earlier Scripts left (GlobalDeclarationInstantiation).
      ["harness-clash.js", test([], ["lexicalA.js", "lexicalB.js"], ["var x = 1;"]), "WRAPPER_INFRA", "harness include lexicalB.js failed"],
      ["body-redeclares-harness.js", test([], ["lexicalA.js"], ["let sharedLexical;"],
        ["negative:", "  phase: runtime", "  type: SyntaxError"]), "PASS", ""],
      // A module test's $262.evalScript runs a global Script too.
      ["module-evalscript.js", test(["module"], [], [
        '$262.evalScript("var fromEvalScript = 3;");',
        'if (globalThis.fromEvalScript !== 3) throw new Error("evalScript var is not a global property");',
        "export {};",
      ]), "PASS", ""],
      // ...against the realm's global environment, not the module's: the
      // Script's `this`, its free identifiers and its top-level lexical
      // declarations are the global ones (GlobalDeclarationInstantiation),
      // when the module reaches the host function through $262.
      ...[["$262.evalScript", "evalscript-wrapper"]].flatMap(
        ([call, name]): [string, string[], string, string][] => [
          [`module-${name}-this.js`, test(["module"], [], [
            `if (${call}("this") !== globalThis) throw new Error("evalScript this is not the global object");`,
            "export {};",
          ]), "PASS", ""],
          [`module-${name}-scope.js`, test(["module"], [], [
            'let moduleLexical = "module";',
            `if (${call}("typeof moduleLexical") !== "undefined") throw new Error("evalScript sees the module scope");`,
            // Not a redeclaration: the module's binding is not a global one.
            `${call}("let moduleLexical = \\'script\\'; class ScriptClass {}");`,
            'if (moduleLexical !== "module") throw new Error("evalScript replaced the module binding");',
            // The Script's lexical bindings persist in the global environment.
            `if (${call}("moduleLexical + typeof ScriptClass") !== "scriptfunction") throw new Error("evalScript lexical bindings are not global");`,
            "var threw = false;",
            `try { ${call}("let moduleLexical = 1;"); } catch (e) { threw = e instanceof SyntaxError; }`,
            'if (!threw) throw new Error("evalScript redeclaration was not a SyntaxError");',
            "export {};",
          ]), "PASS", ""],
        ]),
      // A test file imported as a module is just its own source: the
      // harness ran once, in the realm, before the test.
      ["self-import.js", test(["async"], ["countingHelper.js"], [
        "if (!globalThis.selfImportStarted) {",
        "  globalThis.selfImportStarted = true;",
        "  import('./self-import.js').then(() => {",
        "    if (globalThis.harnessRuns !== 1) throw new Error('harness ran ' + globalThis.harnessRuns + ' times');",
        "  }).then($DONE, $DONE);",
        "}",
      ]), "PASS", ""],
    ];
    for (const [file, lines] of cases) writeFileSync(join(tests, file), lines.join("\n") + "\n");

    const out = join(tmp, "harness.json");
    Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "language",
        "--jobs=1",
        "--output", out,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
    );
    const report = JSON.parse(readFileSync(out, "utf8"));
    const byFile = test262RunsByFile(report);
    const perMode: Record<string, Test262Expectation> = {
      "sloppy-body.js": { "non-strict": ["PASS", ""], strict: ["FAIL", "undeclaredInBody"] },
    };
    for (const [file, lines, status, fragment] of cases) {
      const flagsLine = lines.find((line) => line.startsWith("flags: ")) ?? "";
      expectTest262Runs(byFile, `language/${file}`, flagsLine.slice("flags: ".length).replace(/[\[\]]/g, "").split(", "),
        perMode[file] ?? [status, fragment]);
    }
    // The strict run's prefix is one line, so its positions are one past the file's.
    const positions = byFile.get("language/positions.js");
    if (!(positions?.get("non-strict")?.diagnostic ?? "").includes("positions.js:6:1") ||
        !(positions?.get("strict")?.diagnostic ?? "").includes("positions.js:7:1"))
      throw new Error(`positions.js should report line 6, and line 7 when strict, got ${JSON.stringify([...positions?.values() ?? []])}`);
    const modulePositions = byFile.get("language/positions-module.js")?.get("strict");
    if (!(modulePositions?.diagnostic ?? "").includes("positions-module.js:7:1"))
      throw new Error(`positions-module.js should report the file's own line 7, got ${JSON.stringify(modulePositions)}`);
    // An error a harness function raises names the harness file it came from.
    for (const helperPositions of byFile.get("language/helper-positions.js")?.values() ?? [])
      if (!(helperPositions.diagnostic ?? "").includes("throwingHelper.js:2:"))
        throw new Error(`helper-positions.js should report throwingHelper.js:2, got ${JSON.stringify(helperPositions)}`);
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: frontmatter flags, inline or a block list, decide the modes a test runs in...", async () => {
  // #2068 (INTERPRETING.md, "Strict Mode" and "flags"): an unflagged Script
  // test runs twice, non-strict and then strict; noStrict and raw run once,
  // non-strict; onlyStrict runs once, strict; module runs once, as module
  // code. Flags appear inline (`flags: [noStrict]`) or as a YAML block list,
  // which staging/sm uses, and both forms must decide the same modes. Every
  // body throws a message naming the strictness it actually ran in.
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "staging");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), "");
    writeFileSync(join(harness, "assert.js"), "");
    const body = [
      "var ranStrict = (function () { return this === undefined; })();",
      'throw new Error(ranStrict ? "ran strict" : "ran non-strict");',
    ];
    const inline = (flags: string[]) => ["/*---", "description: flag forms", `flags: [${flags.join(", ")}]`, "---*/", ...body];
    const block = (flags: string[]) => ["/*---", "description: flag forms", "flags:", ...flags.map((flag) => `  - ${flag}`), "---*/", ...body];
    const nonStrict: Test262Expectation = { "non-strict": ["FAIL", "ran non-strict"] };
    const strict: Test262Expectation = { strict: ["FAIL", "ran strict"] };
    const both: Test262Expectation = { "non-strict": ["FAIL", "ran non-strict"], strict: ["FAIL", "ran strict"] };
    const cases: [string, string[], Test262Expectation][] = [
      ["unflagged.js", ["/*---", "description: flag forms", "---*/", ...body], both],
      ["inline-other-flag.js", inline(["CanBlockIsFalse"]), both],
      ["block-other-flag.js", block(["CanBlockIsFalse"]), both],
      ["inline-no-strict.js", inline(["noStrict"]), nonStrict],
      ["block-no-strict.js", block(["noStrict"]), nonStrict],
      ["block-no-strict-second.js", block(["CanBlockIsFalse", "noStrict"]), nonStrict],
      ["inline-only-strict.js", inline(["onlyStrict"]), strict],
      ["block-only-strict.js", block(["onlyStrict"]), strict],
      ["inline-module.js", inline(["module"]), strict],
      ["block-module.js", block(["module"]), strict],
      ["inline-raw.js", inline(["raw"]), nonStrict],
      ["block-raw.js", block(["raw"]), nonStrict],
    ];
    for (const [file, lines] of cases) writeFileSync(join(tests, file), lines.join("\n") + "\n");

    const out = join(tmp, "flags.json");
    Bun.spawnSync(
      [TEST262RUNNER, "--suite-dir", suite, "--categories", "staging", "--jobs=2", "--output", out],
      { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
    );
    const report = JSON.parse(readFileSync(out, "utf8"));
    const byFile = test262RunsByFile(report);
    for (const [file, , expected] of cases) expectTest262Runs(byFile, `staging/${file}`, [], expected);
    // Files are counted once; runs once per mode, also per category.
    const runs = cases.reduce((total, [, , expected]) => total + Object.keys(expected).length, 0);
    const strictRuns = cases.filter(([, , expected]) => "strict" in expected).length;
    const summary = report.summary;
    const category = summary.byCategory.find((entry: { category: string }) => entry.category === "staging");
    if (summary.totalDiscovered !== cases.length || summary.totalRun !== runs ||
        summary.byMode?.strict?.run !== strictRuns || summary.byMode?.["non-strict"]?.run !== runs - strictRuns ||
        summary.byMode.strict.failed !== strictRuns || category?.run !== runs ||
        category?.byMode?.strict?.run !== strictRuns)
      throw new Error(`test262 summary should count ${cases.length} files and ${runs} runs (${strictRuns} strict): ${JSON.stringify(summary)}`);
  } finally {
    clean(tmp);
  }
});

await section("test262 comment: runs compare by file and mode, so a strict-only regression blocks...", async () => {
  const tmp = makeTmp();
  try {
    type Run = { id: string; mode?: string; status: string };
    const counts = (results: Run[]) => {
      const passed = results.filter((r) => r.status === "PASS").length;
      return { run: results.length, passed, failed: results.length - passed, wrapperInfra: 0, timeouts: 0 };
    };
    const report = (results: Run[], gradingContract: number) => {
      const passed = results.filter((r) => r.status === "PASS").length;
      // Reports graded before contract 4 have no per-mode counts.
      const byMode = gradingContract < 4 ? undefined : {
        "non-strict": counts(results.filter((r) => r.mode === "non-strict")),
        strict: counts(results.filter((r) => r.mode === "strict")),
      };
      return {
        summary: {
          totalDiscovered: new Set(results.map((r) => r.id)).size, totalRun: results.length, passed,
          failed: results.length - passed, wrapperInfraFailures: 0, timeouts: 0, durationSeconds: 1,
          byMode,
          byCategory: [{ category: "language", ...counts(results), byMode }],
        },
        results: results.map((r) => ({ ...r, durationMs: 1 })),
        run: { gradingContract },
      };
    };
    const write = (name: string, value: unknown) => {
      const path = join(tmp, name);
      writeFileSync(path, JSON.stringify(value));
      return path;
    };
    const baseline = write("baseline.json", report([
      { id: "language/a.js", mode: "non-strict", status: "PASS" },
      { id: "language/a.js", mode: "strict", status: "PASS" },
      { id: "language/b.js", mode: "non-strict", status: "PASS" },
      { id: "language/b.js", mode: "strict", status: "FAIL" },
    ], 4));
    const comment = (results: string, base: string) => Bun.spawnSync(
      ["bun", "scripts/run_test262_suite.ts", "--comment", results, base],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    // a.js regresses in strict mode only; b.js keeps its strict failure.
    const strictRegression = comment(write("strict.json", report([
      { id: "language/a.js", mode: "non-strict", status: "PASS" },
      { id: "language/a.js", mode: "strict", status: "FAIL" },
      { id: "language/b.js", mode: "non-strict", status: "PASS" },
      { id: "language/b.js", mode: "strict", status: "FAIL" },
    ], 4)), baseline);
    const strictMarkdown = strictRegression.stdout.toString();
    if (strictRegression.exitCode !== 1 || !strictMarkdown.includes("`language/a.js (strict)`") ||
        strictMarkdown.includes("`language/a.js (non-strict)`") || strictMarkdown.includes("`language/b.js"))
      throw new Error(`a strict-only PASS -> FAIL should block and name the strict run: ${strictMarkdown}`);
    // The per-mode rows carry their own deltas against a baseline that has them.
    if (!strictMarkdown.includes("| _strict runs_ | 2 | 0 | -1 |") ||
        !strictMarkdown.includes("| _non-strict runs_ | 2 | 2 | ±0 |"))
      throw new Error(`the comment should render per-mode rows with deltas: ${strictMarkdown}`);
    // A contract-3 baseline ran each file once and records no mode: that run
    // pairs with the file's only run (only.js is onlyStrict, so strict) or
    // its non-strict run. a.js's new strict run has no counterpart and is
    // new, not a transition. The contract changed, so nothing blocks.
    const legacyBaseline = write("legacy.json", report([
      { id: "language/a.js", status: "PASS" },
      { id: "language/only.js", status: "PASS" },
    ], 3));
    const legacy = comment(write("after-legacy.json", report([
      { id: "language/a.js", mode: "non-strict", status: "PASS" },
      { id: "language/a.js", mode: "strict", status: "FAIL" },
      { id: "language/only.js", mode: "strict", status: "FAIL" },
    ], 4)), legacyBaseline);
    const legacyMarkdown = legacy.stdout.toString();
    if (legacy.exitCode !== 0 || !legacyMarkdown.includes("Grading contract changed (v3 → v4)") ||
        !legacyMarkdown.includes("`language/only.js (strict)`") || legacyMarkdown.includes("`language/a.js"))
      throw new Error(`a contract-3 baseline should pair each run with the file's only or non-strict run: ${legacyMarkdown}`);
    // A baseline without per-mode counts shows the per-mode deltas as new.
    if (!legacyMarkdown.includes("| _strict runs_ | 2 | 0 | 🆕 |"))
      throw new Error(`per-mode rows against a baseline without them should show 🆕: ${legacyMarkdown}`);
  } finally {
    clean(tmp);
  }
});

await section("test262 comment: a grading-contract change reports but does not block...", async () => {
  const tmp = makeTmp();
  try {
    const report = (status: string, gradingContract?: number) => ({
      summary: {
        totalDiscovered: 1, totalRun: 1, passed: status === "PASS" ? 1 : 0,
        failed: status === "PASS" ? 0 : 1, wrapperInfraFailures: 0, timeouts: 0,
        durationSeconds: 1,
        byCategory: [{ category: "language", run: 1, passed: status === "PASS" ? 1 : 0,
          failed: status === "PASS" ? 0 : 1, wrapperInfra: 0, timeouts: 0 }],
      },
      results: [{ id: "language/a.js", status, durationMs: 1 }],
      run: gradingContract === undefined ? {} : { gradingContract },
    });
    const baseline = join(tmp, "baseline.json");
    const sameContract = join(tmp, "same.json");
    const newContract = join(tmp, "new.json");
    writeFileSync(baseline, JSON.stringify(report("PASS")));
    writeFileSync(sameContract, JSON.stringify(report("FAIL", 1)));
    writeFileSync(newContract, JSON.stringify(report("FAIL", 2)));
    const comment = (results: string) => Bun.spawnSync(
      ["bun", "scripts/run_test262_suite.ts", "--comment", results, baseline],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    const blocked = comment(sameContract);
    if (blocked.exitCode !== 1 || !blocked.stdout.toString().includes("Regression vs cached"))
      throw new Error(`same-contract PASS -> FAIL should block: ${blocked.stdout.toString()}`);
    const reported = comment(newContract);
    const markdown = reported.stdout.toString();
    if (reported.exitCode !== 0 || !markdown.includes("Grading contract changed (v1 → v2)") ||
        !markdown.includes("language/a.js"))
      throw new Error(`contract-change PASS -> FAIL should be reported, not block: ${markdown}`);
  } finally {
    clean(tmp);
  }
});

await section("test262 runner: deterministic shards merge into one complete report...", async () => {
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "built-ins");
    const profileDir = join(tmp, "profiles");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), "");
    writeFileSync(join(harness, "assert.js"), "");
    for (let index = 0; index < 12; index++) {
      const source = index === 0
        ? [
            "if (typeof $262 !== 'object') throw new Error('missing test262 host');",
            "if (typeof $262.createRealm !== 'function') throw new Error('missing createRealm');",
            "const child = $262.createRealm();",
            "child.evalScript('globalThis.answer = 42;');",
            "if (child.global.answer !== 42) throw new Error('child realm eval failed');",
            "const segmenterTag = Object.getOwnPropertyDescriptor(",
            "  Intl.Segmenter.prototype, Symbol.toStringTag);",
            "if (segmenterTag.value !== 'Intl.Segmenter')",
            "  throw new Error('warm-up realm data leaked into worker');",
            "",
          ].join("\n")
        : "var value = 1 + 1;\n";
      writeFileSync(join(tests, `shard-${index}.js`), source);
    }

    const shardReports: string[] = [];
    const seenTests = new Set<string>();
    const seenFiles = new Map<string, number[]>();
    for (let shard = 0; shard < 4; shard++) {
      const reportPath = join(tmp, `shard-${shard}.json`);
      shardReports.push(reportPath);
      const proc = Bun.spawnSync(
        [
          TEST262RUNNER,
          "--suite-dir", suite,
          "--categories", "built-ins",
          "--jobs=1",
          "--profile-dir", profileDir,
          "--shard-index", String(shard),
          "--shard-count", "4",
          "--output", reportPath,
        ],
        { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
      );
      if (proc.exitCode !== 0) {
        throw new Error(
          `test262 shard ${shard} should pass, got ${proc.exitCode}: ${proc.stderr.toString()}`,
        );
      }
      const report = JSON.parse(readFileSync(reportPath, "utf8"));
      if (report.shard?.index !== shard || report.shard?.count !== 4) {
        throw new Error(`test262 shard metadata is incorrect: ${JSON.stringify(report.shard)}`);
      }
      if (report.summary.totalDiscovered !== 12) {
        throw new Error(`test262 shard should preserve global discovery count: ${JSON.stringify(report.summary)}`);
      }
      // The runner records the runs it planned, which the merge checks.
      for (const mode of ["non-strict", "strict"]) {
        const held = report.results.filter((result: { mode: string }) => result.mode === mode).length;
        if (report.summary.expectedRuns?.[mode] !== held)
          throw new Error(`test262 shard ${shard} should plan the ${held} ${mode} runs it holds: ${JSON.stringify(report.summary.expectedRuns)}`);
      }
      for (const result of report.results) {
        const run = `${result.id} (${result.mode})`;
        if (seenTests.has(run)) {
          throw new Error(`test262 shard duplicated ${run}`);
        }
        seenTests.add(run);
        // Sharding is by file, so both runs of a file share a shard.
        seenFiles.set(result.id, [...(seenFiles.get(result.id) ?? []), shard]);
      }
    }
    // Each of the 12 unflagged files runs non-strict and strict.
    if (seenTests.size !== 24 || seenFiles.size !== 12 ||
        [...seenFiles.values()].some((shards) => shards.length !== 2 || shards[0] !== shards[1])) {
      throw new Error(`test262 shards should cover both runs of all 12 tests in one shard each, got ${JSON.stringify([...seenFiles])}`);
    }
    if (existsSync(join(profileDir, "aggregate.json"))) {
      throw new Error("individual test262 shards must not write partial profile aggregates");
    }

    const mergedPath = join(tmp, "merged.json");
    const profileSummaryPath = join(tmp, "profile-summary.json");
    const profileMarkdownPath = join(tmp, "profile-summary.md");
    const mergeProc = Bun.spawnSync(
      [
        "bun",
        "scripts/run_test262_suite.ts",
        "--merge-shards",
        "--output", mergedPath,
        "--profile-dir", profileDir,
        "--profile-summary-output", profileSummaryPath,
        "--profile-markdown-output", profileMarkdownPath,
        ...shardReports,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
    );
    if (mergeProc.exitCode !== 0) {
      throw new Error(
        `test262 shard merge should pass, got ${mergeProc.exitCode}: ${mergeProc.stderr.toString()}`,
      );
    }
    const merged = JSON.parse(readFileSync(mergedPath, "utf8"));
    if (merged.summary.totalDiscovered !== 12 || merged.summary.totalRun !== 24 ||
        merged.summary.passed !== 24 || merged.results?.length !== 24 || merged.run?.jobs !== 4 ||
        merged.summary.byMode?.strict?.passed !== 12 || merged.summary.byMode?.["non-strict"]?.passed !== 12 ||
        merged.summary.byCategory?.[0]?.byMode?.strict?.run !== 12) {
      throw new Error(`test262 merged report is incomplete: ${JSON.stringify(merged.summary)}`);
    }
    // Merged runs are ordered by file, then non-strict before strict.
    if (merged.results[0].id !== merged.results[1].id ||
        merged.results[0].mode !== "non-strict" || merged.results[1].mode !== "strict") {
      throw new Error(`test262 merged runs should be ordered by file and mode: ${JSON.stringify(merged.results.slice(0, 2))}`);
    }
    // A strict run keeps a profile of its own beside the non-strict one.
    if (!existsSync(join(profileDir, "per-test", "built-ins", "shard-0.js.profile.json")) ||
        !existsSync(join(profileDir, "per-test", "built-ins", "shard-0.js.strict.profile.json"))) {
      throw new Error("test262 should write a profile for each run of a file");
    }
    const profileSummary = JSON.parse(readFileSync(profileSummaryPath, "utf8"));
    if (profileSummary.profileCount !== 24 ||
        profileSummary.missingProfileCount !== 0 ||
        !existsSync(profileMarkdownPath)) {
      throw new Error(
        `test262 merged profile report is incomplete: ${JSON.stringify(profileSummary)}`,
      );
    }

    const duplicateProc = Bun.spawnSync(
      [
        "bun",
        "scripts/run_test262_suite.ts",
        "--merge-shards",
        "--output", join(tmp, "invalid.json"),
        shardReports[0],
        shardReports[0],
        shardReports[2],
        shardReports[3],
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    if (duplicateProc.exitCode !== 1 ||
        !duplicateProc.stderr.toString().includes("Duplicate or invalid shard index")) {
      throw new Error(
        `test262 merge should reject duplicate shards: ${duplicateProc.stderr.toString()}`,
      );
    }

    // Runs are unique by file and mode: a second strict run of a file is a
    // duplicate even though the file's non-strict run shares its id.
    const duplicateShard = shardReports.findIndex((path) =>
      JSON.parse(readFileSync(path, "utf8")).results.length > 0);
    const duplicateRun = JSON.parse(readFileSync(shardReports[duplicateShard], "utf8"));
    const strictRun = duplicateRun.results.find((result: { mode: string }) => result.mode === "strict");
    duplicateRun.results.push({ ...strictRun });
    duplicateRun.summary.totalRun = duplicateRun.results.length;
    // Plan the extra run too, so the shard's own counts agree and only the
    // duplicate check can reject it.
    duplicateRun.summary.expectedRuns.strict++;
    const duplicateRunPath = join(tmp, "duplicate-run.json");
    writeFileSync(duplicateRunPath, JSON.stringify(duplicateRun));
    const duplicateRunProc = Bun.spawnSync(
      [
        "bun",
        "scripts/run_test262_suite.ts",
        "--merge-shards",
        "--output", join(tmp, "duplicate-run-merged.json"),
        ...shardReports.map((path, index) => index === duplicateShard ? duplicateRunPath : path),
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    if (duplicateRunProc.exitCode !== 1 ||
        !duplicateRunProc.stderr.toString().includes(`Duplicate test result ${strictRun.id} (strict)`)) {
      throw new Error(
        `test262 merge should reject a duplicated strict run: ${duplicateRunProc.stderr.toString()}`,
      );
    }

    // Coverage counts files: a shard that lost every run of a file leaves the
    // merged set incomplete. A run's mode must be one of the two modes.
    const mergeReplacingShard = (name: string, edit: (report: any) => void) => {
      const report = JSON.parse(readFileSync(shardReports[duplicateShard], "utf8"));
      edit(report);
      report.summary.totalRun = report.results.length;
      const path = join(tmp, `${name}.json`);
      writeFileSync(path, JSON.stringify(report));
      return Bun.spawnSync(
        [
          "bun", "scripts/run_test262_suite.ts", "--merge-shards", "--output", join(tmp, `${name}-merged.json`),
          ...shardReports.map((shardPath, index) => index === duplicateShard ? path : shardPath),
        ],
        { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
      );
    };
    const lostFileProc = mergeReplacingShard("lost-file", (report) => {
      report.results = report.results.filter((result: { id: string }) => result.id !== strictRun.id);
      // The shard also dropped the file's runs from its plan, so only the
      // by-file completeness check can see that the file is gone.
      for (const mode of ["non-strict", "strict"])
        report.summary.expectedRuns[mode] = report.results.filter((result: { mode: string }) => result.mode === mode).length;
    });
    if (lostFileProc.exitCode !== 1 ||
        !lostFileProc.stderr.toString().includes("Incomplete result set: discovered 12 files, merged runs of 11")) {
      throw new Error(`test262 merge should reject a lost file: ${lostFileProc.stderr.toString()}`);
    }
    // A shard that lost only the strict run of a file still has the file's
    // non-strict run, so the by-file check passes; the runs the runner planned
    // for the shard catch it, and so does a result with no mode.
    const lostStrictProc = mergeReplacingShard("lost-strict", (report) => {
      report.results = report.results.filter((result: { id: string; mode: string }) =>
        !(result.id === strictRun.id && result.mode === "strict"));
    });
    if (lostStrictProc.exitCode !== 1 ||
        !lostStrictProc.stderr.toString().includes("strict runs were planned, but the results hold")) {
      throw new Error(`test262 merge should reject a shard missing a strict run: ${lostStrictProc.stderr.toString()}`);
    }
    const noModeProc = mergeReplacingShard("no-mode", (report) => {
      delete report.results[0].mode;
    });
    if (noModeProc.exitCode !== 1 ||
        !noModeProc.stderr.toString().includes(`result ${duplicateRun.results[0].id} has no mode`)) {
      throw new Error(`test262 merge should reject a contract-4 result without a mode: ${noModeProc.stderr.toString()}`);
    }
    const noPlanProc = mergeReplacingShard("no-plan", (report) => {
      delete report.summary.expectedRuns;
    });
    if (noPlanProc.exitCode !== 1 ||
        !noPlanProc.stderr.toString().includes("summary.expectedRuns has no non-strict count")) {
      throw new Error(`test262 merge should reject a shard without its planned runs: ${noPlanProc.stderr.toString()}`);
    }
    const badModeProc = mergeReplacingShard("bad-mode", (report) => {
      report.results[0].mode = "sloppy";
    });
    if (badModeProc.exitCode !== 1 ||
        !badModeProc.stderr.toString().includes('Invalid strictness mode "sloppy"')) {
      throw new Error(`test262 merge should reject an unknown mode: ${badModeProc.stderr.toString()}`);
    }

    const missingProc = Bun.spawnSync(
      [
        "bun",
        "scripts/run_test262_suite.ts",
        "--merge-shards",
        "--output", join(tmp, "missing.json"),
        shardReports[0],
        shardReports[1],
        shardReports[3],
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    if (missingProc.exitCode !== 1 ||
        !missingProc.stderr.toString().includes("Expected 4 shard reports, got 3; missing shards: 2")) {
      throw new Error(
        `test262 merge should name the missing shard: ${missingProc.stderr.toString()}`,
      );
    }

    const noneProc = Bun.spawnSync(
      [
        "bun",
        "scripts/run_test262_suite.ts",
        "--merge-shards",
        "--output", join(tmp, "none.json"),
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
    );
    if (noneProc.exitCode !== 1 ||
        !noneProc.stderr.toString().includes("found no shard reports: every shard is missing")) {
      throw new Error(
        `test262 merge should fail when every shard is missing: ${noneProc.stderr.toString()}`,
      );
    }

    // A stored report from another execution mode must not merge with
    // bytecode shards; one that records "bytecode" still merges.
    const shardWithMode = (path: string, mode: string): string => {
      const report = JSON.parse(readFileSync(path, "utf8"));
      report.run.mode = mode;
      const modePath = join(tmp, `${mode}-${report.shard.index}.json`);
      writeFileSync(modePath, JSON.stringify(report));
      return modePath;
    };
    const mergeWithFirst = (firstShard: string) =>
      Bun.spawnSync(
        [
          "bun",
          "scripts/run_test262_suite.ts",
          "--merge-shards",
          "--output", join(tmp, "mode-merged.json"),
          firstShard,
          ...shardReports.slice(1),
        ],
        { stdout: "pipe", stderr: "pipe", timeout: 10_000 },
      );
    const interpretedProc = mergeWithFirst(shardWithMode(shardReports[0], "interpreted"));
    if (interpretedProc.exitCode !== 1 ||
        !interpretedProc.stderr.toString().includes('run mode "interpreted" is not "bytecode"')) {
      throw new Error(
        `test262 merge should reject an interpreted shard report, got ${interpretedProc.exitCode}: ` +
          interpretedProc.stderr.toString(),
      );
    }
    const bytecodeProc = mergeWithFirst(shardWithMode(shardReports[0], "bytecode"));
    if (bytecodeProc.exitCode !== 0) {
      throw new Error(
        `test262 merge should accept a shard report recording bytecode, got ${bytecodeProc.exitCode}: ` +
          bytecodeProc.stderr.toString(),
      );
    }
  } finally {
    clean(tmp);
  }
});

await section("Test262 Runner: child realms expose host records...", async () => {
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode([
      "const child = $262.createRealm();",
      "print(typeof child.evalScript);",
      "print(typeof child.createRealm);",
      "child.evalScript('globalThis.childRealmValue = 42;');",
      "print(child.global.childRealmValue);",
      "print(typeof globalThis.childRealmValue);",
      "const grandchild = child.createRealm();",
      "print(typeof grandchild.evalScript);",
      "print(typeof grandchild.createRealm);",
      "print(grandchild.global.Object !== child.global.Object);",
      "print(grandchild.global.Object !== Object);",
      "grandchild.evalScript('globalThis.grandchildRealmValue = 43;');",
      "print(grandchild.global.grandchildRealmValue);",
      "print(typeof child.global.grandchildRealmValue);",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = [
    "function",
    "function",
    "42",
    "undefined",
    "function",
    "function",
    "true",
    "true",
    "43",
    "undefined",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 child realm probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 child realm hooks got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: child realm globals expose host hooks...", async () => {
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode([
      "const child = $262.createRealm();",
      "print(typeof child.global.$262);",
      "print(typeof child.global.$262.createRealm);",
      "print(typeof child.global.$262.evalScript);",
      "print(typeof child.global.eval);",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = [
    "object",
    "function",
    "function",
    "function",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 child global hook probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 child global hooks got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: cross-realm weak constructors use the newTarget realm prototype...", async () => {
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host", "--compat-function"], {
    stdin: new TextEncoder().encode([
      "const child = $262.createRealm();",
      "child.evalScript('function NewTarget() {} NewTarget.prototype = null; globalThis.NewTarget = NewTarget;');",
      "const newTarget = child.global.NewTarget;",
      "const weakRef = Reflect.construct(WeakRef, [{}], newTarget);",
      "print(Object.getPrototypeOf(weakRef) === child.global.WeakRef.prototype);",
      "const registry = Reflect.construct(FinalizationRegistry, [() => {}], newTarget);",
      "print(Object.getPrototypeOf(registry) === child.global.FinalizationRegistry.prototype);",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare cross-realm weak constructor probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== "true\ntrue")
    throw new Error(`Bare cross-realm weak constructor prototype mismatch: ${proc.stdout.toString()}`);
});

// A built-in belongs to the realm that created it and runs there. Called from
// another realm it has to hand control back to the caller's: the array literal
// evaluated straight after the call must take the caller's Array.prototype.
// Nothing may be called between the two, because calling one of the caller's
// own built-ins would put the caller's realm back by itself.
await section("Test262 Runner: calling another realm's built-in returns to the caller's realm...", async () => {
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode([
      "const child = $262.createRealm();",
      "const childAbs = child.global.Math.abs;",
      "const magnitude = childAbs(-3);",
      "const after = [];",
      "print(magnitude);",
      "print(Object.getPrototypeOf(after) === Array.prototype);",
      "print(Object.getPrototypeOf(after) === child.global.Array.prototype);",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner cross-realm built-in call exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== "3\ntrue\nfalse")
    throw new Error(`Test262 Runner stayed in the callee's realm after a cross-realm built-in call: ${proc.stdout.toString()}`);
});

// A function created by direct eval writes the locals of the function that
// called eval, also after the eval call has returned. An operand read of such
// a local has to see the write: under a host with direct eval
// the bytecode compiler does not read a let binding or a parameter straight
// from its register.
await section("Test262 Runner: operands see writes made by functions that direct eval created...", async () => {
  const proc = Bun.spawnSync(
    [TEST262RUNNER, "--eval-host", "--compat-function", "--compat-var", "--compat-traditional-for-loop"],
    {
      stdin: new TextEncoder().encode([
        "var out = [];",
        'function afterEval(a) { let x = a; let w = eval("(function(v) { x = v; return 1; })"); return x + w(50); }',
        'out.push("afterEval " + afterEval(1));',
        'function inLoop(a) { let x = a; let w = eval("(function(v) { x = v; return 1; })"); let r = []; for (let i = 0; i < 2; i++) { r.push(x + w(i * 10)); } return r.join(); }',
        'out.push("inLoop " + inLoop(1));',
        'function createdInLoop(a) { let x = a; let r = []; let w = null; for (let i = 0; i < 3; i++) { r.push(x + (w ? w(i * 10) : 0)); w = eval("(function(v) { x = v; return 1; })"); } return r.join(); }',
        'out.push("createdInLoop " + createdInLoop(1));',
        'function inOperand(a) { let x = a; x += eval("x = 100; 1"); let y = x * (eval("x = 7"), 2); return x + "," + y; }',
        'out.push("inOperand " + inOperand(1));',
        // The writer outlives the call that created it, and the second call
        // reads its operand before it reaches its own eval.
        "var saved;",
        'function beforeEval(a, first) { let x = a; const r = x + (saved ? saved(50) : 0); if (first) saved = eval("(function(v) { x = v; return 1; })"); return r; }',
        'out.push("beforeEval " + beforeEval(1, true) + " " + beforeEval(1, false));',
        'print(out.join("\\n"));',
        "",
      ].join("\n")),
      stdout: "pipe",
      stderr: "pipe",
    },
  );
  const expected = ["afterEval 2", "inLoop 2,1", "createdInLoop 1,2,11", "inOperand 7,4", "beforeEval 1 2"].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner eval-created writer probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 Runner operands missed a write by eval-created code: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: bytecode eval is direct eval...", async () => {
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode([
      "{",
      "  let x = 41;",
      "  print(eval('x + 1'));",
      "  eval('x = 7');",
      "  print(x);",
      "  const shadow = () => { const eval = (source) => 'shadow:' + source; return eval('x'); };",
      "  print(shadow());",
      "}",
      "{",
      "  let y = 3;",
      "  const f = () => eval('y + 4');",
      "  print(f());",
      "}",
      "{",
      "  const update = () => { let local = 1; print(eval('local = 2; local;')); print(local); return local; };",
      "  print(update());",
      "}",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = "42\n7\nshadow:x\n7\n2\n2\n2";
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode direct eval probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode direct eval got: ${proc.stdout.toString()}`);
});

// ADR 0134 Phase 2: eval code whose variable environment is the global one
// (indirect eval, ShadowRealm.prototype.evaluate) is compiled to bytecode.
// Each expected value below comes from the ECMAScript 2026 clause cited above
// its section (tc39-mcp 0.6.3, es2026 snapshot 0248456c) or, for ShadowRealm,
// the stage 2.7 proposal. Node.js 24.21 (classic script via
// vm.runInThisContext, ShadowRealm under --experimental-shadow-realm) was run
// as a cross-check only and agrees with every value.
const runEvalHostProbe = (lines: string[]) =>
  Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode([...lines, ""].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });

// ES2026 §19.2.1.1 PerformEval steps 17-18: an indirect eval's lexical
// declarations live in a new declarative environment of their own, and a
// strict eval's vars do too.
await section("Test262 Runner: an indirect eval's let, const and class do not outlive the call...", async () => {
  const proc = runEvalHostProbe([
    "var geval = eval;",
    'print(geval("let kept = 1; kept"));',
    'print(geval("typeof kept"));',
    'print(geval("let kept = 2; kept"));',
    'print(geval("const c = 3; class K {} typeof K + c"));',
    "print(typeof K);",
    `print(geval("'use strict'; var sv = 4; sv"));`,
    "print(typeof sv);",
  ]);
  const expected = ["1", "undefined", "2", "function3", "undefined", "4", "undefined"].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner indirect eval lexical probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 Runner indirect eval lexical declarations leaked: ${proc.stdout.toString()}`);
});

// ES2026 §19.2.1.3 EvalDeclarationInstantiation (sec-evaldeclarationinstantiation)
// steps 17-18 create an eval's global vars and functions with
// CreateGlobalVarBinding / CreateGlobalFunctionBinding(…, true): writable,
// enumerable and configurable (§9.1.1.4.16, §9.1.1.4.17), so delete (§13.5.1.2)
// removes them and returns true. A script's own var is created with D = false
// (§16.1.7 GlobalDeclarationInstantiation), so delete returns false.
await section("Test262 Runner: delete removes a global var an indirect eval created...", async () => {
  const proc = runEvalHostProbe([
    "var geval = eval;",
    'geval("var made = 5; function madeFn() {}");',
    "print(made);",
    'var d = Object.getOwnPropertyDescriptor(globalThis, "made");',
    'print(d.configurable + " " + d.enumerable + " " + d.writable);',
    "print(delete made);",
    "print(typeof made);",
    'print(Object.prototype.hasOwnProperty.call(globalThis, "made"));',
    "print(delete madeFn);",
    "print(typeof madeFn);",
    'print(geval("var inEval = 7; delete inEval"));',
    "print(typeof inEval);",
    "var scriptVar = 6;",
    "print(delete scriptVar);",
    "print(typeof scriptVar);",
  ]);
  const expected = [
    "5", "true true true", "true", "undefined", "false", "true", "undefined",
    "true", "undefined", "false", "number",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner eval var delete probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 Runner eval-created global var was not deletable: ${proc.stdout.toString()}`);
});

// ES2026 §14.15.3 TryStatement Evaluation (sec-try-statement-runtime-semantics-evaluation):
// a normal finally block leaves the try statement's value C; an abrupt one
// gives UpdateEmpty(F, undefined), so an empty break makes it undefined, and the
// labelled or loop statement around it returns that (§14.13.4, §14.7.2.2).
// After the eval's global is deleted, a nested direct eval finds no binding:
// typeof gives "undefined" (§13.5.3.1 step 2.a) and a non-strict assignment
// creates a global property again (§6.2.5.6 PutValue step 2.c).
await section("Test262 Runner: an indirect eval's completion value and deleted globals reach a nested direct eval...", async () => {
  const proc = runEvalHostProbe([
    "var geval = eval;",
    'print(geval("1; try { 2 } finally { 3 }"));',
    'print(geval("99; do { -99; try { 39 } finally { break; } } while (false)"));',
    'print(geval("l: try { 5 } finally { break l; }"));',
    'print(geval("m: try { 6 } finally { 7; break m; }"));',
    'print(geval("n: { 8; try { 9; break n; } finally { 10 } }"));',
    `print(geval("var d5 = 1; delete globalThis.d5; eval('typeof d5')"));`,
    `print(geval("var d7 = 1; delete globalThis.d7; eval('d7 = 4'); globalThis.d7"));`,
    `print(geval("var d10 = 1; delete globalThis.d10; (function () { return eval('typeof d10'); })()"));`,
    `print(geval("function fdel() {} delete globalThis.fdel; eval('typeof fdel')"));`,
  ]);
  const expected = [
    "2", "undefined", "undefined", "7", "9", "undefined", "4", "undefined", "undefined",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner eval completion probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 Runner eval completion or deleted-global lookup was wrong: ${proc.stdout.toString()}`);
});

// ES2026 §19.2.1.1 PerformEval (sec-performeval) step 13: an indirect eval is
// strict only when ScriptIsStrict, by its own directive. A test262 module test
// runs in an engine without the non-strict compatibility profile, and a
// directive-free indirect eval there is still non-strict: an assignment to an
// undeclared name creates a global (§6.2.5.6 PutValue step 2.c), and with the
// directive it throws ReferenceError (step 2.a). Node.js 24.21 (the same body
// as an ES module) agrees.
await section("Test262 Runner: a directive-free indirect eval is non-strict in a strict-only engine...", async () => {
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite");
    const harness = join(suite, "harness");
    const tests = join(suite, "test", "language");
    mkdirSync(harness, { recursive: true });
    mkdirSync(tests, { recursive: true });
    writeFileSync(join(harness, "sta.js"), "");
    writeFileSync(join(harness, "assert.js"), "");
    writeFileSync(join(harness, "doneprintHandle.js"), "");
    writeFileSync(join(tests, "indirect-eval-sloppy.js"), [
      "/*---",
      "flags: [module]",
      "---*/",
      '(0, eval)("implicitFromEval = 1");',
      "if (globalThis.implicitFromEval !== 1)",
      '  throw new Error("implicit global: " + typeof globalThis.implicitFromEval);',
      'if ((0, eval)("var fromEval = 2; fromEval") !== 2 || globalThis.fromEval !== 2)',
      '  throw new Error("eval var did not reach the global object");',
      "var strictThrew = false;",
      `try { (0, eval)("'use strict'; strictImplicit = 3"); } catch (e) { strictThrew = e instanceof ReferenceError; }`,
      'if (!strictThrew) throw new Error("strict eval created a global");',
      "",
    ].join("\n"));
    const out = join(tmp, "sloppy.json");
    const proc = Bun.spawnSync(
      [
        TEST262RUNNER,
        "--suite-dir", suite,
        "--categories", "language",
        "--jobs=1",
        "--output", out,
      ],
      { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
    );
    const report = JSON.parse(readFileSync(out, "utf8"));
    if (proc.exitCode !== 0 || report.summary.passed !== 1)
      throw new Error(`a directive-free indirect eval should be non-strict, got exit ${proc.exitCode}: ${JSON.stringify(report.results)}`);
  } finally {
    clean(tmp);
  }
});

// ES2026 §19.2.1.1 PerformEval (sec-performeval) step 11.h: a direct eval in a
// class field initializer (inClassFieldInitializer, step 10) throws a
// SyntaxError when ContainsArguments of its body is true. ContainsArguments
// (§15.7.9, sec-static-semantics-containsarguments) visits every child node, so
// an `arguments` IdentifierReference counts in a destructuring target's default
// or computed key and as an assignment target. Node.js 24.21 agrees.
await section("Test262 Runner: eval in a class field initializer rejects arguments in a destructuring target...", async () => {
  const proc = runEvalHostProbe([
    "var a, x, o = {};",
    "function kind(src) {",
    "  try { class C { f = eval(src); } new C(); return 'none'; }",
    "  catch (e) { return e.constructor === SyntaxError ? 'SyntaxError' : e.constructor.name; }",
    "}",
    'print(kind("arguments"));',
    'print(kind("[a = arguments] = []"));',
    'print(kind("({[arguments]: x} = o)"));',
    'print(kind("arguments = 1"));',
    'print(kind("[a = 1] = []"));',
  ]);
  const expected = ["SyntaxError", "SyntaxError", "SyntaxError", "SyntaxError", "none"].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner field-initializer arguments probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 Runner missed an arguments reference in eval code: ${proc.stdout.toString()}`);
});

// A direct eval at a module's top level resolves `this` from the module:
// PerformEval step 16 makes its lexical environment a child of the module's,
// ResolveThisBinding (§9.4.4) and GetThisEnvironment (§9.4.3) reach the Module
// Environment Record, and its GetThisBinding (§9.1.1.5.4,
// sec-module-environment-records-getthisbinding) returns undefined. An earlier
// indirect eval in the same module body (whose own `this` is the global one,
// step 17, §9.1.1.4.9) must not change that. Node.js 24.21 agrees.
await section("Test262 Runner: an indirect eval in a module body leaves the module's this undefined...", async () => {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "mod.js"), [
      '(0, eval)("1");',
      'export const thisType = typeof eval("this");',
      "",
    ].join("\n"));
    // The probe imports from the temporary directory, so it runs there.
    const proc = Bun.spawnSync([resolve(TEST262RUNNER), "--eval-host"], {
      cwd: tmp,
      stdin: new TextEncoder().encode('import { thisType } from "./mod.js";\nprint(thisType);\n'),
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0)
      throw new Error(`Test262 Runner module this probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (normalizeLineEndings(proc.stdout.toString()).trim() !== "undefined")
      throw new Error(`Test262 Runner module this after an indirect eval was: ${proc.stdout.toString()}`);
  } finally {
    clean(tmp);
  }
});

// TC39 ShadowRealm (stage 2.7) §3.1.3 PerformShadowRealmEval: a parse or early
// error is a caller-realm SyntaxError (step 2); an abrupt completion of the
// declaration instantiation (step 10) or the body (step 11), a SyntaxError a
// nested eval throws included, is a caller-realm TypeError (step 15). The eval's
// var environment is the realm's global environment (steps 5-8), so a var
// persists across evaluate calls.
await section("Test262 Runner: ShadowRealm evaluate maps early errors to SyntaxError and abrupt bodies to TypeError...", async () => {
  const proc = runEvalHostProbe([
    "var r = new ShadowRealm();",
    "function kind(f) {",
    '  try { f(); return "none"; }',
    '  catch (e) { return e.constructor === SyntaxError ? "SyntaxError" : e.constructor === TypeError ? "TypeError" : "other"; }',
    "}",
    'print(kind(() => r.evaluate("let a; let a;")));',
    'print(kind(() => r.evaluate("let b; var b;")));',
    `print(kind(() => r.evaluate("throw new RangeError('x')")));`,
    'print(kind(() => r.evaluate("null.x")));',
    `print(kind(() => r.evaluate("eval('let c; let c;')")));`,
    'print(r.evaluate("var kept = 1; kept"));',
    'print(r.evaluate("typeof kept"));',
  ]);
  const expected = [
    "SyntaxError", "SyntaxError", "TypeError", "TypeError", "TypeError", "1", "number",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner ShadowRealm evaluate error probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 Runner ShadowRealm evaluate mapped an error wrongly: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: rejected eval source preserves primitive singletons...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-function",
    "--unsafe-function-constructor",
  ], {
    stdin: new TextEncoder().encode([
      "function rejectsSyntaxError(callback) {",
      "  try { callback(); } catch (error) { return error instanceof SyntaxError; }",
      "  return false;",
      "}",
      "const source = 'null, [true && a] = [];';",
      "const indirectEval = eval;",
      "print(rejectsSyntaxError(() => Function(source)));",
      "print(rejectsSyntaxError(() => eval(source)));",
      "print(rejectsSyntaxError(() => indirectEval(source)));",
      "print(null === null);",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare rejected eval source probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== "true\ntrue\ntrue\ntrue")
    throw new Error(`Bare rejected eval source probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: bytecode eval keeps sloppy var declarations in the caller environment...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode([
      "var y = 42;",
      "function globalY() { return y; }",
      "function testY() {",
      "  const f = eval(",
      "    'var y = 5;' +",
      "    'function actY(action) {' +",
      "    '  switch (action) {' +",
      "    \"    case 'get': return y;\" +",
      "    \"    case 'set': y = 2; return;\" +",
      "    \"    case 'delete': return eval('delete y');\" +",
      "    '  }' +",
      "    '}' +",
      "    'actY;'",
      "  );",
      "  print([f('get'), y, globalY()].join(','));",
      "  y = 8;",
      "  print([f('get'), y, globalY()].join(','));",
      "  f('set');",
      "  print([f('get'), y, globalY()].join(','));",
      "  print(f('delete'));",
      "  print([f('get'), y, globalY()].join(','));",
      "}",
      "testY();",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = [
    "5,5,42",
    "8,8,42",
    "2,2,42",
    "true",
    "42,42,42",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode sloppy eval var probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode sloppy eval var probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: bytecode eval exposes later sloppy vars to existing closures...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode([
      "var y = 42;",
      "function testY() {",
      "  const before = () => y;",
      "  eval('var y = 5;');",
      "  const after = () => y;",
      "  print([before(), after(), y].join(','));",
      "  return before;",
      "}",
      "const beforeClosure = testY();",
      "print(beforeClosure());",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = [
    "5,5,5",
    "5",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode sloppy eval pre-closure probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode sloppy eval pre-closure probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: bytecode eval var declarations shadow outer upvalues...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode([
      "function outerNormal() {",
      "  var x = 1;",
      "  function inner() {",
      "    eval('var x = 2;');",
      "    return x;",
      "  }",
      "  print([inner(), x].join(','));",
      "}",
      "function outerArrow() {",
      "  var x = 1;",
      "  const inner = () => { eval('var x = 2;'); return x; };",
      "  print([inner(), x].join(','));",
      "}",
      "outerNormal();",
      "outerArrow();",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = [
    "2,1",
    "2,1",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode sloppy eval upvalue shadow probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode sloppy eval upvalue shadow probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: eval var declarations conflict only with the caller's own lexical declarations...", async () => {
  const source = [
    "function attempt(callback) {",
    "  try { return callback(); } catch (error) { return error.name; }",
    "}",
    // An enclosing function's let/const lies beyond the caller's variable
    // environment: the eval var shadows it, whatever its value or type. The
    // callers are function expressions that follow the declaration, so they
    // are compiled once its value and type are known.
    "function outerConst() {",
    "  const x = 16;",
    "  const inner = function () { eval('var x = 5;'); return x; };",
    "  return [inner(), x].join(',');",
    "}",
    "function outerLet() {",
    "  let x = 16;",
    "  const inner = () => { eval('var x = 5;'); return x; };",
    "  return [inner(), x].join(',');",
    "}",
    "function outerConstTwoFunctionsUp() {",
    "  const x = 16;",
    "  const middle = function () {",
    "    const inner = function () { return [eval('var x = 5; x'), x, (() => x)()].join(':'); };",
    "    return [inner(), x].join(',');",
    "  };",
    "  return [middle(), x].join(',');",
    "}",
    "function outerConstOtherType() {",
    "  const x = 16;",
    "  const inner = function () { eval('var x = \"a\";'); return x + 1; };",
    "  return [inner(), x].join(',');",
    "}",
    "function outerTypedArrow() {",
    "  const f = (a: number): number => a + 1;",
    "  const inner = function () { eval('var f = function (a) { return \"r\" + a; };'); return f(5) + 1; };",
    "  return [inner(), f(5)].join(',');",
    "}",
    // delete removes the eval var and leaves the enclosing binding alone.
    "function outerLetDelete() {",
    "  let x = 16;",
    "  const inner = function () { return eval('delete x'); };",
    "  return [inner(), x].join(',');",
    "}",
    "function evalVarDelete() {",
    "  const x = 16;",
    "  const inner = function () { eval('var x = 5;'); return [eval('delete x'), x].join(':'); };",
    "  return [inner(), x].join(',');",
    "}",
    // A let/const between the eval and the caller's variable environment
    // still conflicts.
    "function ownConst() { const x = 16; eval('var x = 5;'); return x; }",
    "function ownLet() { let x = 16; eval('var x = 5;'); return x; }",
    "function ownBlockLet() { { let x = 16; eval('var x = 5;'); return x; } }",
    "function ownOuterBlockConst() { { const x = 16; { eval('var x = 5;'); } return x; } }",
    "function ownLetBelowOuterConst() {",
    "  const x = 16;",
    "  function inner() { let x = 1; { eval('var x = 5;'); } return x; }",
    "  return inner();",
    "}",
    // Strict eval code keeps its var to itself, so nothing conflicts.
    "function strictSourceBelowOuterConst() {",
    "  const x = 16;",
    "  function inner() { return [eval('\"use strict\"; var x = 5; x'), x].join(':'); }",
    "  return [inner(), x].join(',');",
    "}",
    "function strictSourceBesideOwnConst() {",
    "  const x = 16;",
    "  return [eval('\"use strict\"; var x = 5; x'), x].join(',');",
    "}",
    "function strictCallerBesideOwnConst() {",
    "  'use strict';",
    "  const x = 16;",
    "  return [eval('var x = 5; x'), x].join(',');",
    "}",
    "for (const probe of [",
    "  outerConst, outerLet, outerConstTwoFunctionsUp, outerConstOtherType, outerTypedArrow,",
    "  outerLetDelete, evalVarDelete,",
    "  ownConst, ownLet, ownBlockLet, ownOuterBlockConst, ownLetBelowOuterConst,",
    "  strictSourceBelowOuterConst, strictSourceBesideOwnConst, strictCallerBesideOwnConst,",
    "]) print(probe.name + ' ' + attempt(probe));",
    "",
  ].join("\n");
  const expected = [
    "outerConst 5,16",
    "outerLet 5,16",
    "outerConstTwoFunctionsUp 5:5:5,16,16",
    "outerConstOtherType a1,16",
    "outerTypedArrow r51,6",
    "outerLetDelete false,16",
    "evalVarDelete true:16,16",
    "ownConst SyntaxError",
    "ownLet SyntaxError",
    "ownBlockLet SyntaxError",
    "ownOuterBlockConst SyntaxError",
    "ownLetBelowOuterConst SyntaxError",
    "strictSourceBelowOuterConst 5:16,16",
    "strictSourceBesideOwnConst 5,16",
    "strictCallerBesideOwnConst 5,16",
  ].join("\n");
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare eval var conflict probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare eval var conflict probe got: ${proc.stdout.toString()}`);
});

// The bytecode direct-eval bridge: each probe is checked against the result
// Node.js gives, ES2026 §19.2.1.1 PerformEval and §19.2.1.3
// EvalDeclarationInstantiation (#872, ADR 0134 Phase 0).
function expectEvalHostProbe(label: string, lines: string[], expected: string[]) {
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode([...lines, ""].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner ${label} probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  const actual = normalizeLineEndings(proc.stdout.toString()).trim();
  if (actual !== expected.join("\n"))
    throw new Error(`Test262 Runner ${label} probe got:\n${actual}\nexpected:\n${expected.join("\n")}`);
}

await section("Test262 Runner: eval membership uses exact identifier names...", async () => {
  expectEvalHostProbe("exact eval names", [
    "function direct() { let café = 3, café = 7, Name = 11, name = 13; return eval('[café, café, Name, name].join()'); }",
    "print(direct());",
    "print(eval('let café = 3; let café = 7; café + café'));",
    "print((0, eval)('let Name = 11; let name = 13; Name + name'));",
    "try { eval('let café; let café;'); } catch (error) { print(error.name); }",
    "try { eval('let café; var café;'); } catch (error) { print(error.name); }",
    "function conflict() { let café = 3; try { eval('var café'); } catch (error) { return error.name; } }",
    "print(conflict());",
  ], ["3,7,11,13", "10", "24", "SyntaxError", "SyntaxError", "SyntaxError"]);
});

await section("Test262 Runner: a second eval reads the vars an earlier eval of the same function declared...", async () => {
  expectEvalHostProbe("second eval", [
    "var s = 'outer';",
    "function global() { eval(\"var s = 'inner'\"); return eval('s'); }",
    "function outer() { var t = 'outer'; function inner() { eval(\"var t = 'inner'\"); return eval('t'); } return inner(); }",
    "function arrow() { var u = 'outer'; return (() => { eval(\"var u = 'inner'\"); return eval('u'); })(); }",
    "function nested() { eval(\"var n = 'outer eval'\"); function inner() { let n = 'let'; return eval('n'); } return inner(); }",
    "print([global(), outer(), arrow(), nested(), s].join());",
  ], ["inner,inner,inner,let,outer"]);
});

await section("Test262 Runner: an eval in a class body that runs inline in sloppy code is strict...", async () => {
  expectEvalHostProbe("class-body eval strictness", [
    "const isStrict = '(function () { return this === undefined; })()';",
    "class StaticField { static f = eval(isStrict); }",
    "class ComputedKey { static [String(eval(isStrict))] = 1; }",
    "class Heritage extends (eval(isStrict) ? Object : Array) {}",
    "class InstanceField { f = eval(isStrict); }",
    "function sloppy() { return eval(isStrict); }",
    "print([StaticField.f, Object.keys(ComputedKey)[0], Object.getPrototypeOf(Heritage) === Object, new InstanceField().f, sloppy()].join());",
  ], ["true,true,true,true,false"]);
});

await section("Test262 Runner: an eval var conflicts with a let, const or class still in its temporal dead zone...", async () => {
  expectEvalHostProbe("TDZ conflict", [
    "function attempt(source) { try { return eval(source); } catch (error) { return error.name; } }",
    "function blockLet() { try { { eval('var x'); let x; } return 'none'; } catch (error) { return error.name; } }",
    "function blockConst() { try { { eval('var x'); const x = 1; } return 'none'; } catch (error) { return error.name; } }",
    "function blockClass() { try { { eval('var x'); class x {} } return 'none'; } catch (error) { return error.name; } }",
    "function bodyLet() { try { eval('var x'); let x; return 'none'; } catch (error) { return error.name; } }",
    "let top;",
    "try { { eval('var y'); let y; } top = 'none'; } catch (error) { top = error.name; }",
    "function tdzRead() { try { eval('later'); } catch (error) { return error.name; } let later = 1; }",
    "print([blockLet(), blockConst(), blockClass(), bodyLet(), top, tdzRead()].join());",
  ], ["SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError,ReferenceError"]);
});

// #1368: the function eval creates captures the caller's bindings, not slot
// numbers of whichever frame is running when it is called.
await section("Test262 Runner: a function eval creates keeps its caller's bindings after the call returns...", async () => {
  expectEvalHostProbe("outlived eval closure", [
    "function reader() { var v = 1; return eval('(function () { return v; })'); }",
    "var read = reader();",
    "function other() { var a = function () { return 'other'; }; var b = 2; return read(); }",
    "function writer() { var v = 1; var set = eval('(function (n) { v = n; return v; })'); return [set, function () { return v; }]; }",
    "var pair = writer();",
    "function victim(x, y) { pair[0](7); return x + ',' + y; }",
    "function live() { let x = 1; const set = eval('(function (n) { x = n; return x; })'); function helper(f) { let p = 0, q = 0; return f(5); } return helper(set) + ':' + x; }",
    "function shared() { var n = 0; return [eval('(function () { return ++n; })'), eval('(function () { return n; })')]; }",
    "var counter = shared(); counter[0](); counter[0]();",
    "function noise() { var n = 100, m = 200; return counter[1](); }",
    "function loop() { var fs = []; for (let i = 0; i < 3; i++) fs.push(eval('(function () { return i; })')); return fs.map(function (f) { return f(); }).join('/'); }",
    "function later() { var y = 1; var g = eval('(function () { return y; })'); y = 2; return g; }",
    "function* gen() { let k = 1; const r = eval('(function () { return k; })'); yield r(); k = 2; yield r(); }",
    "var it = gen();",
    "function letAfter() { var g = eval('(function () { return t; })'); let t = 'set'; return g(); }",
    "function incLoop() { var c = 0; for (var i = 0; i < 3; i++) { c = c + 1; eval('c += 10'); } return c; }",
    "print([other(), victim(7, 8), pair[1](), live(), noise(), loop(), later()(), it.next().value, it.next().value, letAfter(), incLoop()].join());",
  ], ["1,7,8,7,5:5,2,0/1/2,2,1,2,set,33"]);
});

// ADR 0134 Phase 4: a direct eval site keeps the code it compiled for a
// source, so these evaluate the same source at one site again. Only the code
// is shared: ES2026 §19.2.1.3 EvalDeclarationInstantiation runs at every
// evaluation, with fresh bindings and closures, and its run-time checks see
// the state of that evaluation.
await section("Test262 Runner: evaluating the same source at an eval site again gets fresh bindings...", async () => {
  expectEvalHostProbe("repeated source", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "function counter() { return eval('var n = 0; (function () { return ++n; })'); }",
    "var ca = counter(), cb = counter(); ca(); ca();",
    "function mk(v) { return eval('let y = v; () => y'); }",
    "function strictMk(v) { 'use strict'; return eval('var y = v; () => y'); }",
    "function hidden() { var r = []; for (var i = 0; i < 3; i++) r.push(eval(\"var t = (typeof t === 'number') ? t + 1 : 0; t\")); return r.join('/'); }",
    "function sloppyLeak() { eval('var leak = 1'); return typeof leak; }",
    "function strictLeak() { 'use strict'; eval('var leak = 1'); return typeof leak; }",
    "function fn() { return eval('(function f() { return 1; })'); }",
    "var f1 = fn(), f2 = fn();",
    "function conflict() { try { eval('var cv = 1'); let cv; return 'none'; } catch (e) { return e.name; } }",
    "function bad() { return eval('let = ;'); }",
    "print([ca() + '/' + cb(), mk(1)() + '/' + mk(2)(), strictMk(3)() + '/' + strictMk(4)(), hidden() + ' ' + hidden(),",
    "  sloppyLeak() + sloppyLeak() + '/' + strictLeak() + strictLeak(), f1 === f2, f1.prototype === f2.prototype,",
    "  conflict() + '/' + conflict(), out(bad) + '/' + out(bad)].join());",
  ], ["3/1,1/2,3/4,0/1/2 0/1/2,numbernumber/undefinedundefined,false,false,SyntaxError/SyntaxError,SyntaxError/SyntaxError"]);
});

await section("Test262 Runner: an eval site keeps apart the sources it evaluates and the sites that evaluate one source...", async () => {
  expectEvalHostProbe("sources and sites", [
    "function run(src) { var v = 10; return eval(src); }",
    "var srcs = ['v + 1', 'v * 2', 'var w = v; w - 1', 'v + 1'];",
    "var rs = []; for (var i = 0; i < 8; i++) rs.push(run(srcs[i % 4]));",
    "function p() { var v = 'p'; return eval('v'); }",
    "function q() { var v = 'q'; return eval('v'); }",
    "function two() { var a = 'A'; var x; { let a = 'B'; x = eval('a'); } return eval('a') + x; }",
    "function derive(base) { return class extends base { constructor() { var r; try { r = eval(\"super(); 'ok'\"); } catch (e) { r = e.name; } return { r: r }; } }; }",
    "function nt() { return eval('typeof new.target'); }",
    "print([rs.join('/'), p() + q() + p() + q() + two() + two(),",
    "  new (derive(Object))().r + '/' + new (derive(Object))().r,",
    "  nt() + '/' + typeof new nt() + '/' + nt()].join());",
  ], ["11/20/9/11/11/20/9/11,pqpqABAB,ok/ok,undefined/object/undefined"]);
});

// ES2026 §13.2.8.4 GetTemplateObject keys a template object on its Parse
// Node, and each eval parses its source into new ones (test262
// language/expressions/tagged-template/cache-eval-inner-function.js).
await section("Test262 Runner: each evaluation of an eval site gets its own template objects...", async () => {
  expectEvalHostProbe("tagged template", [
    "function tag(t) { return t; }",
    "var objs = []; for (var i = 0; i < 2; i++) objs.push(eval('tag`x`'));",
    "var inner = [];",
    "for (var a = 0; a < 2; a++) eval('(function () { for (var b = 0; b < 2; b++) inner.push(tag`${a}${b}`); })()');",
    "print([objs[0] === objs[1], inner[0] === inner[1], inner[1] === inner[2], inner[2] === inner[3]].join());",
  ], ["false,true,false,true"]);
});

// ES2026 §19.2.1.3 EvalDeclarationInstantiation checks the global object at
// each evaluation (CanDeclareGlobalFunction), so a site whose source declared
// a function once throws a TypeError once the global property has become
// non-configurable and non-writable.
await section("Test262 Runner: an eval site in global code checks the global object at each evaluation...", async () => {
  expectEvalHostProbe("global checks", [
    "var r = [];",
    "for (var i = 0; i < 3; i++) {",
    "  if (i === 1) Object.defineProperty(globalThis, 'gfn', { value: 1, configurable: false, writable: false, enumerable: false });",
    "  try { r.push(eval('function gfn() { return 2; } typeof gfn')); } catch (e) { r.push(e.name); }",
    "}",
    "print(r.join('/'));",
  ], ["function/TypeError/TypeError"]);
});

await section("Test262 Runner: an eval var named like a parameter is the parameter...", async () => {
  expectEvalHostProbe("parameter var", [
    "function simple(x) { eval('var x = 2'); return x; }",
    "const arrow = (x) => { eval('var x = 3'); return x; };",
    "function rest(...x) { eval('var x = 4'); return x; }",
    "function inParams(x, y = eval('var x = 5')) { return x; }",
    "let defaults;",
    "try { inParams(1); defaults = 'none'; } catch (error) { defaults = error.name; }",
    "print([simple(1), arrow(1), rest(1), defaults].join());",
  ], ["2,3,4,SyntaxError"]);
});

// ES2026 §19.2.1.3 step 3.d, normative-optional web-compat branch: as for
// `catch (e) { var e; }` outside eval (B.3.4). The step exempts the
// environment of any Catch clause, a destructured parameter's included; V8
// exempts only a single-name parameter.
await section("Test262 Runner: an eval var may be named like a catch parameter...", async () => {
  expectEvalHostProbe("catch parameter var", [
    "function simple() { try { throw 1; } catch (x) { eval('var x = 2'); return x; } }",
    "function after() { try { throw 1; } catch (x) { eval('var x = 2'); } return typeof x; }",
    "function pattern() { try { throw { x: 1 }; } catch ({ x }) { eval('var x = 3'); return x; } }",
    "function blockLet() { try { throw 1; } catch (e) { try { { let x; eval('var x'); } return 'none'; } catch (error) { return error.name; } } }",
    // The initializer assigns the catch parameter; the var is created in the
    // function, never assigned, and deletable like any eval var.
    "function bothSides() { var inside; try { throw 1; } catch (X) { eval('var X = 2'); inside = X; } return [inside, typeof X, X === undefined, delete X].join('/'); }",
    "print([simple(), after(), pattern(), blockLet(), bothSides()].join());",
  ], ["2,undefined,3,SyntaxError,2/undefined/true/true"]);
});

await section("Test262 Runner: an eval resolves a with object between the bindings around it...", async () => {
  expectEvalHostProbe("with order", [
    "function withOuter() { var v = 'var'; with ({ v: 'with' }) { return eval('v'); } }",
    "function letInside() { with ({ b: 'with' }) { let b = 'let'; return eval('b'); } }",
    "function missing() { var m = 'var'; with ({}) { return eval('m'); } }",
    "print([withOuter(), letInside(), missing()].join());",
  ], ["with,let,var"]);
});

// ES2026 §13.5.1.2 delete UnaryExpression step 5.c and §9.1.1.1.7
// DeleteBinding: a binding of the caller or an enclosing function is created
// undeletable, so `delete` in eval code returns false and leaves it, and a
// same-named global, alone. Only a var the eval declared is deletable.
await section("Test262 Runner: delete in an eval leaves its caller's bindings...", async () => {
  expectEvalHostProbe("delete caller binding", [
    "globalThis.g = 5;",
    "function local() { var v = 1; return [eval('delete v'), v]; }",
    "function param(p) { return [eval('delete p'), p]; }",
    "function fn() { function h() {} return [eval('delete h'), typeof h]; }",
    "function args() { return [eval('delete arguments'), typeof arguments]; }",
    "function shadowsGlobal() { var g = 1; return [eval('delete g'), g, globalThis.g]; }",
    "function catchParam() { try { throw 1; } catch (e) { return [eval('delete e'), e]; } }",
    "function lexical() { let l = 1; return [eval('delete l'), l]; }",
    "function upvalue() { var u = 1; return function () { return [eval('delete u'), u]; }; }",
    "function upvalueShadowsGlobal() { var g = 1; return function () { return [eval('delete g'), g, globalThis.g]; }; }",
    "function evalVar() { eval('var ev = 1'); return [eval('delete ev'), typeof ev]; }",
    "print([local(), param(1), fn(), args(), shadowsGlobal(), catchParam(), lexical(), upvalue()(), upvalueShadowsGlobal()(), evalVar()].join(' '));",
  ], ["false,1 false,1 false,function false,object false,1,5 false,1 false,1 false,1 false,1,5 true,undefined"]);
});

// ES2026 §19.2.1.3 EvalDeclarationInstantiation and B.3.2.3: a var or a
// block-level function an eval declares under the name of a caller var is
// that var, so it stays undeletable, takes the function, and functions the
// eval creates keep reading and writing it after the call.
await section("Test262 Runner: an eval var or block function named like a caller var is that var...", async () => {
  expectEvalHostProbe("eval var over caller var", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "function plainVar() { var x = 1; var d = eval('var x; delete x'); return [d, typeof x, eval('x')].join('/'); }",
    "function blockFunction() { var x = 1; var d = eval(\"{ function x() { return 'fn'; } } delete x\"); return [d, typeof x, eval('typeof x')].join('/'); }",
    "function escaped() { var x = 1; var fns = eval('{ function x() {} } [function () { return typeof x; }, function (v) { x = v; }]'); var before = fns[0](); x = 'after'; return [before, fns[0](), (fns[1](7), typeof x)].join('/'); }",
    "function redeclared() { eval('var y = 1'); var d = eval('delete y'); eval('var y = 2'); return [d, y, eval('delete y'), typeof y].join('/'); }",
    "print([out(plainVar), out(blockFunction), out(escaped), out(redeclared)].join(' '));",
  ], ["false/number/1 false/function/function function/string/number true/2/true/undefined"]);
});

// ES2026 §9.1.1.4.1 HasBinding: a global var redeclaring a configurable
// property keeps it configurable (§9.1.1.4.17 CreateGlobalVarBinding), so it
// can be deleted after the call site was compiled. The name is then
// unresolvable: a read throws, a sloppy assignment creates the property again
// and a strict one throws.
await section("Test262 Runner: an eval treats a deleted global its call site recorded as unresolvable...", async () => {
  expectEvalHostProbe("deleted global", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "var JSON = globalThis.JSON;",
    "function k(src) { return eval(src); }",
    "var r = [delete globalThis.JSON];",
    "r.push(out(() => k('JSON')), out(() => k('JSON = 1; globalThis.JSON')));",
    "delete globalThis.JSON;",
    "r.push(out(() => k('\"use strict\"; JSON = 2')), out(() => k('JSON += 1')), out(() => k('delete JSON')));",
    "r.push(out(() => eval('JSON = 3; globalThis.JSON')), out(() => k('JSON')));",
    "print(r.join());",
  ], ["true,ReferenceError,1,ReferenceError,ReferenceError,true,3,3"]);
});

// #1569: ES2026 §13.10.1 with §7.3.26 PrivateElementFind. A direct eval in a
// class method resolves `#x` through the method's PrivateEnvironment
// (§19.2.1.1 PerformEval), so the brand check agrees with one outside eval.
await section("Test262 Runner: a private brand check in an eval finds the class's instance elements...", async () => {
  expectEvalHostProbe("private in", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "class C { #x = 1; #m() {} get #a() { return 1; } set #w(v) {} static ev(src, o) { return eval(src); } }",
    "class D extends C {}",
    "const targets = [new C(), new D(), {}, Object.freeze({})];",
    "print(['#x', '#m', '#a', '#w'].map((n) => targets.map((o) => out(() => C.ev(n + ' in o', o))).join('/')).join(' '));",
    "print([out(() => C.ev('#x in o', 1)), out(() => C.ev('o.#x', new C()))].join());",
  ], ["true/true/false/false true/true/false/false true/true/false/false true/true/false/false", "TypeError,1"]);
});

// OP_DIRECT_EVAL runs `eval(...)` when the callee is %eval% and otherwise
// leaves the call to the OP_CALL after it (#872, ADR 0134 Phase 1). Expected
// values follow ECMA-262 2026 (tc39-mcp snapshot 0248456c):
// - Call (sec-function-calls-runtime-semantics-evaluation, §13.3.6.1): a callee
//   that is not %eval% takes EvaluateCall (sec-evaluatecall, §13.3.6.2). Its
//   this value is the declarative environment's WithBaseObject(), undefined,
//   which OrdinaryCallBindThis (sec-ordinarycallbindthis, §10.2.1.2) turns into
//   the global object for a non-strict callee, so `typeof this` is "object".
//   The spread arguments are all passed, and a tail call returns the same
//   value. `eval(...['40 + 2'])` is a direct eval: PerformEval gets the first
//   element of the evaluated argument list, 42.
// - Shadowed reads: a non-strict direct eval declares `var k` in the caller's
//   VariableEnvironment (sec-performeval, §19.2.1.1; sec-evaldeclarationinstantiation,
//   §19.2.1.3), the function's own environment, which
//   GetIdentifierReference (sec-getidentifierreference, §9.1.2.1) reaches before
//   the global `const k` from the function and every closure in it: 20 and 30.
//   plain() reaches the global binding: 10.
// - inParameters: during the parameter list the VariableEnvironment is the
//   function environment outside the parameters' environment, and the body's
//   environment is inside both (sec-functiondeclarationinstantiation, §10.2.11
//   steps 20 and 30), so `var p` from the default is visible in the body: 4 + 4.
// Goccia.Compiler.Test checks which of these reads the compiler may fold.
await section("Test262 Runner: an eval call site falls back to an ordinary call and keeps shadowable reads...", async () => {
  expectEvalHostProbe("eval call site", [
    "function notEval() { var eval = function (a, b) { return [typeof this, a, b].join(); }; return eval(1, ...[2]); }",
    "function spreadNotEval() { var eval = (...args) => args.length; return eval(...[1, 2, 3]); }",
    "function tail() { var eval = function (n) { return n > 0 ? eval(n - 1) : 'done'; }; return eval(3); }",
    "print([notEval(), spreadNotEval(), tail(), eval(...['40 + 2'])].join(' '));",
    "const k = 1;",
    "function shadows() { eval('var k = 2'); return (() => k * 10)(); }",
    "function shadowsNested() { eval('var k = 3'); function inner() { return k * 10; } return inner(); }",
    "function plain() { return (() => k * 10)(); }",
    "function inParameters(a = eval('var p = 4; p')) { return a + p; }",
    "print([shadows(), shadowsNested(), plain(), inParameters()].join());",
  ], ["object,1,2 3 done 42", "20,30,10,8"]);
  // All parts of a class are strict mode code (sec-strict-mode-code, §11.2.2;
  // the note of sec-class-definitions, §15.7). The decorators proposal
  // (Stage 2.7) adds a DecoratorList to ClassElement and leaves only the
  // DecoratorList at the top level of a class non-strict, so an element
  // decorator is strict: its eval is a strict direct eval whose vars go to a
  // new environment of its own (sec-performeval, §19.2.1.1), and `z` is not
  // declared in decorated().
  expectEvalHostProbe("eval in an element decorator", [
    "function decorated() { var d = (v) => v; class C { @((() => { eval('var z = 1'); return d; })()) m() {} } return typeof z; }",
    "print(decorated());",
  ], ["undefined"]);
});

// ADR 0134 Phase 3-strict: a direct eval at a strict call site compiles as a
// closure of the call site. Expected values follow ECMA-262 2026 (tc39-mcp
// 0.6.3, es2026 snapshot 0248456c758431e4bb8e5d26333ff1865123c9cd); Node.js
// 24 was run only as a cross-check and agrees with every value.
//
// PerformEval (sec-performeval, §19.2.1.1) gives the eval code
// NewDeclarativeEnvironment(the caller's LexicalEnvironment) and, with
// strictCaller true, that environment as its VariableEnvironment (steps 16
// and 18). A function the eval code creates closes over that environment
// (OrdinaryFunctionCreate, sec-ordinaryfunctioncreate, §10.2.3), so after the
// caller returns it still reads and writes the caller's bindings, not those of
// whichever function is running: 1, 7 (the write reaches `v`), 8 (victim's own
// `y` is untouched), 7. A per-iteration `let` (CreatePerIterationEnvironment,
// §14.7.4.4) gives each eval its own `i`: 0/1/2. The eval's own `let n` lives
// in its declarative environment, which the arrow keeps: 2.
await section("Test262 Runner: a function a strict-site eval creates keeps its caller's bindings after the call returns...", async () => {
  expectEvalHostProbe("strict outlived eval closure", [
    "function reader() { 'use strict'; var v = 1; return eval('(function () { return v; })'); }",
    "var read = reader();",
    "function other() { var a = function () { return 'other'; }; var b = 2; return read(); }",
    "function writer() { 'use strict'; var v = 1; var set = eval('(function (n) { v = n; return v; })'); return [set, function () { return v; }]; }",
    "var pair = writer();",
    "function victim(x, y) { pair[0](7); return x + ',' + y; }",
    "function live() { 'use strict'; let x = 1; const set = eval('(n) => { x = n; return x; }'); function helper(f) { let p = 0, q = 0; return f(5); } return helper(set) + ':' + x; }",
    "function loop() { 'use strict'; var fs = []; for (let i = 0; i < 3; i++) fs.push(eval('() => i')); return fs.map((f) => f()).join('/'); }",
    "function own() { 'use strict'; const inc = eval('let n = 0; () => ++n'); inc(); return inc(); }",
    "print([other(), victim(7, 8), pair[1](), live(), loop(), own()].join());",
  ], ["1,7,8,7,5:5,0/1/2,2"]);
});

// A generator or async function keeps its environment across `yield` and
// `await` (GeneratorYield, sec-generatoryield, §27.5.3.6; Await, await,
// §27.7.5.3, resume the same execution context). An eval at a strict call site
// reads and writes the function's `let` through that environment, and an
// arrow the eval creates sees later writes: 1, 2, 3, 3, and 2 after `await`.
await section("Test262 Runner: a strict-site eval in a generator and an async function sees the frame across yield and await...", async () => {
  expectEvalHostProbe("strict eval across yield and await", [
    "function* gen() { 'use strict'; let k = 1; const r = eval('() => k'); yield eval('k'); k = 2; yield r(); yield eval('k += 1; k'); yield k; }",
    "async function af() { 'use strict'; let y = 1; await null; y = eval('y + 1'); await null; return eval('() => y')(); }",
    "print([...gen()].join());",
    "af().then((v) => print('async ' + v));",
  ], ["1,2,3,3", "async 2"]);
});

// #1574: a direct eval in a static method resolves `#y` through the method's
// PrivateEnvironment (PerformEval step 16), and `#y in C` is true when C
// holds that Private Name (sec-relational-operators-runtime-semantics-
// evaluation, §13.10.1, through PrivateElementFind, §7.3.26). A static
// private field is on the class itself, so the check is true for D, false for
// a subclass or another object, and agrees with the check written outside
// eval. So is a static private method or accessor:
// ClassDefinitionEvaluation (sec-runtime-semantics-classdefinitionevaluation,
// §15.7.14 step 31) adds each one to the class with PrivateMethodOrAccessorAdd.
// The checks for #m, #g and #s are therefore true for the class that
// declares them, in and out of eval and in an arrow inside eval, and false
// for a subclass, a plain object and a second evaluation of the same class
// body (a new Private Name, §15.7.14 step 6). An instance method or accessor
// is on the instances, not the class, and private reads in eval reach the
// static ones: m, g.
//
// #1568: ClassDefinitionEvaluation (sec-runtime-semantics-
// classdefinitionevaluation, §15.7.14) evaluates the class elements, computed
// keys included, with the class's PrivateEnvironment, so an eval in a
// computed key, or in an arrow created there, resolves `#s` to the class's
// own name: 6 each time. The ClassHeritage is evaluated with the outer
// PrivateEnvironment (the NOTE in the same clause), so an eval in `extends`
// cannot name the class's own `#h` (AllPrivateIdentifiersValid,
// sec-static-semantics-allprivateidentifiersvalid, §15.7.7, via §19.2.1.3
// steps 4-7): SyntaxError; it can name an outer class's `#o`.
await section("Test262 Runner: a strict-site eval resolves private names as the code at its call does...", async () => {
  expectEvalHostProbe("private names at strict eval sites", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "class D { static #y = 1; static direct() { return #y in this; } static evIn() { return eval('#y in this'); } static evInArg(v) { return eval('#y in v'); } static evRead() { return eval('this.#y'); } }",
    "class Sub extends D {}",
    "print([out(() => D.direct()), out(() => D.evIn()), out(() => D.evInArg(D)), out(() => D.evInArg({})), out(() => D.evInArg(Sub)), out(() => D.evRead())].join());",
    "const mk = () => class K { static #m() { return 'm'; } static get #g() { return 'g'; } static set #s(v) {} static direct(v) { return [#m in v, #g in v, #s in v].join('/'); } static ev(v) { return eval('[#m in v, #g in v, #s in v].join(\"/\")'); } static arrow(v) { return eval('(() => [#m in v, #g in v, #s in v].join(\"/\"))()'); } static reads() { return eval('this.#m() + this.#g'); } };",
    "const A = mk(), B = mk();",
    "class SubA extends A {}",
    "print(['direct', 'ev', 'arrow'].map((k) => [A, SubA, B, {}].map((v) => out(() => A[k](v))).join(' ')).join(), out(() => A.reads()));",
    "class I { #m() {} get #g() { return 1; } static direct(v) { return [#m in v, #g in v].join('/'); } static ev(v) { return eval('[#m in v, #g in v].join(\"/\")'); } }",
    "print([out(() => I.direct(I)), out(() => I.ev(I)), out(() => I.direct(new I())), out(() => I.ev(new I()))].join());",
    "let f1, f2, f3;",
    "class G1 { static #s = 6; static [(f1 = () => G1.#s, 'x')] = 1; }",
    "class G2 { static #s = 6; static [(f2 = eval('() => G2.#s'), 'x')] = 1; }",
    "class G3 { static #s = 6; static [(f3 = () => eval('G3.#s'), 'x')] = 1; }",
    "print([out(() => f1()), out(() => f2()), out(() => f3())].join());",
    "print(out(() => { class H extends (eval('#h in {}'), Object) { #h; } return 'none'; }), out(() => { class H2 { #o; static m() { class I extends (eval('(o) => #o in o'), Object) { #i; } return 'ok'; } } return H2.m(); }));",
  ], [
    "true,true,true,false,false,1",
    "true/true/true false/false/false false/false/false false/false/false,true/true/true false/false/false false/false/false false/false/false,true/true/true false/false/false false/false/false false/false/false mg",
    "false/false,false/false,true/true,true/true",
    "6,6,6",
    "SyntaxError ok",
  ]);
});

// In a derived constructor `this` is uninitialized until super() returns
// (BindThisValue, §9.1.1.3.1), and eval code reaches the constructor's this
// binding through GetThisEnvironment (sec-getthisenvironment, §9.4.3), so
// reading it before super() throws ReferenceError (GetThisBinding,
// sec-function-environment-records-getthisbinding, §9.1.1.3.3 step 2) and
// after super() is the new object. An arrow in a method nested in the
// constructor reads the method's own this binding, which super() does not
// touch (GetThisEnvironment skips only arrow functions' environments).
await section("Test262 Runner: a strict-site eval in a derived constructor reads this as the constructor does...", async () => {
  expectEvalHostProbe("derived constructor this", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "class P {}",
    "class Q extends P { constructor() { const r = out(() => eval('this')); super(); this.r = r + ':' + (eval('this') === this); } }",
    "print(new Q().r);",
    "class M extends P { constructor() { const o = { m() { return () => eval('this'); } }; const r = o.m()() === o; super(); this.r = r; } }",
    "print(new M().r);",
  ], ["ReferenceError:true", "true"]);
});

// A strict call site in a function that contains a sloppy direct eval (a
// class body, or a strict function nested in it) reads the vars that sloppy
// eval declared in the function's VariableEnvironment (§19.2.1.3 step 16),
// which shadow a binding of an enclosing function (GetIdentifierReference,
// sec-getidentifierreference, §9.1.2.1): 5, 2, 3.
await section("Test262 Runner: a strict-site eval sees the vars a sloppy eval of an enclosing function declared...", async () => {
  expectEvalHostProbe("strict site under sloppy eval", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "function F1() { eval('var dv = 5'); class K { static [eval('dv')] = 1; } return Object.keys(K)[0]; }",
    "function F2() { var x = 1; return (function () { eval('var x = 2'); class K { static [eval('x')] = 1; } return Object.keys(K)[0]; })(); }",
    "function F3() { eval('var y = 3'); return (function () { 'use strict'; return eval('y'); })(); }",
    "print([out(F1), out(F2), out(F3)].join());",
  ], ["5,2,3"]);
});

// GetIdentifierReference (sec-getidentifierreference, §9.1.2.1) walks the
// environments from the innermost outwards, so a closure inside a function
// that is itself inside a `with` finds the function's own binding before
// the with object's property of the same name, and a strict-site eval in
// such a function does too: local four times. An eval in a computed class
// key inside a `with` (class code is strict) finds the with object's
// property before the function's var, a `let` inside the `with` block
// before the property, and the var when the object lacks the name: with,
// let, var.
await section("Test262 Runner: a closure in a function inside with reads the function's own binding first...", async () => {
  expectEvalHostProbe("function inside with", [
    "function arrow() { with ({ u: 'with' }) { return (function () { var u = 'local'; return (() => u)(); })(); } }",
    "function inner() { with ({ u: 'with' }) { return (function () { let u = 'local'; return function () { return u; }(); })(); } }",
    "function strictEval() { with ({ u: 'with' }) { return (function () { 'use strict'; var u = 'local'; return eval('u'); })(); } }",
    "function strictEvalArrow() { with ({ u: 'with' }) { return (function () { 'use strict'; let u = 'local'; return eval('() => u')(); })(); } }",
    "print([arrow(), inner(), strictEval(), strictEvalArrow()].join());",
    "function key(f) { return Object.keys(f())[0]; }",
    "function withKey() { var v = 'var'; with ({ v: 'with' }) { return key(() => class { static [eval('v')] = 1; }); } }",
    "function letKey() { with ({ b: 'with' }) { let b = 'let'; return key(() => class { static [eval('b')] = 1; }); } }",
    "function varKey() { var m = 'var'; with ({}) { return key(() => class { static [eval('m')] = 1; }); } }",
    "print([withKey(), letKey(), varKey()].join());",
  ], ["local,local,local,local", "with,let,var"]);
});

// PerformEval (sec-performeval, §19.2.1.1) step 10 takes inClassFieldInitializer
// from GetThisEnvironment (sec-getthisenvironment, §9.4.3). Eval code has no
// this environment of its own, so a direct eval nested in a class field
// initializer's eval code, or in an arrow function it creates, is still in
// that initializer, and step 11 makes `arguments` in it a SyntaxError
// (ContainsArguments, sec-static-semantics-containsarguments, §15.7.9).
await section("Test262 Runner: a direct eval nested in a field initializer's eval code rejects arguments...", async () => {
  expectEvalHostProbe("nested field initializer eval", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "print(out(() => { class C { x = eval(\"eval('arguments')\"); } return new C().x; }));",
    "print(out(() => { class C { x = eval(\"() => eval('arguments')\"); } return new C().x(); }));",
    "print(out(() => { class C { x = eval(\"eval('1 + 1')\"); } return new C().x; }));",
  ], ["SyntaxError", "SyntaxError", "2"]);
});

// ADR 0134 Phase 3-sloppy: a direct eval at a non-strict call site compiles
// as a closure of its call site too, and the vars it declares live in the
// calling function's hidden variable object, which every reference such a var
// can shadow probes first. Expected values follow ECMA-262 2026 (tc39-mcp
// 0.6.3, es2026 snapshot 0248456c758431e4bb8e5d26333ff1865123c9cd); Node.js
// 24 was run only as a cross-check and agrees with every value.
//
// With parameter expressions the parameters live in an environment of their
// own and the body's vars in a new one inside it
// (FunctionDeclarationInstantiation, sec-functiondeclarationinstantiation,
// §10.2.11 steps 20 and 30). A sloppy eval in the body declares its var in the
// body's VariableEnvironment (PerformEval, sec-performeval, §19.2.1.1 step 16;
// EvalDeclarationInstantiation, sec-evaldeclarationinstantiation, §19.2.1.3),
// where it shadows the parameter of the same name for the body (2) but not for
// a closure created in the parameter list (1); `var arguments` likewise
// shadows the arguments object (5).
await section("Test262 Runner: a sloppy eval var in a body with parameter expressions shadows the parameter...", async () => {
  expectEvalHostProbe("parameter expressions", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "function withDefaults(X, y = 0) { eval('var X = 2'); return X; }",
    "function closureInParams(X, f = () => X) { eval('var X = 2'); return [X, f(), eval('X')].join('/'); }",
    "function argumentsShadow(a, b = 0) { eval('var arguments = 5'); return arguments; }",
    "print([out(() => withDefaults(1)), out(() => closureInParams(1)), out(() => argumentsShadow(1))].join());",
  ], ["2,2/1/2,5"]);
});

// The arguments object of a function with parameter expressions is bound with
// the parameters (FunctionDeclarationInstantiation,
// sec-functiondeclarationinstantiation, §10.2.11 step 22.f), outside the
// body's VariableEnvironment (step 30). A sloppy eval's `var arguments` in the
// body is a new binding of that environment (EvalDeclarationInstantiation,
// sec-evaldeclarationinstantiation, §19.2.1.3 step 18), so the body and eval
// code read 1 while a closure created in the parameter list still reads the
// arguments object: object,0,1,1 and object,x,1. An arrow function has no
// arguments object (step 16), so an eval in its parameter list declares
// `var arguments` with no binding in between (§19.2.1.3 step 3.d), and the
// body and a parameter closure read it: param,param; a body `var arguments`
// is the body's own (step 30): local,param. No global is created
// (test262 language/eval-code/direct/arrow-fn-*-declare-arguments-assign*).
await section("Test262 Runner: a sloppy eval's var arguments leaves the parameter list's arguments object alone...", async () => {
  expectEvalHostProbe("eval var arguments with parameter expressions", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "function f(a = () => arguments) { eval('var arguments = 1'); return [typeof a(), a().length, arguments, eval('arguments')].join(); }",
    "function f2(a = () => arguments, b) { eval('var arguments = 1'); return [typeof a(), a()[1], arguments].join(); }",
    "print([out(() => f()), out(() => f2(undefined, 'x'))].join(' '));",
    "const a = (p = eval(\"var arguments = 'param'\"), q = () => arguments) => [arguments, q()].join();",
    "const a2 = (p = eval(\"var arguments = 'param'\"), q = () => arguments) => { var arguments = 'local'; return [arguments, q()].join(); };",
    "print([out(a), out(a2), typeof globalThis.arguments].join(' '));",
  ], ["object,0,1,1 object,x,1", "param,param local,param undefined"]);
});

// A generator or async function keeps its VariableEnvironment across `yield`
// and `await` (GeneratorYield, sec-generatoryield, §27.5.3.6; Await, await,
// §27.7.5.3), so a var an eval declared before the suspension is the binding
// an eval or an arrow reads after it: 1, 2, 2 and 11. A closure created before
// the eval resolves the name when it runs (GetIdentifierReference,
// sec-getidentifierreference, §9.1.2.1): ReferenceError before the eval, 7
// after it.
await section("Test262 Runner: a sloppy eval var lives on across yield and await and reaches older closures...", async () => {
  expectEvalHostProbe("sloppy eval across suspensions", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "function* gen() { yield eval('var g1 = 1; g1'); yield eval('g1 += 1; g1'); yield (() => g1)(); }",
    "async function af() { eval('var a1 = 1'); await null; eval('a1 += 10'); await null; return (() => a1)(); }",
    "function before() { const f = () => late; const r1 = out(f); eval('var late = 7'); return r1 + ':' + f(); }",
    "print([...gen()].join());",
    "print(before());",
    "af().then((v) => print('async ' + v));",
  ], ["1,2,2", "ReferenceError:7", "async 11"]);
});

// A call through a binding of a declarative environment, which the hidden
// variable object stands for, gets an undefined this value (EvaluateCall,
// sec-evaluatecall, §13.3.6.2, takes the environment's WithBaseObject,
// sec-declarative-environment-records-withbaseobject, §9.1.1.1.11), so a
// strict function an eval declared sees undefined. A block-level function in
// eval code sets the binding of the eval's VariableEnvironment, not a `with`
// object's property of the name (§19.2.1.3, the web-compat step of B.3.2):
// eval, with. An inner function's eval var shadows the outer function's var
// only inside the inner function: inner, outer.
await section("Test262 Runner: sloppy eval functions and vars bind in the caller's variable environment...", async () => {
  expectEvalHostProbe("sloppy eval bindings", [
    "function strictThis() { eval('function g() { \"use strict\"; return this; }'); return typeof g(); }",
    "function withBlockFn() { function g() { return 'outer'; } var o = { g() { return 'with'; } }; with (o) { eval('{ function g() { return \"eval\"; } }'); } return g() + ',' + o.g(); }",
    "function nestedSloppy() { var v = 'outer'; return (function () { eval('var v = \"inner\"'); return (function () { return eval('v'); })(); })() + ',' + v; }",
    "print([strictThis(), withBlockFn(), nestedSloppy()].join(' '));",
  ], ["undefined eval,with inner,outer"]);
});

// EvalDeclarationInstantiation (sec-evaldeclarationinstantiation, §19.2.1.3)
// in a function. A for-in, for-of or destructuring var binds in the caller's
// VariableEnvironment, not the global object: a,undefined and 4,5,undefined.
// A var the caller has is that binding (steps 17-18): the body var a of a
// function with parameter expressions starts with the parameter's value
// (sec-functiondeclarationinstantiation, §10.2.11 step 30.e.i.4), 1, and an
// eval's function declaration, even one in nested eval code, sets it
// (step 17): function. A binding between the eval and the VariableEnvironment
// makes a var of its name a SyntaxError (step 3.d), the outer function's
// `let z` for nested eval code included, but a catch clause's parameter does
// not (its web-compat branch): function. It leaves a block-level function
// without a var binding (step web-compat-bindingexists), so `let g` stays 1
// and `var f` stays undefined, while a catch parameter does not: function.
// `var x = 2` in a catch block assigns the catch parameter
// (sec-variable-statement-runtime-semantics-evaluation, §14.3.2.1, through
// ResolveBinding), so the function's x stays 1 on both sides: 1,1, 2,undefined
// and, from nested eval code, 1. A var the eval code deleted is unresolvable
// again, so assigning it creates a global (PutValue, sec-putvalue, §6.2.5.6):
// number,3. Inside `with`, the object's property of the name is the binding a
// for-in var assigns (ForIn/OfBodyEvaluation,
// sec-runtime-semantics-forin-div-ofbodyevaluation-lhs-stmt-iterator-lhskind-labelset,
// §14.7.5.7): a,undefined.
await section("Test262 Runner: sloppy eval declarations reuse, skip or conflict with the caller's bindings...", async () => {
  expectEvalHostProbe("sloppy eval declaration instantiation", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "function forIn() { eval('for (var k in {a:1});'); return k + ',' + typeof globalThis.k; }",
    "function patterns() { eval('var {d} = {d: 4}; for (var e of [5]);'); return d + ',' + e + ',' + typeof globalThis.d; }",
    "function paramVar(a, b = 0) { var a; eval('var a'); return a; }",
    "function nestedLet() { let z; eval(\"eval('var z')\"); return 'none'; }",
    "function nestedFn() { var y = 1; eval(\"eval('function y(){}')\"); return typeof y; }",
    "function letBlockFn() { let g = 1; eval('{ function g(){} }'); return g; }",
    "function catchFn() { var y; try { throw 0; } catch (y) { eval('function y(){}'); } return typeof y; }",
    "print([out(forIn), out(patterns), out(() => paramVar(1)), out(nestedLet), out(nestedFn), out(letBlockFn), out(catchFn)].join(' '));",
    "function catchVar() { var x = 1; try { throw 0; } catch (x) { eval('var x = 2'); } return x + ',' + eval('x'); }",
    "function catchOnly() { try { throw 0; } catch (x) { eval('var x = 2'); var r = x; } return r + ',' + x; }",
    "function catchBlockFn() { var y = 1; try { throw 0; } catch (y) { eval('{ function y(){} }'); } return typeof y; }",
    "function deleted() { eval('var q = 1; delete q; q = 3'); return typeof q + ',' + globalThis.q; }",
    "function withForIn() { var o = {k: 0}; with (o) { eval('for (var k in {a:1});'); } return o.k + ',' + typeof k; }",
    "function nestedCatch() { var z = 1; try { throw 0; } catch (z) { eval(\"eval('var z = 5')\"); } return z; }",
    "function shadowedBlockFn() { var f; { let f = 1; eval('{ function f(){} }'); } return typeof f; }",
    "print([out(catchVar), out(catchOnly), out(catchBlockFn), out(deleted), out(withForIn), out(nestedCatch), out(shadowedBlockFn)].join(' '));",
  ], [
    "a,undefined 4,5,undefined 1 SyntaxError function 1 function",
    "1,1 2,undefined function number,3 a,undefined 1 undefined",
  ]);
});

// Block Static Semantics: Early Errors (sec-block-static-semantics-early-errors,
// §14.2.1): a block may not declare a name twice, except that non-strict code
// may declare a function twice (B.3.2). Eval code gets its early errors before
// it runs (PerformEval step 11).
await section("Test262 Runner: eval code's blocks reject redeclared names...", async () => {
  expectEvalHostProbe("eval block redeclaration", [
    "const out = (f) => { try { return String(f()); } catch (e) { return e.name; } };",
    "function strictDup() { return out(() => eval('\"use strict\"; { function f() {} function f() {} }')); }",
    "function letDup() { return out(() => eval('{ let x = 42; function x() {} }')); }",
    "function constDup() { return out(() => eval('{ const x = 42; function x() {} }')); }",
    "function sloppyDup() { return out(() => eval('{ function f() { return 1; } function f() { return 2; } } f()')); }",
    "print([strictDup(), letDup(), constDup(), sloppyDup()].join());",
  ], ["SyntaxError,SyntaxError,SyntaxError,2"]);
});

await section("Test262 Runner: bytecode eval keeps nested variable environments isolated...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode([
      "function outer() {",
      "  eval('var outerOnly = 1;');",
      "  function inner() {",
      "    eval('var innerOnly = 2;');",
      "    return [innerOnly, outerOnly].join(':');",
      "  }",
      "  print([inner(), typeof innerOnly, outerOnly].join(','));",
      "}",
      "outer();",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = "2:1,undefined,1";
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode nested eval environment probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode nested eval environment probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: bytecode eval preserves lexical upvalue precedence...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode([
      "function lexicalShadow() {",
      "  eval('var x = \"eval\";');",
      "  {",
      "    let x = 'lexical';",
      "    const read = () => x;",
      "    print([read(), x].join(','));",
      "  }",
      "}",
      "function writeOuter() {",
      "  var x = 'outer';",
      "  function inner() {",
      "    const set = () => { x = 'set'; };",
      "    const readDeep = () => () => x;",
      "    eval('var x = \"eval\";');",
      "    set();",
      "    print([readDeep()(), x].join(','));",
      "  }",
      "  inner();",
      "  print(x);",
      "}",
      "lexicalShadow();",
      "writeOuter();",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = [
    "lexical,lexical",
    "set,set",
    "outer",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode eval lexical precedence probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode eval lexical precedence probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: bytecode assignment retains its resolved eval environment reference...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode([
      "function simpleAssignment() {",
      "  var x = 0;",
      "  function inner() {",
      "    x = (eval('var x = 2;'), 1);",
      "    return x;",
      "  }",
      "  print([inner(), x].join(','));",
      "}",
      "function compoundAssignment() {",
      "  var x = 0;",
      "  function inner() {",
      "    x += (eval('var x = 2;'), 1);",
      "    return x;",
      "  }",
      "  print([inner(), x].join(','));",
      "}",
      "var globalX = 0;",
      "function globalBackedAssignment() {",
      "  globalX = (eval('var globalX = 2;'), 1);",
      "  return globalX;",
      "}",
      "simpleAssignment();",
      "compoundAssignment();",
      "print([globalBackedAssignment(), globalX].join(','));",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = [
    "2,1",
    "2,1",
    "2,1",
  ].join("\n");
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode eval assignment reference probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode eval assignment reference probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: generator parameter eval uses the parameter var environment...", async () => {
  const source = [
    "var x = 'outside';",
    "var declaredBefore, declaredAfter;",
    "function* declared(",
    "  _ = declaredBefore = function() { return x; },",
    "  __ = (eval('var x = \"inside\";'), declaredAfter = function() { return x; })",
    ") {}",
    "declared().next();",
    "print([declaredBefore(), declaredAfter(), x].join(','));",
    "var expressionBefore, expressionAfter;",
    "(function*(",
    "  _ = expressionBefore = function() { return x; },",
    "  ...[__ = (eval('var x = \"inside\";'), expressionAfter = function() { return x; })]",
    ") {})().next();",
    "print([expressionBefore(), expressionAfter(), x].join(','));",
    "var methodBefore, methodAfter;",
    "({",
    "  *method(",
    "    _ = methodBefore = function() { return x; },",
    "    ...[__ = (eval('var x = \"inside\";'), methodAfter = function() { return x; })]",
    "  ) {}",
    "}).method().next();",
    "print([methodBefore(), methodAfter(), x].join(','));",
    "",
  ].join("\n");
  const expected = [
    "inside,inside,outside",
    "inside,inside,outside",
    "inside,inside,outside",
  ].join("\n");
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare generator parameter eval probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare generator parameter eval probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: Annex B eval preserves with-object properties...", async () => {
  const source = [
    "function checkAnnexBEval() {",
    "  function g() { return 'outer-g'; }",
    "  var object = { g: function() { return 'with-g'; } };",
    "  with (object) {",
    "    eval('{ function g() { return \"eval-g\"; } }');",
    "  }",
    "  print([g(), object.g()].join(','));",
    "}",
    "checkAnnexBEval();",
    "",
  ].join("\n");
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare Annex B eval probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== "eval-g,with-g")
    throw new Error(`Bare Annex B eval probe got: ${proc.stdout.toString()}`);
});

// ES2026 §13.3.6.1: `eval(...)` is a direct eval when the identifier resolves
// to %eval%, also through a `with` object (#1587). It keeps the caller's
// scope and `this`; any other function found there is called as a method of
// the `with` object.
await section("Test262 Runner: eval found on a with object is a direct eval...", async () => {
  const source = [
    "var out = [];",
    'var x = "outer";',
    'function emptyWith() { var x = "local"; with ({}) { return eval("x"); } }',
    'out.push("emptyWith " + emptyWith());',
    'function evalProperty() { var x = "local"; var o = { eval: eval }; with (o) { return eval("x"); } }',
    'out.push("evalProperty " + evalProperty());',
    'function withBindingVisible() { var x = "local"; with ({ eval: eval, x: "with" }) { return eval("x"); } }',
    'out.push("withBindingVisible " + withBindingVisible());',
    'function inheritedEval() { var x = "local"; with (Object.create({ eval: eval })) { return eval("x"); } }',
    'out.push("inheritedEval " + inheritedEval());',
    "function otherFunction() {",
    '  var x = "local";',
    '  var o = { eval: function (s) { return "custom:" + s + ":" + (this === o); } };',
    '  with (o) { return eval("x"); }',
    "}",
    'out.push("otherFunction " + otherFunction());',
    "function nested() {",
    '  var x = "local";',
    '  with ({}) { with ({ eval: eval, y: "inner" }) { return eval("x + \'/\' + y"); } }',
    "}",
    'out.push("nested " + nested());',
    "function nestedFunction() {",
    '  var x = "outer-fn";',
    "  with ({ eval: eval }) {",
    '    return (function () { var x = "inner-fn"; with ({ eval: eval }) { return eval("x"); } })();',
    "  }",
    "}",
    'out.push("nestedFunction " + nestedFunction());',
    "function varDeclaration() {",
    "  var o = { eval: eval };",
    "  with (o) { eval(\"var created = 'made'\"); }",
    '  return created + ":" + ("created" in o) + ":" + ("created" in globalThis);',
    "}",
    'out.push("varDeclaration " + varDeclaration());',
    'var marker = { name: "marker" };',
    'function thisValue() { var o = { eval: eval }; with (o) { var t = eval("this"); return (t === marker) + ":" + (t === o); } }',
    'out.push("thisValue " + thisValue.call(marker));',
    'print(out.join("\\n"));',
    "",
  ].join("\n");
  const expected = [
    "emptyWith local",
    "evalProperty local",
    "withBindingVisible with",
    "inheritedEval local",
    "otherFunction custom:x:true",
    "nested local/inner",
    "nestedFunction inner-fn",
    "varDeclaration made:false:false",
    "thisValue true:false",
  ].join("\n");
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner with-object eval probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 Runner with-object eval was not a direct eval: ${proc.stdout.toString()}`);
});

// ES2026 §13.3.6.1 step 6.a compares the callee with the realm's %eval%, not
// with whatever the global `eval` property holds when the call runs. Checking
// that property also read it a second time, running a getter twice.
await section("Test262 Runner: direct eval recognises the realm's eval, not the global property...", async () => {
  const source = [
    "var out = [];",
    'var x = "global";',
    "var e = eval;",
    "var reads = 0;",
    'Object.defineProperty(globalThis, "eval", { get: function () { reads++; return e; }, configurable: true });',
    'function getterReadOnce() { var x = "local"; var r = eval("x"); return r + ":" + reads; }',
    'out.push("getterReadOnce " + getterReadOnce());',
    'Object.defineProperty(globalThis, "eval", { value: function () { return "replaced"; }, writable: true, configurable: true });',
    'function localBinding() { var x = "local"; var eval = e; return eval("x"); }',
    'out.push("localBinding " + localBinding());',
    'function parameter(eval) { var x = "local"; return eval("x"); }',
    'out.push("parameter " + parameter(e));',
    'function withObject() { var x = "local"; with ({ eval: e }) { return eval("x"); } }',
    'out.push("withObject " + withObject());',
    'function replacedGlobal() { var x = "local"; return eval("x"); }',
    'out.push("replacedGlobal " + replacedGlobal());',
    "delete globalThis.eval;",
    'function afterDelete() { var x = "local"; var eval = e; return eval("x"); }',
    'out.push("afterDelete " + afterDelete());',
    'print(out.join("\\n"));',
    "",
  ].join("\n");
  const expected = [
    "getterReadOnce local:1",
    "localBinding local",
    "parameter local",
    "withObject local",
    "replacedGlobal replaced",
    "afterDelete local",
  ].join("\n");
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-function",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Test262 Runner realm eval identity probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Test262 Runner direct eval did not compare with the realm's eval: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: eval in a finally block run by return or break resolves names outside the try block...", async () => {
  const source = [
    "const run = (exit) => {",
    "  let label = 'outer';",
    "  const seen = [];",
    "  for (const item of [1]) {",
    "    try {",
    "      let label = 'inner';",
    "      let onlyInTryBlock = 1;",
    "      seen.push(label);",
    "      if (exit === 'return') return seen;",
    "      break;",
    "    } finally {",
    "      seen.push(eval('label'), eval('typeof onlyInTryBlock'));",
    "    }",
    "  }",
    "  return seen;",
    "};",
    "print(run('return').join(','));",
    "print(run('break').join(','));",
    "",
  ].join("\n");
  const expected = [
    "inner,outer,undefined",
    "inner,outer,undefined",
  ].join("\n");
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare finally eval probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare finally eval probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: eval reports strict delete identifier as SyntaxError...", async () => {
  const source = [
    "try {",
    "  eval('\"use strict\"; delete x');",
    "  print('no error');",
    "} catch (e) {",
    "  print(e.name);",
    "}",
    "",
  ].join("\n");
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare strict delete eval probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== "SyntaxError")
    throw new Error(`Bare strict delete eval probe got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: eval validates destructuring pattern early errors...", async () => {
  const source = [
    "const cases = [",
    "  'let { [super.x]: y } = {};',",
    "  'let { a = super.x } = {};',",
    "  'let { a = super() } = {};',",
    "  'let { a = new.target } = {};',",
    "  '({ [super.x]: y } = {});',",
    "  '({ a = super.x } = {});'",
    "];",
    "for (const source of cases) {",
    "  try {",
    "    eval(source);",
    "    print('no error');",
    "  } catch (e) {",
    "    print(e.name);",
    "  }",
    "}",
    "",
  ].join("\n");
  const expected = [
    "SyntaxError",
    "SyntaxError",
    "SyntaxError",
    "SyntaxError",
    "SyntaxError",
    "SyntaxError",
  ].join("\n");
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare eval destructuring early-error probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare eval destructuring early errors got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: eval rejects arguments in class field initializers...", async () => {
  const source = [
    "let instanceExecuted = false;",
    "try {",
    "  class C { x = eval('instanceExecuted = true; arguments;'); }",
    "  new C();",
    "  print('instance:none');",
    "} catch (e) {",
    "  print('instance:' + e.name);",
    "}",
    "print(instanceExecuted);",
    "",
    "let privateExecuted = false;",
    "try {",
    "  class C { #x = eval('privateExecuted = true; arguments;'); }",
    "  new C();",
    "  print('private:none');",
    "} catch (e) {",
    "  print('private:' + e.name);",
    "}",
    "print(privateExecuted);",
    "",
    "let arrowExecuted = false;",
    "class ArrowField { x = () => eval('arrowExecuted = true; arguments;'); }",
    "try {",
    "  new ArrowField().x();",
    "  print('arrow:none');",
    "} catch (e) {",
    "  print('arrow:' + e.name);",
    "}",
    "print(arrowExecuted);",
    "",
    "let staticExecuted = false;",
    "try {",
    "  class StaticField { static x = eval('staticExecuted = true; arguments;'); }",
    "  print('static:none');",
    "} catch (e) {",
    "  print('static:' + e.name);",
    "}",
    "print(staticExecuted);",
    "",
    "let staticArrowExecuted = false;",
    "class StaticArrowField { static x = () => eval('staticArrowExecuted = true; arguments;'); }",
    "try {",
    "  StaticArrowField.x();",
    "  print('static-arrow:none');",
    "} catch (e) {",
    "  print('static-arrow:' + e.name);",
    "}",
    "print(staticArrowExecuted);",
    "",
  ].join("\n");
  const expected = [
    "instance:SyntaxError",
    "false",
    "private:SyntaxError",
    "false",
    "arrow:SyntaxError",
    "false",
    "static:SyntaxError",
    "false",
    "static-arrow:SyntaxError",
    "false",
  ].join("\n");
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare eval class-field arguments probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare eval class-field arguments got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: eval rejects arguments in generator method defaults...", async () => {
  const source = [
    "const cases = [",
    "  { label: 'generator', run: () => ({ *method(value = eval('var value = 42')) { yield value; } }).method() },",
    "  { label: 'async-generator', run: () => ({ async *method(value = eval('var value = 42')) { yield value; } }).method() }",
    "];",
    "for (const item of cases) {",
    "  try {",
    "    item.run();",
    "    print(item.label + ':none');",
    "  } catch (e) {",
    "    print(item.label + ':' + e.name);",
    "  }",
    "}",
    "",
  ].join("\n");
  const expected = [
    "generator:SyntaxError",
    "async-generator:SyntaxError",
  ].join("\n");
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host", "--compat-var", "--compat-non-strict-mode"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare eval generator-method arguments probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare eval generator-method arguments got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: a decorator's replacement method does not let eval use super...", async () => {
  // The decorators proposal (tc39/ecma262 PR #2417) stores a decorator's
  // returned function as the element's value, getter or setter without
  // calling MakeMethod on it, so it keeps the home object it was created
  // with (here none) and §19.2.1.1 PerformEval rejects super inside it.
  // A decorated method that is kept or wrapped is still a method.
  const source = [
    "class Base { describe() { return 'base-proto'; } static describe() { return 'base-static'; } }",
    "const probe = (label, fn) => {",
    "  try { print(label + ': ' + fn()); } catch (e) { print(label + ': ' + e.name); }",
    "};",
    "const replacement = function () { return eval('super.describe()'); };",
    "const replace = (value, context) => replacement;",
    "const replaceFresh = (value, context) => function () { return eval('super.describe()'); };",
    "class Derived extends Base {",
    "  @replace m() { return 'original'; }",
    "  @replaceFresh static s() { return 'original'; }",
    "}",
    "probe('instance method', () => new Derived().m());",
    "probe('static method', () => Derived.s());",
    "probe('replacement afterwards', () => replacement.call({}));",
    "const replaceArrow = (value, context) => () => eval('super.describe()');",
    "class ArrowDerived extends Base { @replaceArrow m() { return 'original'; } }",
    "probe('arrow', () => new ArrowDerived().m());",
    "const replaceGetter = (value, context) => function () { return eval('super.describe()'); };",
    "class GetterDerived extends Base {",
    "  @replaceGetter get g() { return 'original'; }",
    "  @replaceGetter static get sg() { return 'original'; }",
    "}",
    "probe('getter', () => new GetterDerived().g);",
    "probe('static getter', () => GetterDerived.sg);",
    "let setterResult;",
    "const replaceSetter = (value, context) => function (v) { setterResult = eval('super.describe()'); };",
    "class SetterDerived extends Base { @replaceSetter set s(v) {} @replaceSetter static set ss(v) {} }",
    "probe('setter', () => { setterResult = undefined; new SetterDerived().s = 1; return setterResult; });",
    "probe('static setter', () => { setterResult = undefined; SetterDerived.ss = 1; return setterResult; });",
    "const replaceAccessor = (value, context) => ({ get: function () { return eval('super.describe()'); } });",
    "class AccessorDerived extends Base { @replaceAccessor accessor a = 1; }",
    "probe('accessor getter', () => new AccessorDerived().a);",
    "const keep = (value, context) => value;",
    "class KeptDerived extends Base {",
    "  @keep m() { return eval('super.describe()'); }",
    "  @keep static s() { return eval('super.describe()'); }",
    "  @keep get g() { return eval('super.describe()'); }",
    "}",
    "probe('kept method', () => new KeptDerived().m());",
    "probe('kept static method', () => KeptDerived.s());",
    "probe('kept getter', () => new KeptDerived().g);",
    "const wrap = (value, context) => function (...args) { return 'wrapped ' + value.call(this, ...args); };",
    "class WrappedDerived extends Base { @wrap m() { return eval('super.describe()'); } }",
    "probe('wrapped method', () => new WrappedDerived().m());",
    "",
  ].join("\n");
  const expected = [
    "instance method: SyntaxError",
    "static method: SyntaxError",
    "replacement afterwards: SyntaxError",
    "arrow: SyntaxError",
    "getter: SyntaxError",
    "static getter: SyntaxError",
    "setter: SyntaxError",
    "static setter: SyntaxError",
    "accessor getter: SyntaxError",
    "kept method: base-proto",
    "kept static method: base-static",
    "kept getter: base-proto",
    "wrapped method: wrapped base-proto",
  ].join("\n");
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host", "--compat-function"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare decorator replacement eval super probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare decorator replacement eval super got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: eval super permissions stop at ordinary function boundary...", async () => {
  const source = [
    "class Base { method() { return 11; } }",
    "class Derived extends Base {",
    "  method() {",
    "    function inner() {",
    "      try {",
    "        return eval('super.method()');",
    "      } catch (e) {",
    "        return e.name;",
    "      }",
    "    }",
    "    return inner();",
    "  }",
    "}",
    "print(new Derived().method());",
    "",
  ].join("\n");
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host", "--compat-function", "--compat-non-strict-mode"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare eval ordinary-boundary probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "SyntaxError")
    throw new Error(`Bare eval ordinary-boundary got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: assigning a function to a property does not let eval use super...", async () => {
  // ES2026 §10.2.7 MakeMethod sets [[HomeObject]] only for defined methods;
  // §19.2.1.1 PerformEval rejects super when the function has none.
  const strictSource = [
    "'use strict';",
    "class Base { describe() { return 'base-proto'; } static describe() { return 'base-static'; } }",
    "const methodKey = 'computedMethod';",
    "class Derived extends Base {",
    "  static #slot;",
    "  static storePrivate(fn) { Derived.#slot = fn; }",
    "  static method() { return eval('super.describe()'); }",
    "  method() { return eval('super.describe()'); }",
    "  [methodKey]() { return eval('super.describe()'); }",
    "  static [methodKey]() { return eval('super.describe()'); }",
    "}",
    "const probe = (label, fn) => {",
    "  try { print(label + ': ' + fn()); } catch (e) { print(label + ': ' + e.name); }",
    "};",
    "const make = () => () => eval('super.describe()');",
    "const key = 'computed';",
    "const symbol = Symbol('stored');",
    "let f = make(); probe('unstored', f);",
    "f = make(); Derived.stored = f; probe('Derived.stored = f', f);",
    "f = make(); Derived[key] = f; probe('Derived[key] = f', f);",
    "f = make(); Derived[symbol] = f; probe('Derived[symbol] = f', f);",
    "f = make(); Derived.assigned ??= f; probe('Derived.assigned ??= f', f);",
    "f = make(); [Derived.destructured] = [f]; probe('[Derived.destructured] = [f]', f);",
    "f = make(); Derived.storePrivate(f); probe('Derived.#slot = f', f);",
    "probe('static method', () => Derived.method());",
    "probe('method', () => new Derived().method());",
    "probe('computed method', () => new Derived()[methodKey]());",
    "probe('static computed method', () => Derived[methodKey]());",
    "",
  ].join("\n");
  const strictExpected = [
    "unstored: SyntaxError",
    "Derived.stored = f: SyntaxError",
    "Derived[key] = f: SyntaxError",
    "Derived[symbol] = f: SyntaxError",
    "Derived.assigned ??= f: SyntaxError",
    "[Derived.destructured] = [f]: SyntaxError",
    "Derived.#slot = f: SyntaxError",
    "static method: base-static",
    "method: base-proto",
    "computed method: base-proto",
    "static computed method: base-static",
  ].join("\n");
  const sloppySource = [
    "class Base { describe() { return 'base-proto'; } }",
    "class Derived extends Base { method() { return eval('super.describe()'); } }",
    "const plain = { __proto__: { describe() { return 'plain-proto'; } } };",
    "const probe = (label, fn) => {",
    "  try { print(label + ': ' + fn()); } catch (e) { print(label + ': ' + e.name); }",
    "};",
    "const make = () => () => eval('super.describe()');",
    "const key = 'computed';",
    "let f = make(); Derived.stored = f; probe('Derived.stored = f', f);",
    "f = make(); Derived[key] = f; probe('Derived[key] = f', f);",
    "f = make(); plain.stored = f; probe('plain.stored = f', f);",
    "f = make(); plain[key] = f; probe('plain[key] = f', f);",
    "probe('method', () => new Derived().method());",
    "",
  ].join("\n");
  const sloppyExpected = [
    "Derived.stored = f: SyntaxError",
    "Derived[key] = f: SyntaxError",
    "plain.stored = f: SyntaxError",
    "plain[key] = f: SyntaxError",
    "method: base-proto",
  ].join("\n");
  // With more than 256 constants a named store compiles to the computed store
  // opcode instead of the constant-name one.
  const constantPadding = `const padding = { ${Array.from({ length: 300 }, (_, i) => `pad${i}: ${i}`).join(", ")} };`;
  const largePoolSource = (directive: string) => [
    directive,
    constantPadding,
    "class Base { describe() { return 'base-proto'; } }",
    "class Derived extends Base {}",
    "const plain = { __proto__: { describe() { return 'plain-proto'; } } };",
    "const list = [];",
    "const probe = (label, fn) => {",
    "  try { print(label + ': ' + fn()); } catch (e) { print(label + ': ' + e.name); }",
    "};",
    "const make = () => () => eval('super.describe()');",
    "let f = make(); Derived.storedWithLargePool = f; probe('Derived.storedWithLargePool = f', f);",
    "f = make(); plain.storedWithLargePool = f; probe('plain.storedWithLargePool = f', f);",
    "f = make(); list.storedWithLargePool = f; probe('list.storedWithLargePool = f', f);",
    "f = make(); list[0] = f; probe('list[0] = f', f);",
    "",
  ].join("\n");
  const largePoolExpected = [
    "Derived.storedWithLargePool = f: SyntaxError",
    "plain.storedWithLargePool = f: SyntaxError",
    "list.storedWithLargePool = f: SyntaxError",
    "list[0] = f: SyntaxError",
  ].join("\n");
  for (const probe of [
    { label: "strict", source: strictSource, expected: strictExpected, flags: [] },
    { label: "sloppy", source: sloppySource, expected: sloppyExpected, flags: ["--compat-non-strict-mode"] },
    { label: "strict large-pool", source: largePoolSource("'use strict';"), expected: largePoolExpected, flags: [] },
    { label: "sloppy large-pool", source: largePoolSource(""), expected: largePoolExpected, flags: ["--compat-non-strict-mode"] },
  ]) {
    const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host", ...probe.flags], {
      stdin: new TextEncoder().encode(probe.source),
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0)
      throw new Error(`Bare ${probe.label} stored-function eval super probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (normalizeLineEndings(proc.stdout.toString()).trim() !== probe.expected)
      throw new Error(`Bare ${probe.label} stored-function eval super got: ${proc.stdout.toString()}`);
  }
});

await section("Test262 Runner: bytecode static field initializers are methods for eval super...", async () => {
  // ES2026 §15.7.10: a static field initializer is a method whose home object
  // is the class; arrows inside it inherit that, and §19.2.1.1 PerformEval
  // allows super there. Defining the field never makes its value a method, so
  // a function expression or an arrow from outside the class gets none.
  const source = [
    "class Base { describe() { return 'base-proto'; } static describe() { return 'base-static'; } }",
    "const probe = (label, fn) => {",
    "  try { print(label + ': ' + fn()); } catch (e) { print(label + ': ' + e.name); }",
    "};",
    "const key = 'computed';",
    "const outer = () => eval('super.describe()');",
    "probe('direct', () => { class D extends Base { static direct = eval('super.describe()'); } return D.direct; });",
    "class Derived extends Base {",
    "  static arrow = () => eval('super.describe()');",
    "  static inArray = [() => eval('super.describe()')];",
    "  static [key] = () => eval('super.describe()');",
    "  static #hidden = () => eval('super.describe()');",
    "  static hidden() { return Derived.#hidden(); }",
    "  static fnExpr = function () { return eval('super.describe()'); };",
    "  static outerArrow = outer;",
    "}",
    "probe('arrow', () => Derived.arrow());",
    "probe('arrow in array', () => Derived.inArray[0]());",
    "probe('computed arrow', () => Derived[key]());",
    "probe('private arrow', () => Derived.hidden());",
    "probe('function expression', () => Derived.fnExpr());",
    "probe('outer arrow', () => Derived.outerArrow());",
    "probe('outer arrow afterwards', () => outer());",
    "probe('base class', () => { class C { static f = eval('typeof super.call'); } return C.f; });",
    "probe('new.target', () => { class C { static f = eval('new.target'); } return String(C.f); });",
    "probe('eval var does not leak', () => { class C { static f = eval('var leaked = 1; leaked'); } return typeof leaked + ' ' + C.f; });",
    "",
  ].join("\n");
  const expected = [
    "direct: base-static",
    "arrow: base-static",
    "arrow in array: base-static",
    "computed arrow: base-static",
    "private arrow: base-static",
    "function expression: SyntaxError",
    "outer arrow: SyntaxError",
    "outer arrow afterwards: SyntaxError",
    "base class: function",
    "new.target: undefined",
    "eval var does not leak: undefined 1",
  ].join("\n");
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host", "--compat-function"], {
    stdin: new TextEncoder().encode(source),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode static-field eval super probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode static-field eval super got: ${proc.stdout.toString()}`);
  // Instance fields go through the same definition opcodes, with the wide
  // form once a <fields> function has more than 256 constants. A base
  // constructor that returns a class makes that class the receiver, and the
  // function expression stored there must still get no home object.
  const padding = Array.from({ length: 300 }, (_, i) => `  pad${i} = ${i};`);
  const classReceiverSource = [
    "class Target {}",
    "Object.setPrototypeOf(Target, class Parent { static describe() { return 'parent-static'; } });",
    "class Returner { constructor() { return Target; } }",
    "const probe = (label, fn) => {",
    "  try { print(label + ': ' + fn()); } catch (e) { print(label + ': ' + e.name); }",
    "};",
    "class D extends Returner {",
    "  early = function () { return eval('super.describe()'); };",
    ...padding,
    "  late = function () { return eval('super.describe()'); };",
    "}",
    "new D();",
    "probe('field before the padding', () => Target.early());",
    "probe('field after the padding', () => Target.late());",
    "",
  ].join("\n");
  const classReceiverExpected = [
    "field before the padding: SyntaxError",
    "field after the padding: SyntaxError",
  ].join("\n");
  const classReceiver = Bun.spawnSync([TEST262RUNNER, "--eval-host", "--compat-function"], {
    stdin: new TextEncoder().encode(classReceiverSource),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (classReceiver.exitCode !== 0)
    throw new Error(`Bare bytecode class-receiver field eval super probe exited ${classReceiver.exitCode}: ${classReceiver.stderr.toString()}`);
  if (normalizeLineEndings(classReceiver.stdout.toString()).trim() !== classReceiverExpected)
    throw new Error(`Bare bytecode class-receiver field eval super got: ${classReceiver.stdout.toString()}`);
  // A field initializer is parsed with neither [Yield] nor [Await] (ES2026
  // §15.7.1), so `yield` and `await` there are SyntaxErrors even inside a
  // generator or async function, as V8 reports them.
  for (const [label, suspendingSource] of [
    ["yield", "const o = { *g() { class C { static x = yield 1; } return C.x; } };\n"],
    ["await", "const run = async () => { class C { static x = await Promise.resolve(2); } return C.x; };\n"],
  ] as const) {
    const suspending = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
      stdin: new TextEncoder().encode(suspendingSource),
      stdout: "pipe",
      stderr: "pipe",
    });
    const text = suspending.stdout.toString() + suspending.stderr.toString();
    if (suspending.exitCode === 0 || !text.includes("SyntaxError"))
      throw new Error(`Bare bytecode ${label} in a static field initializer should be a SyntaxError, got exit ${suspending.exitCode}: ${text}`);
  }
});

await section("Test262 Runner: bytecode eval inherits arrow lexical super and new.target...", async () => {
  const proc = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
    stdin: new TextEncoder().encode([
      "class Base {",
      "  constructor() { this.x = 1; }",
      "  m() { return 7; }",
      "}",
      "class Derived extends Base {",
      "  constructor() {",
      "    (() => eval('super()'))();",
      "    this.nt = (() => eval('new.target === Derived'))();",
      "  }",
      "  method() { return (() => eval('super.m()'))(); }",
      "  detached() { return () => eval('super.m()'); }",
      "}",
      "const d = new Derived();",
      "print(d.method());",
      "print(d.detached()());",
      "print(d.x);",
      "print(d.nt);",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  const expected = "7\n7\n1\ntrue";
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode eval arrow lexical probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== expected)
    throw new Error(`Bare bytecode eval arrow lexical got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: bytecode direct eval creates top-level sloppy var...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--compat-var",
    "--compat-non-strict-mode",
  ], {
    stdin: new TextEncoder().encode([
      "print(eval('var t262EvalGlobal = 33; this === globalThis'));",
      "print(t262EvalGlobal);",
      "print(globalThis.t262EvalGlobal);",
      "const topLevelArrow = () => eval('this === globalThis');",
      "print(topLevelArrow());",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode sloppy direct eval var probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== "true\n33\n33\ntrue")
    throw new Error(`Bare bytecode sloppy direct eval var got: ${proc.stdout.toString()}`);
});

await section("Test262 Runner: bytecode module direct eval keeps module this binding...", async () => {
  const proc = Bun.spawnSync([
    TEST262RUNNER,
    "--eval-host",
    "--source-type=module",
  ], {
    stdin: new TextEncoder().encode([
      "print(eval('this === undefined'));",
      "const topLevelArrow = () => eval('this === undefined');",
      "print(topLevelArrow());",
      "",
    ].join("\n")),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0)
    throw new Error(`Bare bytecode module direct eval this probe exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (normalizeLineEndings(proc.stdout.toString()).trim() !== "true\ntrue")
    throw new Error(`Bare bytecode module direct eval this got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: --help omits the removed --mode and Test262 machinery...", async () => {
  const proc = Bun.spawnSync([BARE, "--help"], {
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare --help exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  const help = proc.stdout.toString();
  if (help.includes("--mode"))
    throw new Error(`Bare --help should not document the removed --mode, got: ${help}`);
  if (help.includes("--test262-host"))
    throw new Error(`Bare --help should not expose Test262 machinery, got: ${help}`);
});

// -- --print --------------------------------------------------------------------

await section("Bare Loader: silent by default (no script result printed)...", async () => {
  const proc = Bun.spawnSync([BARE], {
    stdin: new TextEncoder().encode("const r = 'this contains the word error'; r;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare default exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString() !== "")
    throw new Error(`Bare default should produce empty stdout (matches node script.js), got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: --print emits bare value...", async () => {
  const proc = Bun.spawnSync([BARE, "--print"], {
    stdin: new TextEncoder().encode("const r = 'this contains the word error'; r;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare --print exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "this contains the word error")
    throw new Error(`Bare --print should emit bare value, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: --print emits 'undefined' (matches node -p)...", async () => {
  const proc = Bun.spawnSync([BARE, "--print"], {
    stdin: new TextEncoder().encode("undefined;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare --print undefined exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "undefined")
    throw new Error(`Bare --print undefined should emit "undefined", got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: print() output independent of --print flag...", async () => {
  const proc = Bun.spawnSync([BARE], {
    stdin: new TextEncoder().encode("print('explicit'); 'last value';\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare default+print() exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "explicit")
    throw new Error(`Bare default should emit print() output but no result, got: ${proc.stdout.toString()}`);
});

await section("Bare Loader: --help documents --print...", async () => {
  const proc = Bun.spawnSync([BARE, "--help"], {
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare --help exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (!proc.stdout.toString().includes("--print"))
    throw new Error(`Bare --help should document --print, got: ${proc.stdout.toString()}`);
});

// -- Promise.then microtask drain (Bare) ----------------------------------------
// Top-level .then callbacks must fire via WaitForRuntimeIdle post-execution drain.
// Regression: ExecuteProgram freed the bytecode module before the drain, leaving
// closures with dangling template pointers (Range check error on FCode access).

await section("Bare Loader: Promise.then drain...", async () => {
  const proc = Bun.spawnSync([BARE], {
    stdin: new TextEncoder().encode('Promise.resolve(42).then(v => print("then-" + v));\n'),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Bare Promise drain exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (proc.stdout.toString().trim() !== "then-42")
    throw new Error(`Bare Promise drain expected then-42, got: ${proc.stdout.toString()}`);
});

// -- Promise.then microtask drain (Loader) --------------------------------------

await section("Loader: Promise.then drain...", async () => {
  const proc = Bun.spawnSync([RUNNER], {
    stdin: new TextEncoder().encode('Promise.resolve(42).then(v => console.log("then-" + v));\n'),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`Loader Promise drain exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  if (!proc.stdout.toString().includes("then-42"))
    throw new Error(`Loader Promise drain expected then-42, got: ${proc.stdout.toString()}`);
});

await section("Loader: --audit-log records capability decisions with source locations...", async () => {
  const tmp = makeTmp();
  try {
    const audit = join(tmp, "capabilities.jsonl");
    const proc = Bun.spawnSync(
      [
        RUNNER,
        "--allow-ffi",
        "--unsafe-shadowrealm",
        `--audit-log=${audit}`,
      ],
      {
        stdin: new TextEncoder().encode([
          'try { Function("return 1")(); } catch (e) {}',
          'const holder = { ctor: Function };',
          'try { holder.ctor("return 1")(); } catch (e) {}',
          'try { FFI.open("./missing"); } catch (e) {}',
          'new ShadowRealm().evaluate("new ShadowRealm(); 1");',
          "",
        ].join("\n")),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Loader audit exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const { effective, events } = readCapabilityEvents(audit);
    const ffiLayer = JSON.parse(effective[0].subject).layers[0].ffi;
    if (effective.length !== 1 || ffiLayer.allowAll !== true)
      throw new Error(`Loader audit effective set mismatch: ${JSON.stringify(effective)}`);
    const expected = [
      ["function.constructor", "deny", "Function", "<stdin>", 1],
      ["function.constructor", "deny", "Function", "<stdin>", 3],
      ["ffi.open", "allow", "./missing", "<stdin>", 4],
      ["shadow-realm.construct", "allow", "ShadowRealm", "<stdin>", 5],
      ["shadow-realm.construct", "allow", "ShadowRealm", "<shadow-realm-eval>", 1],
    ];
    if (events.length !== expected.length)
      throw new Error(`Loader audit expected ${expected.length} events, got ${JSON.stringify(events)}`);
    expected.forEach(([kind, decision, subject, file, line], index) => {
      const event = events[index];
      if (event.schemaVersion !== 1 ||
          event.kind !== kind ||
          event.decision !== decision ||
          event.subject !== subject ||
          event.source?.file !== file ||
          event.source?.line !== line ||
          typeof event.source?.column !== "number")
        throw new Error(`Loader audit event ${index} mismatch: ${JSON.stringify(event)}`);
    });

    const allowAudit = join(tmp, "function-allow.jsonl");
    const allow = Bun.spawnSync(
      [
        RUNNER,
        "--unsafe-function-constructor",
        `--audit-log=${allowAudit}`,
      ],
      {
        stdin: new TextEncoder().encode('Function("return 1")();\n'),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    if (allow.exitCode !== 0)
      throw new Error(`Loader Function audit exited ${allow.exitCode}: ${allow.stderr.toString()}`);
    const allowEvents = readCapabilityEvents(allowAudit).events;
    if (allowEvents.length !== 1 ||
        allowEvents[0].kind !== "function.constructor" ||
        allowEvents[0].decision !== "allow" ||
        allowEvents[0].source?.line !== 1)
      throw new Error(`Loader Function allow audit mismatch: ${JSON.stringify(allowEvents)}`);
  } finally {
    clean(tmp);
  }
});

// FFI.open coerces its argument before it asks for the capability, and the
// coercion here calls a built-in of its own. That nested call must hand the
// call site back whole: the decision and the refusal are located at FFI.open,
// exactly as they are when nothing runs in between.
await section("Loader: a capability decision keeps its call site across a nested built-in call...", async () => {
  const tmp = makeTmp();
  try {
    const script = join(tmp, "nested-call-site.js");
    writeFileSync(
      script,
      [
        'const outside = "./outside/library";',
        "const coerced = { toString() { Math.abs(1); return outside; } };",
        "try { FFI.open(outside); } catch (e) {}",
        "try { FFI.open(coerced); } catch (e) {}",
        "FFI.open(coerced);",
        "",
      ].join("\n"),
    );
    mkdirSync(join(tmp, "allowed"));
    const audit = join(tmp, "nested-call-site.jsonl");
    const proc = Bun.spawnSync(
      [
        RUNNER,
        script,
        `--allow-ffi=${join(tmp, "allowed")}`,
        `--audit-log=${audit}`,
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    const output = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 1)
      throw new Error(`Nested call site should exit 1 on the uncaught refusal, got ${proc.exitCode}: ${output}`);
    const { events } = readCapabilityEvents(audit);
    if (events.length !== 3 ||
        events.some((event) => event.kind !== "ffi.open" || event.decision !== "deny"))
      throw new Error(`Nested call site expected three ffi.open refusals, got ${JSON.stringify(events)}`);
    const [direct, nested, uncaught] = events.map((event) => event.source);
    if (direct?.line !== 3 || typeof direct?.column !== "number" || direct.column <= 0)
      throw new Error(`Nested call site direct refusal is not located: ${JSON.stringify(direct)}`);
    // Lines 3 and 4 lay the call out identically; line 5 drops the "try { ".
    if (nested?.file !== direct.file || nested?.line !== 4 || nested?.column !== direct.column)
      throw new Error(`Nested call site lost the call site across the nested call: ${JSON.stringify(nested)} vs ${JSON.stringify(direct)}`);
    const uncaughtColumn = direct.column - "try { ".length;
    if (uncaught?.file !== direct.file || uncaught?.line !== 5 || uncaught?.column !== uncaughtColumn)
      throw new Error(`Nested call site mislocated the uncaught refusal: ${JSON.stringify(uncaught)}`);
    for (const expected of [
      "PermissionDenied: ffi: ./outside/library",
      `nested-call-site.js:5:${uncaughtColumn}`,
      "5 | FFI.open(coerced);",
    ]) {
      if (!output.includes(expected))
        throw new Error(`Nested call site should report "${expected}", got: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: --audit-log fails closed when the output cannot be opened...", async () => {
  const tmp = makeTmp();
  try {
    const proc = Bun.spawnSync([RUNNER, `--audit-log=${tmp}`], {
      stdin: new TextEncoder().encode("1;\n"),
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode === 0)
      throw new Error("Loader audit log open failure should be fatal");
  } finally {
    clean(tmp);
  }
});

await section("Loader: --log and --audit-log reject the same output path...", async () => {
  const tmp = makeTmp();
  try {
    const shared = join(tmp, "combined.log");
    const alias = `${tmp}/./combined.log`;
    const proc = Bun.spawnSync(
      [RUNNER, `--log=${shared}`, `--audit-log=${alias}`],
      {
        stdin: new TextEncoder().encode('console.log("hello");\n'),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    if (proc.exitCode === 0)
      throw new Error("Loader should reject colliding log output paths");
    const diagnostic = proc.stdout.toString() + proc.stderr.toString();
    if (!diagnostic.includes("must write to different files"))
      throw new Error(`Loader collision error mismatch: ${diagnostic}`);
    if (existsSync(shared))
      throw new Error("Loader should validate colliding paths before opening either file");
  } finally {
    clean(tmp);
  }
});

await section("Runner: compiled calls of uncurried prelude methods keep working once a ShadowRealm exists...", async () => {
  // the baseline JIT compiles f and the prelude functions it reaches (Intl, Temporal) before the realm; afterwards a
  // call the JIT hands back to the interpreter must run on the registers as they were (#2185)
  const source = [
    'const f = () => new Intl.Locale("en-US").baseName + Temporal.Duration.from({ hours: 1 }).toString();',
    'Array.from({ length: 60 }, () => f());',
    "const realm = new ShadowRealm();",
    'Array.from({ length: 5 }, () => f()).join("|");',
    "",
  ].join("\n");
  const expected = Array.from({ length: 5 }, () => "en-USPT1H").join("|");
  const result = runLoaderJson(source, ["--unsafe-shadowrealm"]);
  if (result.exitCode !== 0 || result.json.files?.[0]?.result !== expected)
    throw new Error(`expected ${expected}, got ${JSON.stringify(result.json.files?.[0])}${result.stderr}`);
});

await section("Runner: an uncurried Function.prototype.call keeps working once the JIT compiles its caller...", async () => {
  // Function.prototype.call.bind(Function.prototype.call): the shifted call is the call native itself, which the
  // JIT's uncurry path must leave to the interpreter unshifted (#2185 review)
  const source = [
    "const u = Function.prototype.call.bind(Function.prototype.call);",
    "const f = ((x) => x + 1).bind(null);",
    "Array.from({ length: 100 }, () => u(f, null, 41)).join();",
    "",
  ].join("\n");
  const expected = Array.from({ length: 100 }, () => "42").join();
  const result = runLoaderJson(source, []);
  if (result.exitCode !== 0 || result.json.files?.[0]?.result !== expected)
    throw new Error(`expected 100 results of 42, got ${JSON.stringify(result.json.files?.[0])}${result.stderr}`);
});

// -- --global / --globals -------------------------------------------------------

await section("Loader: --host-environment module controls time, zone, and random streams...", async () => {
  const tmp = makeTmp();
  try {
    const providerPath = join(tmp, "host-environment.js");
    writeFileSync(
      providerPath,
      [
        "let epoch = 1700000000000000000n;",
        "let monotonic = 0n;",
        "export const epochNanoseconds = () => { const value = epoch; epoch += 1000000n; return value; };",
        "export const monotonicNanoseconds = () => { const value = monotonic; monotonic += 1000000n; return value; };",
        'export const timeZoneIdentifier = () => "Europe/London";',
        "export const random = (streamId) => streamId === 0n ? 0.25 : 0.75;",
        "",
      ].join("\n"),
    );

    const source = [
      "const child = new ShadowRealm();",
      "[",
      "  Date.now(),",
      "  Temporal.Now.instant().epochNanoseconds.toString(),",
      "  Temporal.Now.timeZoneId(),",
      '  new Intl.DateTimeFormat("en").resolvedOptions().timeZone,',
      "  Math.random(),",
      "  child.evaluate(\"Math.random()\"),",
      "  performance.timeOrigin,",
      "  performance.now(),",
      '].join("|");',
      "",
    ].join("\n");
    const expected =
      "1700000000001|1700000000002000000|Europe/London|Europe/London|0.25|0.75|1700000000000|1.5";

    const result = runLoaderJson(source, [
      `--host-environment=${providerPath}`,
      "--unsafe-shadowrealm",
    ]);
    if (result.exitCode !== 0 || result.json.files?.[0]?.result !== expected)
      throw new Error(
        `Loader host environment expected ${expected}, got ${result.json.files?.[0]?.result}${result.stderr}`,
      );

    const conflict = runLoaderJson("0;\n", [
      `--host-environment=${providerPath}`,
      "--deterministic",
    ]);
    const conflictOutput = JSON.stringify(conflict.json) + conflict.stderr;
    if (
      conflict.exitCode === 0 ||
      !conflictOutput.includes("cannot be combined with --deterministic")
    )
      throw new Error(
        `Loader should reject conflicting host environment options, got: ${conflictOutput}`,
      );

    const profileConflict = runLoaderJson("0;\n", [
      `--host-environment=${providerPath}`,
      "--profile-deterministic",
    ]);
    const profileConflictOutput =
      JSON.stringify(profileConflict.json) + profileConflict.stderr;
    if (
      profileConflict.exitCode === 0 ||
      !profileConflictOutput.includes(
        "cannot be combined with --profile-deterministic",
      )
    )
      throw new Error(
        `Loader should name --profile-deterministic when it conflicts with a host environment, got: ${profileConflictOutput}`,
      );
  } finally {
    clean(tmp);
  }
});

// CI runs in UTC, where a legacy date read as UTC and one read as local time
// agree. Pinning the zone through a provider puts one zone on each side of UTC.
await section("Loader: Date.parse reads legacy dates without an offset as local time...", async () => {
  const tmp = makeTmp();
  try {
    const source = [
      "const date = new Date(2024, 5, 15, 11, 30, 45);",
      "[",
      '  Date.parse("6/15/24"),',
      '  Date.parse("2024/06/15"),',
      '  Date.parse("Jun 15 2024"),',
      '  Date.parse("Sat Jun 15 2024 11:30:45"),',
      '  Date.parse("Sat, 15 Jun 2024 11:30:45"),',
      '  Date.parse("Sat Jun 15 2024 11:30:45 GMT+0200"),',
      '  Date.parse("2024-06-15"),',
      '  Date.parse("2024-06-15T00:00"),',
      "  Date.parse(date.toString()) === date.getTime(),",
      '].join("|");',
      "",
    ].join("\n");
    // Expected values are V8's (Node.js with TZ set to the same zone).
    const cases: [string, string][] = [
      [
        "America/Los_Angeles",
        "1718434800000|1718434800000|1718434800000|1718476245000|1718476245000|1718443845000|1718409600000|1718434800000|true",
      ],
      [
        "Asia/Tokyo",
        "1718377200000|1718377200000|1718377200000|1718418645000|1718418645000|1718443845000|1718409600000|1718377200000|true",
      ],
    ];
    for (const [zone, expected] of cases) {
      const providerPath = join(tmp, `${zone.replace("/", "-")}.js`);
      writeFileSync(
        providerPath,
        [
          "export const epochNanoseconds = () => 0n;",
          "export const monotonicNanoseconds = () => 0n;",
          `export const timeZoneIdentifier = () => "${zone}";`,
          "export const random = () => 0.5;",
          "",
        ].join("\n"),
      );
      const result = runLoaderJson(source, [`--host-environment=${providerPath}`]);
      const actual = result.json.files?.[0]?.result;
      if (result.exitCode !== 0 || actual !== expected)
        throw new Error(
          `Date.parse in ${zone} expected ${expected}, got ${actual}${result.stderr}`,
        );
    }
  } finally {
    clean(tmp);
  }
});

// CI runs in UTC, where local fields and the UTC instant agree. Off UTC the
// local fields of the first and last valid instants lie past the time value
// range, which applies to TimeClip(UTC(date)), after the offset comes off.
await section("Loader: Date applies the time value range after converting local time...", async () => {
  const tmp = makeTmp();
  try {
    const source = [
      "const local = (d) => new Date(d.getFullYear(), d.getMonth(), d.getDate(),",
      "  d.getHours(), d.getMinutes(), d.getSeconds(), d.getMilliseconds()).getTime();",
      "const nearEnd = new Date(8.64e15 - 3600000);",
      "const nearStart = new Date(-8.64e15 + 3600000);",
      "[",
      "  new Date(1970, 0, -99999999, 0, -420, 0, 0).getTime(),",
      "  new Date(1970, 0, 100000001, 0, 480, 0, -1).getTime(),",
      "  local(new Date(8.64e15)),",
      "  local(new Date(-8.64e15)),",
      "  nearEnd.setHours(nearEnd.getHours() + 1),",
      "  nearStart.setHours(nearStart.getHours() - 1),",
      "  Date.parse(new Date(8.64e15).toString()),",
      '  Date.parse("+275760-09-13T01:00:00"),',
      '].join("|");',
      "",
    ].join("\n");
    // Expected values are V8's (Node.js with TZ set to the same zone).
    const cases: [string, string][] = [
      [
        "America/Los_Angeles",
        "-8639999996822000|NaN|8640000000000000|-8640000000000000|8640000000000000|-8640000000000000|8640000000000000|NaN",
      ],
      [
        "Asia/Tokyo",
        "NaN|8639999996399999|8640000000000000|-8640000000000000|8640000000000000|-8640000000000000|8640000000000000|8639999971200000",
      ],
    ];
    for (const [zone, expected] of cases) {
      const providerPath = join(tmp, `${zone.replace("/", "-")}.js`);
      writeFileSync(
        providerPath,
        [
          "export const epochNanoseconds = () => 0n;",
          "export const monotonicNanoseconds = () => 0n;",
          `export const timeZoneIdentifier = () => "${zone}";`,
          "export const random = () => 0.5;",
          "",
        ].join("\n"),
      );
      const result = runLoaderJson(source, [`--host-environment=${providerPath}`]);
      const actual = result.json.files?.[0]?.result;
      if (result.exitCode !== 0 || actual !== expected)
        throw new Error(
          `Date range in ${zone} expected ${expected}, got ${actual}${result.stderr}`,
        );
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: --host-environment errors withhold provider source...", async () => {
  const tmp = makeTmp();
  try {
    const marker = "HOST_ENVIRONMENT_PRIVATE_SOURCE_XZ";
    const providerPath = join(tmp, "host-environment-secret.js");
    writeFileSync(
      providerPath,
      [
        "export const epochNanoseconds = () => 1700000000000000000n;",
        "export const monotonicNanoseconds = () => 0n;",
        'export const timeZoneIdentifier = () => "UTC";',
        `export const random = () => new Map().get("x"); // ${marker}`,
        "",
      ].join("\n"),
    );
    const guestPath = join(tmp, "host-environment-guest.js");
    writeFileSync(
      guestPath,
      ["Map.prototype.get = null;", "Math.random();", ""].join("\n"),
    );

    const proc = Bun.spawnSync(
      [
        RUNNER,
        guestPath,
        `--host-environment=${providerPath}`,
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    const output = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode === 0 || !output.includes("host-environment-secret.js:4:"))
      throw new Error(
        `Loader host environment should locate the provider throw, got: ${output}`,
      );
    if (output.includes(marker))
      throw new Error(
        `SECURITY: Loader host environment disclosed provider source: ${output}`,
      );
  } finally {
    clean(tmp);
  }
});

// CI runs in UTC, whose offset has no seconds. Before standard time most zones
// used local mean time (America/Los_Angeles -07:52:58, Asia/Tokyo +09:18:59);
// toString and toTimeString write only the hours and minutes of it.
await section("Loader: Date toString writes the hours and minutes of a local mean time offset...", async () => {
  const tmp = makeTmp();
  try {
    const source = [
      "const date = new Date(1800, 0, 1);",
      "[",
      "  date.toString(),",
      "  date.toTimeString(),",
      "  date.getSeconds(),",
      '  new Date("0020-01-01T00:00:00Z").toString(),',
      "  new Date(2024, 5, 15, 11, 30, 45).toString(),",
      '].join("|");',
      "",
    ].join("\n");
    // Expected values are V8's (Node.js with TZ set to the same zone),
    // without the optional zone name V8 appends.
    const cases: [string, string][] = [
      [
        "America/Los_Angeles",
        "Wed Jan 01 1800 00:00:00 GMT-0752|00:00:00 GMT-0752|0|Tue Dec 31 0019 16:07:02 GMT-0752|Sat Jun 15 2024 11:30:45 GMT-0700",
      ],
      [
        "Asia/Tokyo",
        "Wed Jan 01 1800 00:00:00 GMT+0918|00:00:00 GMT+0918|0|Wed Jan 01 0020 09:18:59 GMT+0918|Sat Jun 15 2024 11:30:45 GMT+0900",
      ],
      [
        // Local mean time -00:01:15: a negative offset under an hour keeps its sign.
        "Europe/London",
        "Wed Jan 01 1800 00:00:00 GMT-0001|00:00:00 GMT-0001|0|Tue Dec 31 0019 23:58:45 GMT-0001|Sat Jun 15 2024 11:30:45 GMT+0100",
      ],
    ];
    for (const [zone, expected] of cases) {
      const providerPath = join(tmp, `${zone.replace("/", "-")}.js`);
      writeFileSync(
        providerPath,
        [
          "export const epochNanoseconds = () => 0n;",
          "export const monotonicNanoseconds = () => 0n;",
          `export const timeZoneIdentifier = () => "${zone}";`,
          "export const random = () => 0.5;",
          "",
        ].join("\n"),
      );
      const result = runLoaderJson(source, [`--host-environment=${providerPath}`]);
      const actual = result.json.files?.[0]?.result;
      if (result.exitCode !== 0 || actual !== expected)
        throw new Error(
          `Date toString in ${zone} expected ${expected}, got ${actual}${result.stderr}`,
        );
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: --global option...", async () => {
  const { json } = runLoaderJson("x + y;\n", ["--global", "x=10", "--global", "y=20"]);
  if (json.files?.[0]?.result !== 30) throw new Error(`--global x+y should be 30, got ${json.files?.[0]?.result}`);
});

await section("Loader: Date local time keeps a zone's daylight saving time after 2037...", async () => {
  const tmp = makeTmp();
  try {
    const source = [
      "[",
      "  new Date(2049, 4, 1).getTime(),",
      "  new Date(2038, 6, 1, 12).getTimezoneOffset(),",
      "  new Date(2038, 0, 15, 12).getTimezoneOffset(),",
      "  new Date(2040, 2, 11, 2, 30).getHours(),",
      '].join("|");',
      "",
    ].join("\n");
    // Expected values are V8's (Node.js with TZ set to the same zone).
    const cases: [string, string][] = [
      ["America/Los_Angeles", "2503465200000|420|480|3"],
      ["Australia/Sydney", "2503404000000|-600|-660|2"],
      ["Europe/Dublin", "2503436400000|-60|0|2"],
    ];
    for (const [zone, expected] of cases) {
      const providerPath = join(tmp, `${zone.replace("/", "-")}.js`);
      writeFileSync(
        providerPath,
        [
          "export const epochNanoseconds = () => 0n;",
          "export const monotonicNanoseconds = () => 0n;",
          `export const timeZoneIdentifier = () => "${zone}";`,
          "export const random = () => 0.5;",
          "",
        ].join("\n"),
      );
      const result = runLoaderJson(source, [`--host-environment=${providerPath}`]);
      const actual = result.json.files?.[0]?.result;
      if (result.exitCode !== 0 || actual !== expected)
        throw new Error(
          `Date local time in ${zone} expected ${expected}, got ${actual}${result.stderr}`,
        );
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: a TZif file with only a footer rule follows it at every instant...", async () => {
  const tmp = makeTmp();
  try {
    // A minimal version 2 TZif file with no transitions and one local time
    // type, so the footer rule governs every instant. GOCCIA_TZDIR is read
    // before system zoneinfo and Windows ICU, so every platform reads it.
    const block = (): number[] => {
      const bytes = [...Buffer.from("TZif2"), ...new Array(15).fill(0)];
      const int32 = (value: number) =>
        bytes.push((value >>> 24) & 255, (value >>> 16) & 255, (value >>> 8) & 255, value & 255);
      // isutcnt, isstdcnt, leapcnt, timecnt, typecnt, charcnt
      for (const count of [0, 0, 0, 0, 1, 4]) int32(count);
      int32(-28800);
      bytes.push(0, 0, ...Buffer.from("PST"), 0);
      return bytes;
    };
    mkdirSync(join(tmp, "America"));
    writeFileSync(
      join(tmp, "America", "Los_Angeles"),
      Uint8Array.from([...block(), ...block(), ...Buffer.from("\nPST8PDT,M3.2.0,M11.1.0\n")]),
    );
    const source = [
      'const at = (instant) => Temporal.Instant.from(instant).toZonedDateTimeISO("America/Los_Angeles");',
      'const max = new Temporal.ZonedDateTime(8640000000000000000000n, "America/Los_Angeles");',
      "[",
      // The rule's offset even where full data has local mean time (-07:52:58).
      '  at("1850-07-01T12:00:00Z").offset,',
      '  at("2030-01-15T12:00:00Z").offset,',
      '  at("2030-07-01T12:00:00Z").offset,',
      "  max.offset,",
      '  max.getTimeZoneTransition("previous").toInstant().toString(),',
      '  String(max.getTimeZoneTransition("next")),',
      '].join("|");',
      "",
    ].join("\n");
    const expected = "-07:00|-08:00|-07:00|-07:00|+275760-03-09T10:00:00Z|null";
    const result = runLoaderJson(source, [], { env: { ...process.env, GOCCIA_TZDIR: tmp } });
    const actual = result.json.files?.[0]?.result;
    if (result.exitCode !== 0 || actual !== expected)
      throw new Error(`Slim TZif rule expected ${expected}, got ${actual}${result.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: ShadowRealm.importValue inherits the host module aliases...", async () => {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "real.js"), "export const v = 99;\n");
    const entry = join(tmp, "entry.js");
    writeFileSync(
      entry,
      [
        "const realm = new ShadowRealm();",
        'realm.importValue("aliased", "v").then(',
        '  (x) => console.log("child-resolved: " + x),',
        '  (e) => console.log("child-rejected: " + (e && e.constructor && e.constructor.name)),',
        ");",
        "",
      ].join("\n"),
    );
    // importValue's specifier is computed, so the module-graph exemption does
    // not cover it; the aliased file needs its own read grant.
    const proc = Bun.spawnSync(
      [
        RUNNER,
        entry,
        "--unsafe-shadowrealm",
        "--alias",
        `aliased=${join(tmp, "real.js")}`,
        `--allow-read=${join(tmp, "real.js")}`,
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Loader ShadowRealm alias import exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const out = proc.stdout.toString();
    if (!out.includes("child-resolved: 99"))
      throw new Error(`ShadowRealm.importValue should resolve a host alias in the child realm, got: ${out}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: relative aliases use the invocation or config directory...", async () => {
  const tmp = makeTmp();
  try {
    const loader = resolve(RUNNER);
    const project = join(tmp, "project");
    mkdirSync(join(project, "api-tests"), { recursive: true });
    mkdirSync(join(project, "src"), { recursive: true });
    writeFileSync(
      join(project, "api-tests", "alias.test.js"),
      [
        'import { value } from "@/value";',
        "console.log(value);",
        'new ShadowRealm().importValue("@/value", "value")',
        '  .then((childValue) => console.log("child-" + childValue));',
        "",
      ].join("\n"),
    );
    writeFileSync(join(project, "src", "value.js"), 'export const value = "project-root";\n');

    const cliProc = Bun.spawnSync(
      [
        loader,
        "api-tests/alias.test.js",
        "--source-type=module",
        "--unsafe-shadowrealm",
        "--alias",
        "@/=./src/",
        // The child realm's importValue is a computed specifier, so it needs
        // a read grant even inside the project; CLI scopes resolve from cwd.
        "--allow-read=./src",
      ],
      { cwd: project, stdout: "pipe", stderr: "pipe" },
    );
    if (cliProc.exitCode !== 0 ||
        !containsLine(cliProc.stdout.toString(), "project-root") ||
        !containsLine(cliProc.stdout.toString(), "child-project-root"))
      throw new Error(
        `Loader relative CLI alias should resolve from the invocation directory: ` +
        `${cliProc.stdout}${cliProc.stderr}`,
      );

    const baseConfigDirectory = join(tmp, "base-config");
    mkdirSync(baseConfigDirectory, { recursive: true });
    writeFileSync(
      join(baseConfigDirectory, "goccia.json"),
      JSON.stringify({ alias: ["@/=./src/"] }),
    );
    writeFileSync(
      join(project, "goccia.json"),
      JSON.stringify({
        extends: "../base-config/goccia.json",
        "source-type": "module",
        "unsafe-shadowrealm": true,
        // Config scopes resolve from the config file's directory.
        permissions: { "allow-read": ["./src"] },
      }),
    );
    const configProc = Bun.spawnSync(
      [loader, "-P", "project/api-tests/alias.test.js"],
      { cwd: tmp, stdout: "pipe", stderr: "pipe" },
    );
    if (configProc.exitCode !== 0 ||
        !containsLine(configProc.stdout.toString(), "project-root") ||
        !containsLine(configProc.stdout.toString(), "child-project-root"))
      throw new Error(
        `Loader inherited relative config alias should resolve from ` +
        `the active config directory: ${configProc.stdout}${configProc.stderr}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Loader: --globals file...", async () => {
  const tmp = makeTmp();
  try {
    const globalsPath = join(tmp, "globals.json");
    writeFileSync(globalsPath, JSON.stringify({ name: "goccia" }));
    const { json } = runLoaderJson("name;\n", [`--globals=${globalsPath}`]);
    if (json.files?.[0]?.result !== "goccia") throw new Error(`--globals should set name to "goccia", got ${json.files?.[0]?.result}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: raw U+FFFE, U+FFFF and accented text survive any process code page...", async () => {
  const tmp = makeTmp();
  try {
    // raw UTF-8 bytes, not escapes: e-acute and u-umlaut, then U+FFFF (EF BF BF) and U+FFFE (EF BF BE)
    const raw = Buffer.from([0xc3, 0xa9, 0xc3, 0xbc, 0xef, 0xbf, 0xbf, 0xef, 0xbf, 0xbe]);
    const globalsPath = join(tmp, "globals.json");
    writeFileSync(globalsPath, Buffer.concat([Buffer.from('{"name": "'), raw, Buffer.from('"}')]));
    const codes = "[s.length, s.charCodeAt(0), s.charCodeAt(1), s.charCodeAt(2), s.charCodeAt(3)].join();\n";
    const expected = "4,233,252,65535,65534";
    // the source and data are UTF-8 whatever the locale says; a Latin-1 locale must not change them
    for (const env of [undefined, { ...process.env, LC_ALL: "en_US.ISO-8859-1" }]) {
      const label = env ? "under LC_ALL=en_US.ISO-8859-1" : "by default";
      const fromGlobals = runLoaderJson("const s = name;\n" + codes, [`--globals=${globalsPath}`], { env });
      if (fromGlobals.json.files?.[0]?.result !== expected)
        throw new Error(`--globals ${label} should give ${expected}, got ${fromGlobals.json.files?.[0]?.result}`);
      const source = Buffer.concat([Buffer.from('const s = "'), raw, Buffer.from('";\n' + codes)]).toString("utf8");
      const fromStdin = runLoaderJson(source, [], { env });
      if (fromStdin.json.files?.[0]?.result !== expected)
        throw new Error(`stdin source ${label} should give ${expected}, got ${fromStdin.json.files?.[0]?.result}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: --global, --module, --hide-paths, snapshots and LC_ALL=C preserve U+FFFE and U+FFFF...", async () => {
  const tmp = makeTmp();
  try {
    const ffff = String.fromCharCode(0xffff);
    const fffe = String.fromCharCode(0xfffe);
    const codes = (expr: string) =>
      `(() => { const v = ${expr}; return Array.from({ length: v.length }, (_, i) => v.charCodeAt(i)).join(); })()`;

    // --global preserves U+FFFF, U+FFFE, accented, and astral text
    for (const [label, value, expected] of [
      ["U+FFFF", ffff, "65535"],
      ["U+FFFE", fffe, "65534"],
      ["accented", "\u00e9", "233"],
      ["astral", "\u{1F600}", "55357,56832"],
    ] as const) {
      const res = runLoaderJson(`${codes("g")};\n`, ["--global", `g=${value}`]);
      if (res.json.files?.[0]?.result !== expected)
        throw new Error(`--global ${label} should give ${expected}, got ${res.json.files?.[0]?.result}`);
    }

    // --module preserves U+FFFF and U+FFFE in inline module text
    {
      const entry = join(tmp, "inline-mod-entry.mjs");
      writeFileSync(entry, `import { s } from "m";\nconsole.log(${codes("s")});\n`);
      const res = Bun.spawnSync([RUNNER, "--module", `m=export const s = "${ffff}${fffe}";`, entry], {
        stdout: "pipe",
        stderr: "pipe",
      });
      if (res.exitCode !== 0 || !res.stdout.toString().includes("65535,65534"))
        throw new Error(`--module should preserve U+FFFF/U+FFFE, got exit=${res.exitCode} stdout=${res.stdout.toString()} stderr=${res.stderr.toString()}`);
    }

    // --hide-paths keeps U+FFFF and U+FFFE in PermissionDenied messages and ShownHostPath suggestions
    {
      const entry = join(tmp, "hide-paths-entry.mjs");
      writeFileSync(
        entry,
        `let msg = "";\ntry { await import("/outside/\\uFFFF-\\uFFFE.js"); } catch (e) { msg = e.message; }\nconsole.log(msg.includes("\\uFFFF-\\uFFFE") ? "ok" : "bad:" + msg);\n`,
      );
      const res = Bun.spawnSync([RUNNER, "--hide-paths", entry], { stdout: "pipe", stderr: "pipe" });
      if (res.exitCode !== 0 || !res.stdout.toString().includes("ok"))
        throw new Error(`--hide-paths should preserve U+FFFF/U+FFFE, got exit=${res.exitCode} stdout=${res.stdout.toString()} stderr=${res.stderr.toString()}`);

      const unhandled = join(tmp, "hide-paths-suggestion.mjs");
      writeFileSync(unhandled, `await import("/outside/\\uFFFF-\\uFFFE.js");\n`);
      const sug = Bun.spawnSync([RUNNER, "--hide-paths", unhandled], { stdout: "pipe", stderr: "pipe" });
      const sugOut = sug.stdout.toString("utf8") + sug.stderr.toString("utf8");
      const sugLine = sugOut.split("\n").find((line) => line.includes("Suggestion:")) ?? "";
      if (sug.exitCode === 0 || !sugLine.includes(`<external>/${ffff}-${fffe}.js`))
        throw new Error(`--hide-paths Suggestion should preserve U+FFFF/U+FFFE via ShownHostPath, got exit=${sug.exitCode} output=${sugOut}`);
    }

    // Static missing import keeps U+FFFF and U+FFFE in the "Resolved to:" candidate path
    {
      const missingEntry = join(tmp, "missing-static.mjs");
      writeFileSync(missingEntry, `import "./missing-\\uFFFF-\\uFFFE.js";\n`);
      const res = Bun.spawnSync([RUNNER, missingEntry], { stdout: "pipe", stderr: "pipe" });
      const combined = res.stdout.toString("utf8") + res.stderr.toString("utf8");
      const resolvedLine = combined.split("\n").find((line) => line.includes("Resolved to:")) ?? "";
      if (res.exitCode === 0 || !resolvedLine.includes(`missing-${ffff}-${fffe}.js`))
        throw new Error(`Resolved to: should preserve U+FFFF/U+FFFE, got exit=${res.exitCode} output=${combined}`);
    }

    // GocciaTestRunner snapshot mismatch and obsolete snapshot messages preserve U+FFFF and U+FFFE
    {
      const snapTest = join(tmp, "snap-nonchars.test.js");
      writeFileSync(snapTest, `test("snap", () => { expect("\\uFFFF\\uFFFE").toMatchInlineSnapshot(\`"a"\`); });\n`);
      const res = Bun.spawnSync([TESTRUNNER, "--no-progress", snapTest], { stdout: "pipe", stderr: "pipe" });
      const combined = res.stdout.toString("utf8") + res.stderr.toString("utf8");
      if (res.exitCode === 0 || !combined.includes(`Received: "${ffff}${fffe}"`))
        throw new Error(`snapshot mismatch should preserve U+FFFF/U+FFFE, got exit=${res.exitCode} output=${combined}`);

      const obsDir = join(tmp, "snap-obs");
      mkdirSync(join(obsDir, "__snapshots__"), { recursive: true });
      const obsTest = join(obsDir, "obs.test.js");
      writeFileSync(obsTest, `test("keep", () => { expect(1).toBe(1); });\n`);
      writeFileSync(
        join(obsDir, "__snapshots__", "obs.test.js.snap"),
        `// Goccia Snapshot v1\n\nexports[\`obsolete ${ffff}${fffe} 1\`] = \`"x"\`;\n`,
      );
      const obsRes = Bun.spawnSync([TESTRUNNER, "--no-progress", obsTest], {
        stdout: "pipe",
        stderr: "pipe",
        env: { ...process.env, CI: "true" },
      });
      const obsOut = obsRes.stdout.toString("utf8") + obsRes.stderr.toString("utf8");
      if (obsRes.exitCode === 0 || !obsOut.includes(`Obsolete snapshot: obsolete ${ffff}${fffe} 1`))
        throw new Error(`obsolete snapshot error should preserve U+FFFF/U+FFFE, got exit=${obsRes.exitCode} output=${obsOut}`);

      // Snapshots holding lone surrogates in value, test name, or inline snapshot must pass on the second run
      for (const [label, src] of [
        ["snapshot value holding a lone surrogate", 'test("s", () => { expect("a\\uD800b").toMatchSnapshot(); });\n'],
        ["snapshot test name holding a lone surrogate", 'test("s\\uD800n", () => { expect("ok").toMatchSnapshot(); });\n'],
        ["inline snapshot value holding a lone surrogate", 'test("s", () => { expect("a\\uD800b").toMatchInlineSnapshot(); });\n'],
      ] as const) {
        const snapDir = join(tmp, `snap-surr-${label.replace(/[^a-z0-9]+/gi, "-")}`);
        mkdirSync(snapDir, { recursive: true });
        const snapFile = join(snapDir, "surr.test.js");
        writeFileSync(snapFile, src);
        // --update-snapshots writes the snapshot in CI too, where a missing one otherwise fails the first run
        const run1 = Bun.spawnSync([resolve(TESTRUNNER), "--no-progress", "--update-snapshots", snapFile], {
          cwd: snapDir,
          stdout: "pipe",
          stderr: "pipe",
        });
        if (run1.exitCode !== 0)
          throw new Error(`${label} failed on first run: exit=${run1.exitCode} out=${run1.stdout.toString("utf8")}${run1.stderr.toString("utf8")}`);
        const run2 = Bun.spawnSync([resolve(TESTRUNNER), "--no-progress", snapFile], {
          cwd: snapDir,
          stdout: "pipe",
          stderr: "pipe",
          env: { ...process.env, CI: "true" },
        });
        if (run2.exitCode !== 0)
          throw new Error(`${label} failed on second run: exit=${run2.exitCode} out=${run2.stdout.toString("utf8")}${run2.stderr.toString("utf8")}`);
      }
    }

    // Bare module resolver CommonJS refusal preserves U+FFFF, U+FFFE, and accented text
    {
      const cjsSrc =
        'import("./mod\\u00e9\\ufffe\\uffff.cjs").then(\n' +
        '  () => print("UNEXPECTED_OK"),\n' +
        '  (e) => print(e.message.includes("./mod\\u00e9\\ufffe\\uffff.cjs") ? "CJS_OK" : "CJS_BAD:" + e.message)\n' +
        ');\n';
      const cjsRes = Bun.spawnSync([TEST262RUNNER, "--eval-host"], {
        stdin: new TextEncoder().encode(cjsSrc),
        stdout: "pipe",
        stderr: "pipe",
      });
      const cjsOut = cjsRes.stdout.toString("utf8") + cjsRes.stderr.toString("utf8");
      if (cjsRes.exitCode !== 0 || !cjsOut.includes("CJS_OK"))
        throw new Error(`CommonJS refusal should preserve U+FFFF/U+FFFE/accented text, got exit=${cjsRes.exitCode} output=${cjsOut}`);
    }

    // Function.prototype.toString, new Function, call-site TypeError, and Intl preserve U+FFFF, U+FFFE and accented text under LC_ALL=C
    const envs: (Record<string, string | undefined> | undefined)[] =
      process.platform === "win32" ? [undefined] : [undefined, { ...process.env, LC_ALL: "C" }];
    const program = [
      `const fn = () => "${ffff}${fffe}\u00e9";`,
      `const src = fn.toString();`,
      `let dyn = ""; try { dyn = new Function('return "\\uFFFF\\uFFFE\\u00e9"')(); } catch (e) { dyn = "THREW:" + e.message; }`,
      `let callMsg = ""; try { ({})["${ffff}${fffe}\u00e9"](); } catch (e) { callMsg = e.message; }`,
      `const lf = new Intl.ListFormat("en").format(["\\uFFFF", "\\uFFFE", "\\u00e9"]);`,
      `const nf = new Intl.NumberFormat("fr-FR").format(1234.5);`,
      `const nfGara = new Intl.NumberFormat("fr-FR", { numberingSystem: "gara" }).format(1234.5);`,
      `const up = "a\\uFFFF\\uFFFE\\u00e9".toLocaleUpperCase("en");`,
      `const checks = [`,
      `  ["Function.prototype.toString", src.includes("${ffff}${fffe}\u00e9")],`,
      `  ["new Function", dyn === "${ffff}${fffe}\u00e9"],`,
      `  ["call-site TypeError", callMsg.includes("${ffff}${fffe}\u00e9")],`,
      `  ["Intl.ListFormat", lf.includes("${ffff}") && lf.includes("${fffe}") && lf.includes("\u00e9")],`,
      `  ["Intl.NumberFormat", nf.includes("\\u202f")],`,
      `  ["Intl.NumberFormat numberingSystem MapDigits", nfGara === "\\u{10D41}\\u202f\\u{10D42}\\u{10D43}\\u{10D44},\\u{10D45}"],`,
      `  ["String.prototype.toLocaleUpperCase", up === "A${ffff}${fffe}\u00c9"],`,
      `];`,
      `const failed = checks.filter(([, ok]) => !ok).map(([name]) => name);`,
      `failed.length === 0 ? "ok" : "failed: " + failed.join(", ");`,
    ].join("\n");
    for (const env of envs) {
      const label = env ? "under LC_ALL=C" : "by default";
      const res = runLoaderJson(program, ["--unsafe-function-constructor"], { env });
      if (res.json.files?.[0]?.result !== "ok")
        throw new Error(`engine text ${label} failed checks: ${res.json.files?.[0]?.result}`);
    }

    // Lone surrogates in import specifiers and config module manifests must not get around read permissions under an ASCII locale
    if (process.platform !== "win32") {
      const cEnv = { ...process.env, LC_ALL: "C" };
      const permRoot = join(tmp, "surrogate-read-perms");
      const proj = join(permRoot, "proj");
      const outside = join(permRoot, "outside");
      mkdirSync(proj, { recursive: true });
      mkdirSync(outside, { recursive: true });
      writeFileSync(join(proj, "mod-e.js"), "export const v = 7;\n");
      writeFileSync(join(outside, "mod-e.js"), "export const v = 99;\n");
      writeFileSync(join(proj, "man-e.json"), JSON.stringify({ "virt:a": { content: "export const v = 7;" } }));
      writeFileSync(join(outside, "man-e.json"), JSON.stringify({ "virt:a": { content: "export const v = 99;" } }));
      writeFileSync(join(proj, "man-e.js"), 'export default { "virt:a": { content: "export const v = 7;" } };\n');
      writeFileSync(join(outside, "man-e.js"), 'export default { "virt:a": { content: "export const v = 99;" } };\n');

      const denyStatic = join(proj, "deny-static.mjs");
      writeFileSync(denyStatic, 'import { v } from "./mod-\\uD800e.js";\nconsole.log("read " + v);\n');
      const outsideStatic = join(proj, "outside-static.mjs");
      writeFileSync(outsideStatic, 'import { v } from "./.\\uD800./outside/mod-e.js";\nconsole.log("outside " + v);\n');
      const denyDynLit = join(proj, "deny-dyn-lit.mjs");
      writeFileSync(denyDynLit, 'import("./mod-\\uD800e.js").then(m => console.log("read " + m.v));\n');
      const outsideDynLit = join(proj, "outside-dyn-lit.mjs");
      writeFileSync(outsideDynLit, 'import("./.\\uD800./outside/mod-e.js").then(m => console.log("outside " + m.v));\n');
      const denyDynComp = join(proj, "deny-dyn-comp.mjs");
      writeFileSync(denyDynComp, 'const p = "./mod-\\uD800e.js";\nimport(p).then(m => console.log("read " + m.v));\n');

      for (const [desc, args, cwd] of [
        [
          "a lone surrogate in an import specifier does not get around a read deny under an ASCII locale",
          [denyStatic, "--allow-read=.", "--deny-read=./mod-e.js"],
          proj,
        ],
        [
          "a lone surrogate in an import specifier does not escape the project root under an ASCII locale",
          [outsideStatic],
          proj,
        ],
        [
          "a lone surrogate in a literal dynamic import() does not get around a read deny under an ASCII locale",
          [denyDynLit, "--allow-read=.", "--deny-read=./mod-e.js"],
          proj,
        ],
        [
          "a lone surrogate in a literal dynamic import() does not escape the project root under an ASCII locale",
          [outsideDynLit],
          proj,
        ],
        [
          "a lone surrogate in a computed dynamic import() does not get around a read deny under an ASCII locale",
          [denyDynComp, "--allow-read=.", "--deny-read=./mod-e.js"],
          proj,
        ],
      ] as const) {
        const res = Bun.spawnSync([resolve(RUNNER), ...args], { cwd, env: cEnv, stdout: "pipe", stderr: "pipe" });
        const combined = res.stdout.toString("utf8") + res.stderr.toString("utf8");
        if (res.exitCode === 0 || !combined.includes("PermissionDenied"))
          throw new Error(`${desc}: expected PermissionDenied, got exit=${res.exitCode} output=${combined}`);
      }

      for (const ext of ["json", "js"] as const) {
        const cfgDenyDir = join(permRoot, `cfg-deny-${ext}`);
        mkdirSync(cfgDenyDir, { recursive: true });
        writeFileSync(join(cfgDenyDir, `man-e.${ext}`), readFileSync(join(proj, `man-e.${ext}`)));
        writeFileSync(join(cfgDenyDir, "goccia.json"), `{"modules": "./man-\\uD800e.${ext}"}\n`);
        writeFileSync(join(cfgDenyDir, "app.mjs"), 'import { v } from "virt:a";\nconsole.log("read " + v);\n');
        const cfgDenyRes = Bun.spawnSync(
          [resolve(RUNNER), "app.mjs", "--allow-read=.", `--deny-read=./man-e.${ext}`],
          { cwd: cfgDenyDir, env: cEnv, stdout: "pipe", stderr: "pipe" },
        );
        const cfgDenyOut = cfgDenyRes.stdout.toString("utf8") + cfgDenyRes.stderr.toString("utf8");
        if (cfgDenyRes.exitCode === 0 || !cfgDenyOut.includes("PermissionDenied"))
          throw new Error(
            `a lone surrogate in a config .${ext} modules path does not get around a read deny under an ASCII locale: got exit=${cfgDenyRes.exitCode} output=${cfgDenyOut}`,
          );

        const cfgOutDir = join(permRoot, `cfg-out-${ext}`);
        mkdirSync(cfgOutDir, { recursive: true });
        writeFileSync(join(cfgOutDir, "goccia.json"), `{"modules": "./.\\uD800./outside/man-e.${ext}"}\n`);
        writeFileSync(join(cfgOutDir, "app.mjs"), 'import { v } from "virt:a";\nconsole.log("outside " + v);\n');
        const cfgOutRes = Bun.spawnSync(
          [resolve(RUNNER), "app.mjs"],
          { cwd: cfgOutDir, env: cEnv, stdout: "pipe", stderr: "pipe" },
        );
        const cfgOutOut = cfgOutRes.stdout.toString("utf8") + cfgOutRes.stderr.toString("utf8");
        if (cfgOutRes.exitCode === 0 || !cfgOutOut.includes("PermissionDenied"))
          throw new Error(
            `a lone surrogate in a config .${ext} modules path does not escape the project root under an ASCII locale: got exit=${cfgOutRes.exitCode} output=${cfgOutOut}`,
          );
      }
    }
  } finally {
    clean(tmp);
  }
});

await section("URL and URLSearchParams: accented text, U+FFFE and U+FFFF survive any process code page...", async () => {
  // escapes only, so the source is ASCII: what is checked is the text the URL host functions hand back
  const source =
    'const p = new URLSearchParams("a=caf\\u00e9\\uffff&\\u00fc\\ufffe=1");\n' +
    'const codes = (s) => Array.from(s, (c) => c.charCodeAt(0)).join(".");\n' +
    'const viaUrl = new URL("http://h/?a=\\u00e9\\uffff").searchParams.get("a");\n' +
    '[codes(p.get("a")), codes([...p.keys()][1]), p.toString(), codes(viaUrl)].join();\n';
  const expected = "99.97.102.233.65535,252.65534,a=caf%C3%A9%EF%BF%BF&%C3%BC%EF%BF%BE=1,233.65535";
  // a parsed name or value is the same text whatever the locale says: a Latin-1 or ASCII locale must not change it.
  // The Latin-1 name is the spelling macOS has (glibc takes it too); a locale that is not installed runs as "C"
  for (const locale of [undefined, "en_US.ISO8859-1", "C"]) {
    const label = locale ? `under LC_ALL=${locale}` : "by default";
    const env = locale ? { ...process.env, LC_ALL: locale } : undefined;
    const { json } = runLoaderJson(source, [], { env });
    if (json.files?.[0]?.result !== expected)
      throw new Error(`a parsed query ${label} should give ${expected}, got ${json.files?.[0]?.result}`);
  }
});

/**
 * Builds a throwaway project with a node_modules tree covering the shapes
 * docs/module-resolution.md describes: an exports map with a wildcard, a
 * transitive bare dependency behind "main", and a CommonJS-only package.
 * Returns the project directory.
 */
const writeNodeModulesProject = (tmp: string): string => {
  const project = join(tmp, "project");
  const packageDirectory = (name: string): string => {
    const directory = join(project, "node_modules", name);
    mkdirSync(directory, { recursive: true });
    return directory;
  };

  mkdirSync(project, { recursive: true });
  writeFileSync(
    join(project, "app.js"),
    [
      'import { chain } from "pkg-exports";',
      'import { widen } from "pkg-exports/sub/widen";',
      "console.log(chain() + \":\" + widen(21));",
      "",
    ].join("\n"),
  );

  const exportsPackage = packageDirectory("pkg-exports");
  mkdirSync(join(exportsPackage, "src"), { recursive: true });
  writeFileSync(
    join(exportsPackage, "package.json"),
    JSON.stringify({
      name: "pkg-exports",
      type: "module",
      exports: { ".": { import: "./index.js" }, "./sub/*": "./src/*.ts" },
    }),
  );
  writeFileSync(
    join(exportsPackage, "index.js"),
    ['import { label } from "pkg-main";', "export const chain = () => label;", ""].join("\n"),
  );
  writeFileSync(
    join(exportsPackage, "src", "widen.ts"),
    "export const widen = (value: number): number => value * 2;\n",
  );

  const mainPackage = packageDirectory("pkg-main");
  writeFileSync(
    join(mainPackage, "package.json"),
    JSON.stringify({ name: "pkg-main", type: "module", main: "./entry.js" }),
  );
  writeFileSync(join(mainPackage, "entry.js"), 'export const label = "chained";\n');

  const commonjsPackage = packageDirectory("pkg-commonjs");
  writeFileSync(
    join(commonjsPackage, "package.json"),
    JSON.stringify({ name: "pkg-commonjs", main: "./index.js" }),
  );
  writeFileSync(
    join(commonjsPackage, "index.js"),
    ['const helper = require("./helper.js");', "module.exports = { helper };", ""].join("\n"),
  );
  writeFileSync(join(commonjsPackage, "helper.js"), "module.exports = 1;\n");

  return project;
};

await section("Loader: bare specifiers stay sealed without --allow-import=node_modules...", async () => {
  const tmp = makeTmp();
  try {
    const project = writeNodeModulesProject(tmp);
    const proc = Bun.spawnSync([resolve(RUNNER), "app.js", "--source-type=module"], {
      cwd: project,
      stdout: "pipe",
      stderr: "pipe",
    });
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode === 0)
      throw new Error(`A bare specifier must fail without the opt-in, got: ${out}`);
    if (!out.includes('Cannot resolve bare module specifier "pkg-exports"'))
      throw new Error(`Expected the sealed-default message, got: ${out}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --allow-import=node_modules resolves exports, wildcards, and transitive deps...", async () => {
  const tmp = makeTmp();
  try {
    const project = writeNodeModulesProject(tmp);
    const proc = Bun.spawnSync(
      [resolve(RUNNER), "app.js", "--source-type=module", "--allow-import=node_modules"],
      { cwd: project, stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0 || !containsLine(proc.stdout.toString(), "chained:42"))
      throw new Error(
        `--allow-import=node_modules should resolve the run: ${proc.stdout}${proc.stderr}`,
      );

    // The config-file spelling has to reach the resolver too, since a project
    // that needs the capability wants it recorded, not retyped.
    writeFileSync(join(project, "goccia.json"), JSON.stringify({ permissions: { "allow-import": ["node_modules"] } }));
    const configProc = Bun.spawnSync([resolve(RUNNER), "-P", "app.js", "--source-type=module"], {
      cwd: project,
      stdout: "pipe",
      stderr: "pipe",
    });
    if (configProc.exitCode !== 0 || !containsLine(configProc.stdout.toString(), "chained:42"))
      throw new Error(
        `"permissions": { "allow-import": ["node_modules"] } should resolve from a config file: ${configProc.stdout}${configProc.stderr}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Loader: --allow-import=node_modules=<dir> caps the ancestor walk...", async () => {
  const tmp = makeTmp();
  try {
    const project = writeNodeModulesProject(tmp);
    // The ceiling names a directory below the one holding node_modules, so the
    // walk can never reach the packages the unbounded form finds.
    const inner = join(project, "src");
    mkdirSync(inner, { recursive: true });
    writeFileSync(join(inner, "app.js"), 'import "pkg-exports";\n');
    const proc = Bun.spawnSync(
      [resolve(RUNNER), "src/app.js", "--source-type=module", `--allow-import=node_modules=${inner}`],
      { cwd: project, stdout: "pipe", stderr: "pipe" },
    );
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode === 0)
      throw new Error(`A ceiling below node_modules must not resolve, got: ${out}`);
    if (!out.includes('Module not found: "pkg-exports"'))
      throw new Error(`Expected a not-found failure inside the ceiling, got: ${out}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: a relative config ceiling anchors to the config file...", async () => {
  const tmp = makeTmp();
  try {
    const project = writeNodeModulesProject(tmp);
    const foreign = join(tmp, "foreign");
    mkdirSync(foreign, { recursive: true });

    // "./" names the project directory because the config file lives there —
    // not whatever directory the command happened to be run from. Running from
    // a foreign cwd is the whole point: anchored to the cwd this would look
    // for <foreign>/node_modules and find nothing.
    writeFileSync(join(project, "goccia.json"), JSON.stringify({ permissions: { "allow-import": ["node_modules=./"] } }));
    const proc = Bun.spawnSync(
      [resolve(RUNNER), "-P", join(project, "app.js"), "--source-type=module"],
      { cwd: foreign, stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0 || !containsLine(proc.stdout.toString(), "chained:42"))
      throw new Error(
        `A relative config ceiling should resolve from a foreign cwd: ${proc.stdout}${proc.stderr}`,
      );

    // And it really is a ceiling, not an ignored value: pointing it at a
    // subdirectory that holds no node_modules must refuse.
    const inner = join(project, "src");
    mkdirSync(inner, { recursive: true });
    writeFileSync(join(inner, "app.js"), 'import "pkg-exports";\n');
    writeFileSync(join(project, "goccia.json"), JSON.stringify({ permissions: { "allow-import": ["node_modules=./src"] } }));
    const bounded = Bun.spawnSync(
      [resolve(RUNNER), "-P", join(inner, "app.js"), "--source-type=module"],
      { cwd: foreign, stdout: "pipe", stderr: "pipe" },
    );
    const boundedOut = bounded.stdout.toString() + bounded.stderr.toString();
    if (bounded.exitCode === 0 || !boundedOut.includes('Module not found: "pkg-exports"'))
      throw new Error(`An anchored ceiling should bound the walk, got: ${boundedOut}`);
  } finally {
    clean(tmp);
  }
});

// macOS's temporary directory is /var, a link to /private/var, and Windows
// hands out 8.3 short names: the config's relative ceiling is resolved from
// its canonical directory while the script is named through the link. A
// symlinked temporary directory reproduces that on Linux.
await section("Loader: a relative config ceiling holds when the project is reached through a link...", async () => {
  if (process.platform === "win32") return;
  const tmp = makeTmp();
  try {
    const real = join(tmp, "real");
    mkdirSync(real, { recursive: true });
    const project = writeNodeModulesProject(real);
    const link = join(tmp, "link");
    symlinkSync(real, link);
    const foreign = join(tmp, "foreign");
    mkdirSync(foreign, { recursive: true });
    writeFileSync(join(project, "goccia.json"), JSON.stringify({ permissions: { "allow-import": ["node_modules=./"] } }));
    const proc = Bun.spawnSync(
      [resolve(RUNNER), "-P", join(link, "project", "app.js"), "--source-type=module"],
      { cwd: foreign, stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0 || !containsLine(proc.stdout.toString(), "chained:42"))
      throw new Error(`A relative config ceiling should hold through a link: ${proc.stdout}${proc.stderr}`);

    // Still a ceiling: bounded at a directory with no node_modules, it refuses.
    mkdirSync(join(project, "src"), { recursive: true });
    writeFileSync(join(project, "src", "app.js"), 'import "pkg-exports";\n');
    writeFileSync(join(project, "goccia.json"), JSON.stringify({ permissions: { "allow-import": ["node_modules=./src"] } }));
    const bounded = Bun.spawnSync(
      [resolve(RUNNER), "-P", join(link, "project", "src", "app.js"), "--source-type=module"],
      { cwd: foreign, stdout: "pipe", stderr: "pipe" },
    );
    const boundedOut = bounded.stdout.toString() + bounded.stderr.toString();
    if (bounded.exitCode === 0 || !boundedOut.includes('Module not found: "pkg-exports"'))
      throw new Error(`A ceiling reached through a link should bound the walk, got: ${boundedOut}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --allow-import=node_modules audits every node_modules resolution...", async () => {
  const tmp = makeTmp();
  try {
    const project = writeNodeModulesProject(tmp);
    const audit = join(tmp, "node-modules-audit.jsonl");
    const proc = Bun.spawnSync(
      [
        resolve(RUNNER),
        "app.js",
        "--source-type=module",
        "--allow-import=node_modules=.",
        `--audit-log=${audit}`,
      ],
      { cwd: project, stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Audited run should still resolve: ${proc.stdout}${proc.stderr}`);
    // The grant is part of the effective set, as an import scope carrying the
    // *expanded* ceiling — the path the resolver compares against. Each bare
    // specifier the run resolves is then its own allow decision.
    const { effective, events } = readCapabilityEvents(audit);
    const importLayer = JSON.parse(effective[0].subject).layers[0].import;
    if (JSON.stringify(importLayer.allow) !== JSON.stringify([`node_modules=${realpathSync(project)}`]))
      throw new Error(`node_modules grant should be in the effective set: ${JSON.stringify(effective)}`);
    if (events.length === 0 ||
        events.some((event) => event.kind !== "import.node-modules" || event.decision !== "allow") ||
        !events.some((event) => event.subject === "pkg-exports"))
      throw new Error(`node_modules resolutions should each be audited: ${JSON.stringify(events)}`);

    // The unbounded form carries no ceiling.
    const unboundedAudit = join(tmp, "unbounded-audit.jsonl");
    const unbounded = Bun.spawnSync(
      [
        resolve(RUNNER),
        "app.js",
        "--source-type=module",
        "--allow-import=node_modules",
        `--audit-log=${unboundedAudit}`,
      ],
      { cwd: project, stdout: "pipe", stderr: "pipe" },
    );
    if (unbounded.exitCode !== 0)
      throw new Error(`Unbounded audited run should resolve: ${unbounded.stderr}`);
    const unboundedEffective = readCapabilityEvents(unboundedAudit).effective;
    if (JSON.stringify(JSON.parse(unboundedEffective[0].subject).layers[0].import.allow) !==
        JSON.stringify(["node_modules"]))
      throw new Error(`Unbounded grant should carry no ceiling: ${JSON.stringify(unboundedEffective)}`);

    // Without the grant a bare specifier stays sealed, and the refusal is
    // audited as a deny.
    const sealedAudit = join(tmp, "sealed-audit.jsonl");
    const sealed = Bun.spawnSync(
      [resolve(RUNNER), "app.js", "--source-type=module", `--audit-log=${sealedAudit}`],
      { cwd: project, stdout: "pipe", stderr: "pipe" },
    );
    if (sealed.exitCode === 0) throw new Error("A bare specifier must fail without the grant");
    const sealedEvents = readCapabilityEvents(sealedAudit).events;
    if (sealedEvents.length !== 1 ||
        sealedEvents[0].kind !== "import.node-modules" ||
        sealedEvents[0].decision !== "deny")
      throw new Error(`A sealed bare specifier should audit one deny: ${JSON.stringify(sealedEvents)}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: package resolution cannot escape the package directory...", async () => {
  const tmp = makeTmp();
  try {
    const project = writeNodeModulesProject(tmp);
    // A real file outside every package: a pass means refusal, not a miss.
    writeFileSync(join(project, "node_modules", "escaped.js"), "export const escaped = 1;\n");

    for (const specifier of [
      "pkg-main/../escaped.js", // legacy subpath taken literally
      "pkg-exports/sub/../../escaped", // pattern star value
      "pkg-main/node_modules/escaped", // node_modules segment
    ]) {
      writeFileSync(join(project, "escape.js"), `import ${JSON.stringify(specifier)};\n`);
      const proc = Bun.spawnSync(
        [resolve(RUNNER), "escape.js", "--source-type=module", "--allow-import=node_modules"],
        { cwd: project, stdout: "pipe", stderr: "pipe" },
      );
      const out = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode === 0)
        throw new Error(`${specifier} escaped the package directory: ${out}`);
      if (!out.includes(`Module not found: ${JSON.stringify(specifier)}`))
        throw new Error(`${specifier} should be a plain not-found refusal, got: ${out}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: a CommonJS package is refused by name, not parsed...", async () => {
  const tmp = makeTmp();
  try {
    const project = writeNodeModulesProject(tmp);
    writeFileSync(join(project, "cjs.js"), 'import "pkg-commonjs";\n');
    const proc = Bun.spawnSync(
      [resolve(RUNNER), "cjs.js", "--source-type=module", "--allow-import=node_modules"],
      { cwd: project, stdout: "pipe", stderr: "pipe" },
    );
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode === 0) throw new Error(`A CommonJS package must fail, got: ${out}`);
    if (
      !out.includes(
        'Package "pkg-commonjs" resolved to a CommonJS file (index.js); GocciaScript loads only ES modules',
      )
    )
      throw new Error(`Expected the named CommonJS refusal, got: ${out}`);
    if (out.includes("SyntaxError"))
      throw new Error(`A CommonJS package must not reach the parser, got: ${out}`);
    // ADR 0108: the expanded path is a host-only diagnostic line, never part of
    // the message a script can read. Matched by tail rather than by the full
    // path the test built, because the platform may hand back a temp directory
    // through a symlink (macOS /var -> /private/var) that the engine resolves.
    if (!/Resolved to: .*[\\/]node_modules[\\/]pkg-commonjs[\\/]index\.js/.test(out))
      throw new Error(`Expected the host-side resolved-path line, got: ${out}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --globals JSON5 file...", async () => {
  const tmp = makeTmp();
  try {
    const globalsPath = join(tmp, "globals.json5");
    writeFileSync(globalsPath, [
      "{",
      "  // JSON5 globals allow comments and unquoted keys",
      "  unquoted: 'goccia',",
      "  maxRetries: 3,",
      "  nested: { enabled: true, },",
      "}",
      "",
    ].join("\n"));
    const { exitCode, json, stderr } = runLoaderJson("unquoted + ':' + maxRetries + ':' + nested.enabled;\n", [`--globals=${globalsPath}`]);
    if (exitCode !== 0) throw new Error(`--globals JSON5 exited ${exitCode}: ${stderr}`);
    if (json.files?.[0]?.result !== "goccia:3:true")
      throw new Error(`--globals JSON5 should inject parsed values, got ${json.files?.[0]?.result}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --globals TOML file...", async () => {
  const tmp = makeTmp();
  try {
    const globalsPath = join(tmp, "globals.toml");
    const nameValue = "Jos\u00e9";
    const quotedKey = "d\u00e9j\u00e0";
    writeFileSync(globalsPath, [
      `name = "${nameValue}"`,
      `"${quotedKey}" = "vu"`,
      "count = 3",
      "",
    ].join("\n"));
    const { exitCode, json, stderr } = runLoaderJson(`name + ':' + globalThis["${quotedKey}"] + ':' + count;\n`, [`--globals=${globalsPath}`]);
    if (exitCode !== 0) throw new Error(`--globals TOML exited ${exitCode}: ${stderr}`);
    if (json.files?.[0]?.result !== "Jos\u00e9:vu:3")
      throw new Error(`--globals TOML should inject UTF-8 parsed values, got ${json.files?.[0]?.result}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --global overrides --globals file...", async () => {
  const tmp = makeTmp();
  try {
    const globalsPath = join(tmp, "globals.json");
    writeFileSync(globalsPath, JSON.stringify({ name: "goccia" }));
    const { json } = runLoaderJson("name;\n", [`--globals=${globalsPath}`, "--global", "name=override"]);
    if (json.files?.[0]?.result !== "override") throw new Error(`--global should override --globals, got ${json.files?.[0]?.result}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --globals from JS module...", async () => {
  const tmp = makeTmp();
  try {
    const moduleJsPath = join(tmp, "module.js");
    writeFileSync(moduleJsPath, 'export const name = "module-value";\n');
    const { json } = runLoaderJson("name;\n", [`--globals=${moduleJsPath}`]);
    if (json.files?.[0]?.result !== "module-value") throw new Error(`--globals JS module should set name, got ${json.files?.[0]?.result}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: CLI and config globals modules load before tests...", async () => {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "dependency.js"), "export const value = 42;\n");
    writeFileSync(join(tmp, "globals.js"), [
      'import { value } from "./dependency.js";',
      'if (typeof test !== "undefined") throw new Error("testing globals attached too early");',
      "globalThis.globalsModuleSideEffect = value;",
      "export const injected = { value };",
      'export const priority = "module";',
      "",
    ].join("\n"));
    writeFileSync(join(tmp, "base.json"), '{"priority":"structured","fromStructured":true}\n');
    for (const route of ["config", "cli"]) {
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify(
        route === "config" ? { globals: ["./base.json", "./globals.js"] } : {},
      ));
      writeFileSync(join(tmp, "suite.test.js"), [
        "const atImport = injected.value;",
        'test("globals are ready before the suite loads", () => {',
        "  expect(atImport).toBe(42);",
        "  expect(fromStructured).toBe(true);",
        '  expect(priority).toBe("inline");',
        `  expect(typeof globalsModuleSideEffect).toBe("${route === "cli" ? "number" : "undefined"}");`,
        "});",
        "",
      ].join("\n"));
      const result = Bun.spawnSync([
        resolve(TESTRUNNER), "-P", "suite.test.js", "--no-progress", "--output=json",
        ...(route === "cli" ? ["--globals=./base.json", "--globals=./globals.js"] : []),
        "--global=priority=inline",
      ], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 30_000 });
      const output = result.stdout.toString();
      if (result.exitCode !== 0)
        throw new Error(`${route} globals module failed: ${output}\n${result.stderr}`);
      const report = JSON.parse(output);
      if (report.ok !== true || report.passed !== 1 || report.failed !== 0)
        throw new Error(`${route} globals module did not run its test: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: jobs a --globals JS module leaves pending run with the script...", async () => {
  const tmp = makeTmp();
  try {
    // The module is evaluated before the entry script starts. The script must
    // still run the jobs it leaves pending rather than start on an empty
    // queue.
    const moduleJsPath = join(tmp, "module.js");
    writeFileSync(
      moduleJsPath,
      'export const settled = (async () => { await null; return "settled"; })();\n',
    );
    const source = [
      'let seen = "pending";',
      "settled.then((value) => { seen = value; });",
      "await null; await null; await null; await null;",
      'console.log("seen:" + seen);',
      "",
    ].join("\n");
    const { json } = runLoaderJson(source, [`--globals=${moduleJsPath}`, "--source-type=module"]);
    const stdout = normalizeLineEndings(String(json.files?.[0]?.stdout ?? "")).trim();
    if (stdout !== "seen:settled")
      throw new Error(`--globals JS module should settle its exported promise for the script, got: ${stdout} ${JSON.stringify(json.files?.[0]?.error)}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: a timer callback that throws fails the run...", async () => {
  const tmp = makeTmp();
  try {
    // GocciaRunner exposes no timer globals, but the queue still runs its own
    // users: AbortSignal.timeout's abort dispatches to a listener from a timer.
    // An exception that reaches the event loop is an uncaught error (Node:
    // printed, exit 1, and nothing else runs), as a queued callback's is.
    const file = join(tmp, "timer-throws.js");
    writeFileSync(
      file,
      [
        'AbortSignal.timeout(0).addEventListener("abort", () => { throw new TypeError("from the abort listener"); });',
        'AbortSignal.timeout(0).addEventListener("abort", () => console.log("LATER " + "TIMER RAN"));',
        'console.log("end of script");',
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync([RUNNER, file], { stdout: "pipe", stderr: "pipe" });
    const output = normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString());
    if (proc.exitCode !== 1 || !output.includes("end of script") || !output.includes("TypeError: from the abort listener"))
      throw new Error(`A throwing timer callback should fail the run with exit 1, got ${proc.exitCode}: ${output}`);
    if (!output.includes("timer-throws.js:1:"))
      throw new Error(`A throwing timer callback should be located where it threw, got: ${output}`);
    if (output.includes("LATER TIMER RAN"))
      throw new Error(`The timers behind a throwing one should not run, got: ${output}`);

    const { json } = runLoaderJson('AbortSignal.timeout(0).onabort = () => { throw new RangeError("in json"); };\n');
    if (json.ok !== false || json.error?.type !== "RangeError" || json.error?.message !== "in json")
      throw new Error(`A throwing timer callback should be the JSON envelope's error, got: ${JSON.stringify({ ok: json.ok, error: json.error })}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: an unhandled promise rejection fails the run...", async () => {
  const tmp = makeTmp();
  try {
    // ES2026 §27.2.1.9 HostPromiseRejectionTracker: a promise still rejected
    // with no handler once the run has nothing left to do is reported like an
    // uncaught throw. A handler that arrives before then cancels the report.
    // The runner prints an uncaught error where it prints an uncaught throw.
    const cases: { name: string; source: string; exitCode: number; stdout: string; error: string | null; module?: boolean }[] = [
      {
        name: "left unhandled",
        source: 'Promise.reject(new Error("left unhandled"));\nconsole.log("end of script");\n',
        exitCode: 1,
        stdout: "end of script",
        error: "Error: left unhandled",
      },
      {
        name: "unawaited async throw",
        source: 'const fail = async () => { throw new TypeError("async throw"); };\nfail();\nconsole.log("end of script");\n',
        exitCode: 1,
        stdout: "end of script",
        error: "TypeError: async throw",
      },
      {
        name: "handled from a queued job",
        source: 'const rejected = Promise.reject(new Error("handled later"));\nqueueMicrotask(() => rejected.catch(() => console.log("handled")));\nconsole.log("end of script");\n',
        exitCode: 0,
        stdout: "end of script\nhandled",
        error: null,
      },
      {
        name: "caught around an await",
        source: 'const run = async () => { try { await Promise.reject(new Error("caught")); } catch (error) { console.log("caught " + error.message); } };\nrun();\n',
        exitCode: 0,
        stdout: "caught caught",
        error: null,
      },
      {
        name: "member of a handled Promise.all",
        source: 'Promise.all([Promise.reject(new Error("member")), Promise.resolve(1)]).catch((error) => console.log("all " + error.message));\n',
        exitCode: 0,
        stdout: "all member",
        error: null,
      },
      // A module without top-level await has no evaluation promise to fail
      // on, so the promise its last statement leaves is like any other: a
      // run used to fail with it, handled or not (#1612).
      {
        name: "handled rejection left by a module's last statement",
        source: 'const rejected = Promise.reject(new Error("handled last"));\nrejected.catch(() => console.log("handled"));\nrejected;\n',
        exitCode: 0,
        stdout: "handled",
        error: null,
        module: true,
      },
      {
        name: "older rejection than a module's last statement",
        source: 'Promise.reject(new Error("older"));\nconsole.log("end of module");\nPromise.reject(new Error("last statement"));\n',
        exitCode: 1,
        stdout: "end of module",
        error: "Error: older",
        module: true,
      },
    ];
    for (const testCase of cases) {
      const file = join(tmp, testCase.module ? "script.mjs" : "script.js");
      writeFileSync(file, testCase.source);
      const proc = Bun.spawnSync([RUNNER, file], { stdout: "pipe", stderr: "pipe" });
      const output = normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString());
      const label = `Unhandled rejection (${testCase.name})`;
      if (proc.exitCode !== testCase.exitCode)
        throw new Error(`${label} should exit ${testCase.exitCode}, got ${proc.exitCode}: ${output}`);
      if (!output.includes(testCase.stdout))
        throw new Error(`${label} should print ${JSON.stringify(testCase.stdout)}, got: ${output}`);
      if (testCase.error === null ? /Error:/.test(output) : !output.includes(testCase.error))
        throw new Error(`${label} should ${testCase.error === null ? "report nothing" : `report ${testCase.error}`}, got: ${output}`);
    }

    const { json } = runLoaderJson('Promise.reject(new RangeError("in json"));\n');
    if (json.ok !== false || json.error?.type !== "RangeError" || json.error?.message !== "in json")
      throw new Error(`Unhandled rejection should be the JSON envelope's error, got: ${JSON.stringify({ ok: json.ok, error: json.error })}`);

    // import() settles from the module's evaluation: a module whose top-level
    // await rejects is the importer's to catch, and one still awaiting holds
    // the import back until its exports are initialized.
    writeFileSync(join(tmp, "rejects.mjs"), 'await Promise.reject(new Error("top-level await rejects"));\n');
    writeFileSync(join(tmp, "settles.mjs"), 'await null;\nawait null;\nexport const ready = "ready";\n');
    const importer = join(tmp, "importer.mjs");
    writeFileSync(
      importer,
      [
        'try { await import("./rejects.mjs"); console.log("not caught"); } catch (error) { console.log("caught " + error.message); }',
        'await import("./rejects.mjs").catch((error) => console.log("again " + error.message));',
        'console.log((await import("./settles.mjs")).ready);',
        "",
      ].join("\n"),
    );
    const importProc = Bun.spawnSync([RUNNER, importer, "--source-type=module"], { stdout: "pipe", stderr: "pipe" });
    const importOutput = normalizeLineEndings(importProc.stdout.toString() + importProc.stderr.toString());
    if (importProc.exitCode !== 0 || !importOutput.includes("caught top-level await rejects\nagain top-level await rejects\nready\n"))
      throw new Error(`Dynamic import should settle from the module's evaluation, got exit ${importProc.exitCode}: ${importOutput}`);

    // A file that fails takes what it left rejected with it: the next file on
    // the same thread is not blamed for it.
    const files = join(tmp, "files");
    mkdirSync(files);
    writeFileSync(join(files, "a.js"), 'Promise.reject(new Error("left by a")); throw new Error("a throws");\n');
    writeFileSync(join(files, "b.js"), 'console.log("b is clean");\n');
    const filesProc = Bun.spawnSync([RUNNER, files, "--jobs=1"], { stdout: "pipe", stderr: "pipe" });
    const filesOutput = normalizeLineEndings(filesProc.stdout.toString() + filesProc.stderr.toString());
    if (!filesOutput.includes("Error: a throws") || !filesOutput.includes("b is clean") || filesOutput.includes("Error: left by a"))
      throw new Error(`A failed file's rejection should not reach the next file, got: ${filesOutput}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --global cannot override built-in...", async () => {
  const res = await $`echo '1;' | ${RUNNER} --global console=1 2>&1`.nothrow();
  if (res.exitCode === 0) throw new Error("Overriding built-in should fail");
  if (!res.text().includes("Cannot override built-in global")) throw new Error("Should mention 'Cannot override built-in global'");
});

// -- Coverage -------------------------------------------------------------------

await section("Loader: coverage summary...", async () => {
  const out = await $`echo 'const x = 1 + 2; x;' | ${RUNNER} --coverage 2>&1`.text();
  if (!out.includes("Coverage Summary:")) throw new Error(`Expected "Coverage Summary:", got: ${out}`);
});

await section("Loader: coverage --output=json not corrupted...", async () => {
  const { json } = runLoaderJson("const x = 1 + 2;\nx;\n", ["--coverage"]);
  if (json.ok === undefined) throw new Error(`Coverage --output=json should produce valid JSON with ok field`);
});

await section("Coverage: Loader and TestRunner LCOV and JSON reports...", async () => {
  const tmp = makeTmp();
  try {
    console.log("Loader: coverage LCOV...");
    const lcovPath = join(tmp, "coverage.lcov");
    await $`echo 'const x = 1 + 2; x;' | ${RUNNER} --coverage-format=lcov --coverage-output=${lcovPath}`.quiet();
    if (!existsSync(lcovPath)) throw new Error("LCOV file should exist");
    const lcov = readFileSync(lcovPath, "utf-8");
    if (!lcov.includes("SF:")) throw new Error('LCOV should contain "SF:"');
    if (!lcov.includes("DA:")) throw new Error('LCOV should contain "DA:"');

    console.log("Loader: coverage JSON...");
    const jsonCovPath = join(tmp, "coverage.json");
    await $`echo 'const x = 1 + 2; x;' | ${RUNNER} --coverage-format=json --coverage-output=${jsonCovPath}`.quiet();
    if (!existsSync(jsonCovPath)) throw new Error("JSON coverage file should exist");
    const jsonCov = readFileSync(jsonCovPath, "utf-8");
    if (!jsonCov.includes('"path":')) throw new Error('JSON coverage should contain "path":');

    // Coverage follows Istanbul's definitions (istanbul-lib-instrument's visitor, istanbul-lib-coverage and the
    // lcovonly reporter): docs/testing.md#coverage. Every expectation below follows from them, by hand, for the
    // source it sits beside: a statement counter runs each time execution reaches the statement, a line's count is
    // the most among the statements that start on it, a branch has a counter per path, a function counts calls.
    const coverageFlags = [
      "--compat-var",
      "--compat-function",
      "--compat-traditional-for-loop",
      "--compat-while-loops",
      "--compat-for-in-loop",
      "--compat-label",
      "--compat-non-strict-mode",
    ];
    const runCoverage = async (name: string, lines: string[], args: string[] = coverageFlags) => {
      const sourcePath = join(tmp, `${name}.js`);
      writeFileSync(sourcePath, lines.join("\n") + "\n");
      const lcovPath = join(tmp, `${name}.lcov`);
      const jsonPath = join(tmp, `${name}.json`);
      await $`${RUNNER} ${args} --coverage --coverage-format=lcov --coverage-output=${lcovPath} ${sourcePath}`.quiet();
      await $`${RUNNER} ${args} --coverage --coverage-format=json --coverage-output=${jsonPath} ${sourcePath}`.quiet();
      const lcov = readFileSync(lcovPath, "utf-8");
      const file = coverageEntryFor(jsonPath, sourcePath);
      if (!file) throw new Error(`JSON coverage of ${name} should contain the source file`);
      const ordered = (map: Record<string, any>) =>
        Object.keys(map).sort((a, b) => Number(a) - Number(b)).map((key) => map[key]);
      return { lcov, records: lcov.split(/\r?\n/), file, ordered };
    };
    const expectRecords = (what: string, report: { lcov: string; records: string[] }, expected: string[]) => {
      for (const record of expected) {
        if (!report.records.includes(record)) {
          throw new Error(`${what}: LCOV should contain ${record}, got:\n${report.lcov}`);
        }
      }
    };
    const expectEqual = (what: string, actual: unknown, expected: unknown) => {
      if (JSON.stringify(actual) !== JSON.stringify(expected)) {
        throw new Error(`${what}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`);
      }
    };

    const reportDecls = (report: { file: any; ordered: (map: Record<string, any>) => any[] }) =>
      report.ordered(report.file.fnMap).map((fn: any) => [fn.decl.start.line, fn.decl.start.column, fn.decl.end.line, fn.decl.end.column]);

    console.log("Loader: coverage statements follow Istanbul's statement kinds...");
    // One counter per ExpressionStatement, IfStatement, ForStatement, ForInStatement, ForOfStatement,
    // WhileStatement, DoWhileStatement, SwitchStatement, TryStatement, BreakStatement, ReturnStatement and
    // LabeledStatement, and one per declarator initializer; blocks and declarations are no statements. A loop's
    // own counter runs once per entry, the statements of its body once per iteration. n runs 0, 1, 3, 4 (the for
    // adds i = 0 and 1), 5, 8 (the for-of adds 1 and 2), 58 and 108 (two while iterations), 107, then the
    // switch's default clause sets 2, the try and finally make it 3 and 4, and the labeled block 5.
    {
      const report = await runCoverage("statement-kinds", [
        "let n = 0;",                                           //  1  init
        "n += 1;",                                              //  2  expression
        "if (n) { n += 2; }",                                   //  3  if, expression
        "for (let i = 0; i < 2; i++) { n += i; }",              //  4  for, init, body x2
        "for (const k in { a: 1 }) { n += 1; }",                //  5  for-in, body
        "for (const v of [1, 2]) { n += v; }",                  //  6  for-of, body x2
        "while (n < 100) { n += 50; }",                         //  7  while, body x2
        "do { n -= 1; } while (n > 120);",                      //  8  do-while, body
        "switch (n) { case 0: n = 1; break; default: n = 2; }", //  9  switch, 0, 0, default clause
        "try { n += 1; } catch (e) { n = 0; } finally { n += 1; }", // 10  try, try, catch (0), finally
        "lbl: { n += 1; break lbl; }",                          // 11  labeled, expression, break
        "const run = () => { return n; };",                     // 12  init, return
        "run();",                                               // 13  expression
      ]);
      expectEqual("statement counters", report.ordered(report.file.s), [
        1, 1, 1, 1, 1, 1, 2, 1, 1, 1, 2, 1, 2, 1, 1, 1, 0, 0, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1,
      ]);
      // A line lists the most among the statements starting on it: line 4's body ran twice, line 9's untaken
      // clause does not lower the switch's own count.
      expectRecords("statement kinds", report, [
        "DA:1,1", "DA:2,1", "DA:3,1", "DA:4,2", "DA:5,1", "DA:6,2", "DA:7,2", "DA:8,1", "DA:9,1", "DA:10,1",
        "DA:11,1", "DA:12,1", "DA:13,1", "LF:13", "LH:13",
      ]);
    }

    console.log("Loader: coverage locates labels and accessors past comments, and keeps a static block's strings...");
    // Expectations from nyc 17.1.0 on the same sources. A comment between a label and its statement, or between
    // get/set and the key, does not move where the labeled statement or the accessor's declaration starts; a class
    // static block has no directive prologue, so its strings are statements; a function's decl ends after its
    // identifier in UTF-16 code units; an empty switch's branch has no paths and is pruned, as
    // SourceCoverage.freeze prunes it, with the branches after it keeping their keys.
    {
      const labels = await runCoverage("label-comments", [
        "a: /* c */ for (;;) { break a; }",
        "b: // c",
        "  c: for (;;) { break b; }",
        "const o = {",
        "  get /* x */ g() { return 1; },",
        "  set // y",
        "  s(v) {},",
        "};",
        "function /* n */ named() {}",
      ]);
      expectRecords("label and accessor comments", labels, [
        "FN:5,(anonymous_0)", "FN:6,(anonymous_1)", "FN:9,named", "DA:1,1", "DA:2,1", "DA:3,1", "DA:4,1", "DA:5,0",
        "LF:5", "LH:4",
      ]);
      const blocks = await runCoverage("static-block-strings", [
        "class A {",
        '  static { "s"; }',
        '  static { "t"; this.x = 1; }',
        "}",
        '{ "blk"; }',
        'label: "lab";',
      ]);
      expectRecords("static block strings", blocks, ["DA:2,1", "DA:3,1", "DA:5,1", "DA:6,1", "LF:4", "LH:4"]);
      const unicode = await runCoverage("unicode-names", ["function \u00fc() {}", "function \u{1D4BB}() {}"]);
      expectEqual("non-ASCII function decl", reportDecls(unicode), [[1, 9, 1, 10], [2, 9, 2, 11]]);
      const empty = await runCoverage("empty-switch", ["switch (1) {}", "const a = 1 ? 2 : 3;", "switch (a) {}"]);
      expectRecords("empty switch", empty, ["BRDA:2,1,0,1", "BRDA:2,1,1,0", "BRF:2", "BRH:1"]);
      expectEqual("empty switch branch keys", Object.keys(empty.file.branchMap), ["1"]);
    }

    console.log("Loader: coverage counts a line as the most among the statements starting on it...");
    // `const f = () => 1;` runs one initializer and, on each call, the arrow's concise body (Istanbul turns it into
    // `return 1`), both starting on line 1: the line counts the most, 5. The for-of statement and the call
    // statement `f();` start on line 2 and run 1 and 5 times.
    {
      const report = await runCoverage("line-maximum", [
        "const f = () => 1;",
        "for (const i of [1, 2, 3, 4, 5]) f();",
      ]);
      expectRecords("repeated calls", report, ["DA:1,5", "DA:2,5", "LF:2", "LH:2", "FN:1,(anonymous_0)", "FNDA:5,(anonymous_0)"]);
      expectEqual("repeated calls statements", report.ordered(report.file.s), [1, 5, 1, 5]);
    }

    console.log("Loader: coverage lists a function never called with its statements at 0...");
    // Istanbul instruments the whole file: the lines of a function that never runs are listed, with 0.
    {
      const report = await runCoverage("uncalled", [
        "const never = () => {",
        "  return 1;",
        "};",
      ]);
      expectRecords("uncalled function", report, ["DA:1,1", "DA:2,0", "LF:2", "LH:1", "FN:1,(anonymous_0)", "FNDA:0,(anonymous_0)", "FNF:1", "FNH:0"]);
      if (report.records.some((r) => r.startsWith("DA:3,"))) {
        throw new Error(`A line no statement starts on (the closing brace) is not listed, got:\n${report.lcov}`);
      }
    }

    console.log("Loader: coverage of an if without else counts the empty alternate...");
    // An if is a branch of two paths, the consequent and the alternate, which Istanbul counts without an else:
    // x is 0, so the consequent ran 0 times and the (empty) alternate once. The branch is located at the if
    // statement; the second path has no location.
    {
      const report = await runCoverage("if-without-else", [
        "let x = 0;",
        "if (x) { x = 1; }",
      ]);
      expectRecords("if without else", report, ["BRDA:2,0,0,0", "BRDA:2,0,1,1", "BRF:2", "BRH:1", "DA:1,1", "DA:2,1"]);
      const branch = report.file.branchMap["0"];
      expectEqual("if branch", [branch.type, branch.locations.length, branch.line], ["if", 2, 2]);
      expectEqual("if branch counts", report.file.b["0"], [0, 1]);
      expectEqual("if consequent path is the whole statement", branch.locations[0], branch.loc);
      expectEqual("the missing else has no location", branch.locations[1], { start: {}, end: {} });
    }

    console.log("Loader: coverage of a logical chain has a path per leaf...");
    // findLeaves flattens nested logical expressions whatever their operator: a && b || c has the leaves a, b and
    // c. pick(0, 1, 2) evaluates a, then c; pick(1, 0, 3) evaluates a, b, c; pick(1, 1, 4) evaluates a, b and
    // stops (b is truthy, so the || is decided): a ran 3 times, b 2, c 2.
    {
      const report = await runCoverage("logical-chain", [
        "const pick = (a, b, c) => a && b || c;",
        "pick(0, 1, 2); pick(1, 0, 3); pick(1, 1, 4);",
      ]);
      expectRecords("logical chain", report, ["BRDA:1,0,0,3", "BRDA:1,0,1,2", "BRDA:1,0,2,2", "BRF:3", "BRH:3"]);
      const branch = report.file.branchMap["0"];
      expectEqual("binary-expr type", [branch.type, branch.locations.length], ["binary-expr", 3]);
      // each leaf is located at its own operand: columns of a, b and c in the source
      expectEqual("leaf columns", branch.locations.map((l: any) => l.start.column), [26, 31, 36]);
    }

    console.log("Loader: coverage of a switch counts a path per case clause, fall-through included...");
    // The counter is the clause's first statement, so a fall-through into it counts: sw(1) enters clause 0 and
    // falls into clause 1; sw(2) twice enters clause 1; sw(9) enters default: [1, 1 + 2, 1].
    {
      const report = await runCoverage("switch-fallthrough", [
        "const out = [];",
        "const sw = (v) => {",
        "  switch (v) {",
        "    case 1:",
        "      out.push('one');",
        "    case 2:",
        "      out.push('two'); break;",
        "    default:",
        "      out.push('d');",
        "  }",
        "};",
        "sw(1); sw(2); sw(2); sw(9);",
      ]);
      expectRecords("switch", report, ["BRDA:3,0,0,1", "BRDA:3,0,1,3", "BRDA:3,0,2,1", "BRF:3", "BRH:3"]);
      expectEqual("switch type", report.file.branchMap["0"].type, "switch");
    }

    console.log("Loader: coverage of default parameters, destructuring defaults and conditional expressions...");
    // A default-arg branch has one path, counted when the default is evaluated: dp(1) and dp(2) evaluate b's
    // default, dp(1, 5) does not (2); the pattern default p = 1 runs, q = 2 does not (q is given). A cond-expr
    // branch has two paths: cond(1) twice, cond(0) once. The one-line for runs its body on line 6 four times.
    {
      const report = await runCoverage("defaults-and-conditionals", [
        "const dp = (a, b = a + 1) => b;",
        "dp(1); dp(1, 5); dp(2);",
        "const { p = 1, q = 2 } = { q: 3 };",
        "const cond = (x) => x ? 'y' : 'n';",
        "cond(1); cond(0); cond(1);",
        "for (let i = 0; i < 4; i++) { i += 0; }",
      ]);
      expectRecords("defaults and conditionals", report, [
        "BRDA:1,0,0,2", "BRDA:3,1,0,1", "BRDA:3,2,0,0", "BRDA:4,3,0,2", "BRDA:4,3,1,1", "BRF:5", "BRH:4", "DA:6,4",
      ]);
      expectEqual("branch types", Object.keys(report.file.branchMap).map((k) => report.file.branchMap[k].type), [
        "default-arg", "default-arg", "default-arg", "cond-expr",
      ]);
    }

    console.log("Loader: coverage names functions as Istanbul does...");
    // Only a function declaration or expression with an identifier of its own has a name; every other function
    // (an arrow, a method, a getter, a setter, a constructor) is (anonymous_<index>) with its index in the file's
    // function list, in source order. FN: lists the line of the declaration (the identifier's, else the node's
    // start); FNF and FNH come before the FNDA records.
    {
      const report = await runCoverage("function-names", [
        "function declared() { return 1; }",
        "const viaVar = function () { return 2; };",
        "const named = function inner() { return 3; };",
        "const arrow = () => 4;",
        "const obj = { m() { return 5; }, get g() { return 6; }, set g(v) {} };",
        "class C { constructor() {} static s() {} }",
        "declared(); named(); new C();",
      ]);
      const records = report.records.filter((r) => /^FN/.test(r));
      expectEqual("function records", records, [
        "FN:1,declared", "FN:2,(anonymous_1)", "FN:3,inner", "FN:4,(anonymous_3)", "FN:5,(anonymous_4)",
        "FN:5,(anonymous_5)", "FN:5,(anonymous_6)", "FN:6,(anonymous_7)", "FN:6,(anonymous_8)",
        "FNF:9", "FNH:3",
        "FNDA:1,declared", "FNDA:0,(anonymous_1)", "FNDA:1,inner", "FNDA:0,(anonymous_3)", "FNDA:0,(anonymous_4)",
        "FNDA:0,(anonymous_5)", "FNDA:0,(anonymous_6)", "FNDA:1,(anonymous_7)", "FNDA:0,(anonymous_8)",
      ]);
      const fn = report.file.fnMap["0"];
      expectEqual("fnMap entry", [fn.name, fn.decl.start.line, fn.decl.start.column, fn.decl.end.column, fn.line], ["declared", 1, 9, 17, 1]);
      expectEqual("anonymous fnMap decl is the node's first character", report.file.fnMap["3"].decl, {
        start: { line: 4, column: 14 },
        end: { line: 4, column: 15 },
      });
    }

    console.log("Loader: coverage counts a class field's value each time the initializer runs...");
    // A class property's value is a statement located at the value: the instance field's runs on each
    // construction (3), the static field's once; a directive ('use strict' at the top of a body) is no statement,
    // and a debugger statement is.
    {
      const report = await runCoverage("class-fields", [
        "class P {",
        "  a = 1;",
        "  static b = 2;",
        "}",
        "new P(); new P(); new P();",
        "debugger;",
      ]);
      expectRecords("class fields", report, ["DA:2,3", "DA:3,1", "DA:5,1", "DA:6,1", "LF:4", "LH:4"]);
      const directive = await runCoverage("directive", ["'use strict';", "debugger;"]);
      expectRecords("directive", directive, ["DA:2,1", "LF:1", "LH:1"]);
    }

    console.log("Loader: coverage keeps every path of branches the compiler could decide...");
    // verbose is a constant false and missing a constant null, so the compiler could settle each of these. A
    // counter stays on each path the code runs and every path stays registered: a path never run has 0.
    // pick(1) runs line 4's alternate; evaluates the left leaf of line 5's && and the right leaf of the ||
    // (line 6) and ?? (line 7); runs the alternate of line 8's conditional and of line 9's if (whose test, a
    // logical chain, is its own branch, evaluating only its left leaf); evaluates both leaves of line 10's ||
    // (false is not short-circuited: verbose is false); and takes line 11's consequent.
    {
      const report = await runCoverage("constant-branches", [
        "const pick = (value) => {",
        "  const verbose = false;",
        "  const missing = null;",
        '  const label = verbose ? "long" : "short";',
        "  const shown = verbose && value;",
        "  const fallback = verbose || value;",
        '  const chosen = missing ?? "none";',
        "  const size = (verbose ? 1 : 2) + 1;",
        "  if (verbose && value) { return label; }",
        "  const negated = !(verbose || false);",
        '  const literal = true ? "yes" : "no";',
        "  return [label, shown, fallback, chosen, size, negated, literal].join();",
        "};",
        "console.log(pick(1));",
      ]);
      expectEqual("constant branches", report.ordered(report.file.b), [
        [0, 1], [1, 0], [1, 1], [1, 1], [0, 1], [0, 1], [1, 0], [1, 1], [1, 0],
      ]);
      expectRecords("constant branches", report, ["BRDA:4,0,0,0", "BRDA:4,0,1,1", "BRDA:9,5,1,1", "BRDA:9,6,1,0", "BRF:18", "BRH:12"]);
      // with strict types `flag && true` can read as `flag`: both leaves are still counted
      const strict = await runCoverage("strict-type-branches", [
        "const check = (value) => {",
        "  const flag = value > 0;",
        "  const both = flag && true;",
        "  const either = flag || false;",
        "  return [both, either].join();",
        "};",
        "console.log(check(1));",
      ], [...coverageFlags, "--strict-types"]);
      expectEqual("strict-type branches", strict.ordered(strict.file.b), [[1, 1], [1, 0]]);
    }

    console.log("Loader: coverage of with statements, using declarations and exported declarations...");
    {
      const withReport = await runCoverage("with-statement", [
        "var o = { a: 1 };",
        "with (o) { a; }",
      ]);
      // var init, with, the expression statement in its block
      expectEqual("with statements", withReport.ordered(withReport.file.s), [1, 1, 1]);
      const moduleReport = await runCoverage("module-declarations", [
        "export const a = 1, b = () => 2;",
        "export function ef() { return 3; }",
        "export default function () { return 4; }",
        "{ using r = null; }",
      ]);
      // the initializers of a and b, then b's body, ef's and the default function's returns (never called), the
      // using declarator's initializer
      expectEqual("module statements", moduleReport.ordered(moduleReport.file.s), [1, 1, 0, 0, 0, 1]);
      expectRecords("module functions", moduleReport, ["FN:1,(anonymous_0)", "FN:2,ef", "FN:3,(anonymous_2)", "FNF:3", "FNH:0"]);
    }

    console.log("Loader: coverage JSON is Istanbul's coverage map...");
    // Per file: path, statementMap, fnMap (name, decl, loc, line), branchMap (type, loc, locations, line), s, f
    // and b, keyed "0", "1", ...; locations are Babel's (line 1-based, column 0-based, end exclusive).
    {
      const report = await runCoverage("istanbul-json", [
        "const g = (a) => a ? 1 : 2;",
        "g(1);",
      ]);
      expectEqual("file keys", Object.keys(report.file), ["path", "statementMap", "fnMap", "branchMap", "s", "f", "b"]);
      expectEqual("statementMap", report.file.statementMap, {
        "0": { start: { line: 1, column: 10 }, end: { line: 1, column: 26 } },
        "1": { start: { line: 1, column: 17 }, end: { line: 1, column: 26 } },
        "2": { start: { line: 2, column: 0 }, end: { line: 2, column: 5 } },
      });
      expectEqual("s", report.file.s, { "0": 1, "1": 1, "2": 1 });
      expectEqual("fnMap", report.file.fnMap, {
        "0": {
          name: "(anonymous_0)",
          decl: { start: { line: 1, column: 10 }, end: { line: 1, column: 11 } },
          loc: { start: { line: 1, column: 17 }, end: { line: 1, column: 26 } },
          line: 1,
        },
      });
      expectEqual("f", report.file.f, { "0": 1 });
      expectEqual("branchMap", report.file.branchMap, {
        "0": {
          loc: { start: { line: 1, column: 17 }, end: { line: 1, column: 26 } },
          type: "cond-expr",
          locations: [
            { start: { line: 1, column: 21 }, end: { line: 1, column: 22 } },
            { start: { line: 1, column: 25 }, end: { line: 1, column: 26 } },
          ],
          line: 1,
        },
      });
      expectEqual("b", report.file.b, { "0": [1, 0] });
    }

    console.log("Loader: coverage lcov records come in lcovonly's order...");
    {
      const report = await runCoverage("lcov-order", [
        "const g = (a) => a ? 1 : 2;",
        "g(1);",
      ]);
      const kinds = report.records.map((r) => r.split(":")[0]);
      const firstOf = (kind: string) => kinds.indexOf(kind);
      const order = ["TN", "SF", "FN", "FNF", "FNH", "FNDA", "DA", "LF", "LH", "BRDA", "BRF", "BRH", "end_of_record"];
      for (let i = 1; i < order.length; i++) {
        if (!(firstOf(order[i]) > firstOf(order[i - 1]))) {
          throw new Error(`lcov record ${order[i]} should follow ${order[i - 1]}, got:\n${report.lcov}`);
        }
      }
      // a path never taken prints its count, 0, not a dash
      expectRecords("lcov order", report, ["BRDA:1,0,0,1", "BRDA:1,0,1,0"]);
    }

    console.log("TestRunner: parallel function coverage merges workers...");
    const workerOnePath = join(tmp, "function-worker-one.js");
    const workerTwoPath = join(tmp, "function-worker-two.js");
    writeFileSync(workerOnePath, 'test("worker one", () => { const workerOne = () => 1; expect(workerOne()).toBe(1); });\n');
    writeFileSync(workerTwoPath, 'test("worker two", () => { const workerTwo = () => 2; expect(workerTwo()).toBe(2); });\n');
    const workerLcovPath = join(tmp, "function-workers.lcov");
    await $`${TESTRUNNER} ${workerOnePath} ${workerTwoPath} --jobs=2 --no-progress --coverage --coverage-format=lcov --coverage-output=${workerLcovPath}`.quiet();
    const workerLcov = readFileSync(workerLcovPath, "utf-8");
    // Each file holds two functions, the test's arrow and the arrow inside it, and each runs once; a merge that
    // lost a worker would lose its file's record.
    const workerRecords = workerLcov.split("end_of_record").filter((record) => record.includes("SF:"));
    if (workerRecords.length !== 2 || !workerRecords.every((record) => /^FNF:2$/m.test(record) && /^FNH:2$/m.test(record))) {
      throw new Error(`Parallel LCOV should merge function hits from both workers, got:\n${workerLcov}`);
    }

    console.log("Loader: coverage order-independent flags...");
    const orderPath = join(tmp, "order.lcov");
    await $`echo 'const x = 1 + 2; x;' | ${RUNNER} --coverage-output=${orderPath} --coverage-format=lcov`.quiet();
    if (!existsSync(orderPath)) throw new Error("Order-independent LCOV should exist");
    if (!readFileSync(orderPath, "utf-8").includes("SF:")) throw new Error("Order-independent LCOV should contain SF:");

    console.log("Loader: coverage line records...");
    const lineLcovPath = join(tmp, "line-coverage.lcov");
    await $`echo 'const x = 1 + 2; x;' | ${RUNNER} --coverage-format=lcov --coverage-output=${lineLcovPath}`.quiet();
    if (!existsSync(lineLcovPath)) throw new Error("Line LCOV should exist");
    if (!readFileSync(lineLcovPath, "utf-8").includes("DA:")) throw new Error("Line LCOV should contain DA:");

    console.log("Loader: coverage reports imported modules...");
    const implyDir = join(tmp, "coverage-imply");
    mkdirSync(implyDir, { recursive: true });
    const implyHelperPath = join(implyDir, "helper.js");
    const implyEntryPath = join(implyDir, "entry.js");
    writeFileSync(
      implyHelperPath,
      [
        "export const classify = (n) => {",
        "  if (n > 10) {",
        "    return 'big';",
        "  }",
        "  return 'small';",
        "};",
        "",
        "export const unused = (n) => n - 1;",
        "",
      ].join("\n"),
    );
    writeFileSync(
      implyEntryPath,
      [
        "import { classify } from './helper.js';",
        "",
        "const labels = [1, 42].map((v) => classify(v));",
        "globalThis.__labels = labels.join(',');",
        "",
      ].join("\n"),
    );
    {
      const implyJsonPath = join(implyDir, "coverage.json");
      await $`${RUNNER} --coverage --coverage-format=json --coverage-output=${implyJsonPath} ${implyEntryPath}`.quiet();
      const report = readCoverageByBasename(implyJsonPath);
      const helper = report["helper.js"];
      if (!helper) {
        throw new Error("Coverage should report the imported module helper.js");
      }
      // classify and unused are arrows bound by a declarator: anonymous for Istanbul, in source order; classify ran
      // twice, unused never.
      const helperFunctionNames = Object.values(helper.fnMap)
        .map((fn: any) => fn.name)
        .sort();
      if (helperFunctionNames.join(",") !== "(anonymous_0),(anonymous_1)" || helper.f["0"] !== 2 || helper.f["1"] !== 0) {
        throw new Error(
          `Coverage should report imported-module functions, got ${helperFunctionNames.join(", ")} ${JSON.stringify(helper.f)}`,
        );
      }
      if (Object.keys(helper.branchMap).length === 0) {
        throw new Error("Coverage should report imported-module branches");
      }
      if (!report["entry.js"]) {
        throw new Error("Coverage should still report the entry file");
      }
    }

    console.log("TestRunner: coverage merges an entry file that is also an import...");
    {
      // shared.test.js is BOTH an entry file named on the command line and an
      // import of main.test.js. The entry role used to be keyed by the spelling
      // as typed while the import role was keyed by its resolved absolute path,
      // so the file produced two report records whose hits were never merged.
      // Canonicalizing both roles to one key collapses them into one record.
      const dualDir = join(tmp, "coverage-dual-role");
      mkdirSync(dualDir, { recursive: true });
      writeFileSync(
        join(dualDir, "shared.test.js"),
        [
          "export const bump = (n) => n + 1;",
          "",
          "test('shared bump', () => {",
          "  expect(bump(1)).toBe(2);",
          "});",
          "",
        ].join("\n"),
      );
      writeFileSync(
        join(dualDir, "main.test.js"),
        [
          "import { bump } from './shared.test.js';",
          "",
          "test('main bump', () => {",
          "  expect(bump(5)).toBe(6);",
          "});",
          "",
        ].join("\n"),
      );

      // The command line must use relative spellings: the mismatch only shows
      // up when the typed path differs from the absolute path that import
      // resolution produces. Binary paths are repo-relative, so resolve them
      // before running with a different working directory.
      const runner = resolve(TESTRUNNER);
      const runDual = async (name: string, files: string[]) => {
        const outPath = join(dualDir, name);
        await $`${runner} ${files} --coverage --coverage-format=json --coverage-output=${name} --no-progress --silent`
          .cwd(dualDir)
          .quiet();
        return JSON.parse(readFileSync(outPath, "utf-8")) as Record<string, any>;
      };

      const sharedRecords = (report: Record<string, any>) =>
        Object.keys(report).filter((key) => key.endsWith("shared.test.js"));

      // Each role in isolation, then both together.
      const entryOnly = await runDual("entry-only.json", ["./shared.test.js"]);
      const importOnly = await runDual("import-only.json", ["./main.test.js"]);
      const bothRoles = await runDual("both-roles.json", ["./shared.test.js", "./main.test.js"]);

      const bothKeys = sharedRecords(bothRoles);
      if (bothKeys.length !== 1) {
        throw new Error(
          `A file that is both entry and import should get exactly one coverage record, got ${bothKeys.length}: ${bothKeys.join(", ")}`,
        );
      }

      // Hits must be merged, not one role's counts overwriting the other's.
      const entryHits = entryOnly[sharedRecords(entryOnly)[0]].s;
      const importHits = importOnly[sharedRecords(importOnly)[0]].s;
      const mergedHits = bothRoles[bothKeys[0]].s;
      for (const statement of Object.keys(mergedHits)) {
        const expected = (entryHits[statement] ?? 0) + (importHits[statement] ?? 0);
        if (mergedHits[statement] !== expected) {
          throw new Error(
            `Dual-role statement ${statement} should carry the summed hits of both roles: expected ${expected}, got ${mergedHits[statement]}`,
          );
        }
      }

      // The same physical file named two different ways must land on one key.
      // Coverage keys are the host's canonical paths, the same paths module
      // identity uses, so on macOS the system temp directory's /var ->
      // /private/var symlink and on Windows a short 8.3 name resolve too.
      const realDualDir = realpathSync(dualDir);
      const absoluteSpelling = await runDual("absolute-spelling.json", [
        join(realDualDir, "shared.test.js"),
        join(realDualDir, "main.test.js"),
      ]);
      if (JSON.stringify(Object.keys(absoluteSpelling).sort()) !== JSON.stringify(Object.keys(bothRoles).sort())) {
        throw new Error(
          `Absolute and relative command-line spellings should produce identical report keys: ${Object.keys(absoluteSpelling).sort().join(", ")} vs ${Object.keys(bothRoles).sort().join(", ")}`,
        );
      }

      // An entry named through a symlinked directory is the same file its
      // import reaches through the real one, so it still gets one record
      // with both roles' hits. Hosts that cannot create the link skip this.
      const linkedDualDir = join(tmp, "coverage-dual-role-link");
      let linked = false;
      try {
        symlinkSync(realDualDir, linkedDualDir, "dir");
        linked = true;
      } catch {
        console.log("  (skipped the symlinked spelling: this host cannot create the link)");
      }
      if (linked) {
        const linkedSpelling = await runDual("linked-spelling.json", [
          join(linkedDualDir, "shared.test.js"),
          join(linkedDualDir, "main.test.js"),
        ]);
        const linkedKeys = sharedRecords(linkedSpelling);
        if (linkedKeys.length !== 1) {
          throw new Error(
            `An entry named through a symlink and imported through the real path should get one coverage record, got ${linkedKeys.length}: ${linkedKeys.join(", ")}`,
          );
        }
        const linkedHits = linkedSpelling[linkedKeys[0]].s;
        for (const statement of Object.keys(mergedHits)) {
          if (linkedHits[statement] !== mergedHits[statement]) {
            throw new Error(
              `The symlinked spelling should merge both roles' hits like the plain one: statement ${statement} expected ${mergedHits[statement]}, got ${linkedHits[statement]}`,
            );
          }
        }
      }

      // Separators are '/' in every emitted path on every platform: genhtml and
      // Codecov both mishandle the backslashes Windows path resolution yields.
      const dualLcovPath = join(dualDir, "dual.lcov");
      await $`${runner} ./shared.test.js ./main.test.js --coverage --coverage-format=lcov --coverage-output=dual.lcov --no-progress --silent`
        .cwd(dualDir)
        .quiet();
      const sfRecords = readFileSync(dualLcovPath, "utf-8")
        .split("\n")
        .filter((line) => line.startsWith("SF:"));
      if (sfRecords.length === 0) throw new Error("Dual-role LCOV should contain SF: records");
      for (const record of sfRecords) {
        if (record.includes("\\")) {
          throw new Error(`LCOV SF: paths must use '/' separators, got ${record}`);
        }
      }
      for (const key of Object.keys(bothRoles)) {
        if (key.includes("\\")) {
          throw new Error(`JSON coverage keys must use '/' separators, got ${key}`);
        }
        if (bothRoles[key].path.includes("\\")) {
          throw new Error(`JSON coverage "path" must use '/' separators, got ${bothRoles[key].path}`);
        }
      }
    }

    console.log("TestRunner: coverage hit counts are identical across --jobs...");
    const jobsDir = join(tmp, "coverage-jobs");
    mkdirSync(jobsDir, { recursive: true });
    writeFileSync(
      join(jobsDir, "shared.js"),
      [
        "export const step = (n) => {",
        "  const doubled = n * 2;",
        "  return doubled > 4 ? 'high' : 'low';",
        "};",
        "",
      ].join("\n"),
    );
    // Asymmetric arm usage: a merge that records one hit per covered entry
    // instead of summing counts collapses these totals.
    writeFileSync(
      join(jobsDir, "a.test.js"),
      [
        "import { step } from './shared.js';",
        'test("a", () => {',
        "  expect(step(1)).toBe('low');",
        "  expect(step(2)).toBe('low');",
        "  expect(step(5)).toBe('high');",
        "});",
        "",
      ].join("\n"),
    );
    writeFileSync(
      join(jobsDir, "b.test.js"),
      [
        "import { step } from './shared.js';",
        'test("b", () => {',
        "  expect(step(2)).toBe('low');",
        "  expect(step(9)).toBe('high');",
        "});",
        "",
      ].join("\n"),
    );
    const jobsCounts: Record<string, string> = {};
    for (const jobs of ["1", "2", "4"]) {
      const jobsJsonPath = join(jobsDir, `coverage-jobs-${jobs}.json`);
      await $`${TESTRUNNER} ${join(jobsDir, "a.test.js")} ${join(jobsDir, "b.test.js")} --jobs=${jobs} --no-progress --coverage --coverage-format=json --coverage-output=${jobsJsonPath}`.quiet();
      const shared = readCoverageByBasename(jobsJsonPath)["shared.js"];
      if (!shared) throw new Error(`--jobs=${jobs} coverage should report the shared module`);
      jobsCounts[jobs] = JSON.stringify({ s: shared.s, b: shared.b, f: shared.f });
    }
    // A statement executed 5 times must report 5, not "2 workers touched it": the arrow's body is the
    // declarator `const doubled = n * 2` (statement 1) and the return (statement 2), run by the 5 calls.
    if (JSON.parse(jobsCounts["1"]).s["1"] !== 5 || JSON.parse(jobsCounts["1"]).s["2"] !== 5) {
      throw new Error(`--jobs=1 should count the shared statements 5 times, got ${jobsCounts["1"]}`);
    }
    for (const jobs of ["2", "4"]) {
      if (jobsCounts[jobs] !== jobsCounts["1"]) {
        throw new Error(
          `--jobs=${jobs} coverage counts should equal --jobs=1: ${jobsCounts[jobs]} vs ${jobsCounts["1"]}`,
        );
      }
    }

    console.log("Loader: coverage hit counts are identical across --jobs...");
    // The loader runs its own worker pools. Without EnableCoverage plus a merge
    // back into the main tracker, worker hits are silently dropped and the
    // shared module reports only what the main thread executed. The
    // --coverage-output-only run additionally pins that the flag implies
    // --coverage, since the pool reads Enabled to decide whether to merge.
    const loaderJobsDir = join(tmp, "loader-coverage-jobs");
    mkdirSync(loaderJobsDir, { recursive: true });
    writeFileSync(
      join(loaderJobsDir, "shared.js"),
      [
        "export const step = (n) => {",
        "  const doubled = n * 2;",
        "  return doubled > 4 ? 'high' : 'low';",
        "};",
        "",
      ].join("\n"),
    );
    writeFileSync(
      join(loaderJobsDir, "a.js"),
      [
        "import { step } from './shared.js';",
        "console.log(step(1), step(2), step(5));",
        "",
      ].join("\n"),
    );
    writeFileSync(
      join(loaderJobsDir, "b.js"),
      [
        "import { step } from './shared.js';",
        "console.log(step(2), step(9));",
        "",
      ].join("\n"),
    );
    const loaderEntries = [join(loaderJobsDir, "a.js"), join(loaderJobsDir, "b.js")];
    // Both loader worker-pool paths (the plain run and the --output=json run),
    // plus an "implied" run that omits --coverage on purpose.
    for (const label of ["plain", "json", "implied"]) {
      const counts: Record<string, string> = {};
      for (const jobs of ["1", "2", "4"]) {
        const outPath = join(loaderJobsDir, `coverage-${label}-${jobs}.json`);
        const args = [
          resolve(RUNNER),
          ...loaderEntries,
          `--jobs=${jobs}`,
          ...(label === "implied" ? [] : ["--coverage"]),
          ...(label === "json" ? ["--output=json"] : []),
          "--coverage-format=json",
          `--coverage-output=${outPath}`,
        ];
        const proc = Bun.spawnSync(args, { stdout: "pipe", stderr: "pipe" });
        if (proc.exitCode !== 0)
          throw new Error(`Loader coverage (${label}, jobs=${jobs}) exited ${proc.exitCode}: ${proc.stderr.toString()}`);
        const report = readCoverageByBasename(outPath);
        if (Object.keys(report).some((f) => f.startsWith("<")))
          throw new Error(`Loader coverage (${label}, jobs=${jobs}) leaked an internal source: ${Object.keys(report).join(", ")}`);
        const shared = report["shared.js"];
        if (!shared)
          throw new Error(`Loader coverage (${label}, jobs=${jobs}) should report the shared module`);
        counts[jobs] = JSON.stringify({ s: shared.s, b: shared.b, f: shared.f });
      }
      // The shared arrow runs 5 times in total across the two entry files.
      if (JSON.parse(counts["1"]).f["0"] !== 5)
        throw new Error(`Loader coverage (${label}) --jobs=1 should count 5 function hits, got ${counts["1"]}`);
      for (const jobs of ["2", "4"])
        if (counts[jobs] !== counts["1"])
          throw new Error(
            `Loader coverage (${label}) --jobs=${jobs} should equal --jobs=1: ${counts[jobs]} vs ${counts["1"]}`,
          );
    }

    console.log("Loader: branch coverage via TestRunner...");
    const branchLcovPath = join(tmp, "branch.lcov");
    await $`${TESTRUNNER} --coverage --coverage-format=lcov --coverage-output=${branchLcovPath} --no-progress tests/language/statements/if/if-else-statements.js`.quiet();
    const branchLcov = readFileSync(branchLcovPath, "utf-8");
    if (!branchLcov.includes("BRDA:")) throw new Error('Branch LCOV should contain "BRDA:"');
    if (!branchLcov.includes("BRF:")) throw new Error('Branch LCOV should contain "BRF:"');
    if (!branchLcov.includes("BRH:")) throw new Error('Branch LCOV should contain "BRH:"');

    const branchJsonPath = join(tmp, "branch.json");
    await $`${TESTRUNNER} --coverage --coverage-format=json --coverage-output=${branchJsonPath} --no-progress tests/language/statements/if/if-else-statements.js`.quiet();
    const branchJson = readFileSync(branchJsonPath, "utf-8");
    if (!branchJson.includes('"branchMap":')) throw new Error('Branch JSON should contain "branchMap":');
    if (!branchJson.includes('"b":')) throw new Error('Branch JSON should contain "b":');

    console.log("TestRunner: parallel coverage excludes internal warm-up sources...");
    const parallelFirst = join(tmp, "parallel-coverage-a.js");
    const parallelSecond = join(tmp, "parallel-coverage-b.js");
    writeFileSync(parallelFirst, 'test("a", () => { expect(1).toBe(1); });\n');
    writeFileSync(parallelSecond, 'test("b", () => { expect(2).toBe(2); });\n');
    const parallelJsonPath = join(tmp, "parallel.json");
    const proc = Bun.spawnSync(
      [
        resolve(TESTRUNNER),
        parallelFirst,
        parallelSecond,
        "--no-progress",
        "--no-results",
        "--jobs=2",
        "--coverage",
        "--coverage-format=json",
        `--coverage-output=${parallelJsonPath}`,
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Parallel coverage exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const parallelCoverage = JSON.parse(readFileSync(parallelJsonPath, "utf-8"));
    if (Object.hasOwn(parallelCoverage, "<thread-init>"))
      throw new Error("Parallel coverage should exclude internal <thread-init> source");
    // Raw keys above (the internal-source check needs the literal
    // "<thread-init>"); user sources by basename, since a report key is
    // canonical and a native path is not.
    const parallelByBasename = readCoverageByBasename(parallelJsonPath);
    for (const file of [parallelFirst, parallelSecond]) {
      const basename = file.split(/[\\/]/).pop() as string;
      if (!Object.hasOwn(parallelByBasename, basename))
        throw new Error(`Parallel coverage should retain user source ${file}`);
    }

    console.log("Loader: JSX coverage source-map translation...");
    const jsxPath = join(tmp, "coverage-test.jsx");
    writeFileSync(
      jsxPath,
      [
        "const createElement = (t, p, ...c) => ({ t, p, c });",
        "const Greet = (props) => {",
        '  const msg = props.name ? props.name : "world";',
        "  return <div>{msg}</div>;",
        "};",
        'Greet({ name: "hi" });',
        "Greet({});",
        "",
      ].join("\n"),
    );

    const jsxLcovPath = join(tmp, "jsx-coverage.lcov");
    await $`${RUNNER} --coverage --coverage-format=lcov --coverage-output=${jsxLcovPath} ${jsxPath}`.quiet();
    const jsxLcov = readFileSync(jsxLcovPath, "utf-8");
    if (!jsxLcov.includes("BRDA:3,")) throw new Error("JSX LCOV should have branch on line 3");
    if (!jsxLcov.includes("FN:2,(anonymous_1)")) throw new Error("JSX LCOV should map the Greet arrow to original line 2");

    const jsxJsonPath = join(tmp, "jsx-coverage.json");
    await $`${RUNNER} --coverage --coverage-format=json --coverage-output=${jsxJsonPath} ${jsxPath}`.quiet();
    if (!readFileSync(jsxJsonPath, "utf-8").includes('"line":3')) throw new Error('JSX JSON should have "line":3');
  } finally {
    clean(tmp);
  }
});

// ============================================================================
// GocciaTestRunner
// ============================================================================

await section("TestRunner: human-readable summaries...", () => verifyTestSummary());

await section("TestRunner: Vitest-compatible snapshot lifecycle...", async () => {
  const tmp = makeTmp();
  const localEnv = { ...process.env };
  // Keep this list aligned with GocciaTestRunner.IsContinuousIntegration.
  for (const name of [
    "CI",
    "CONTINUOUS_INTEGRATION",
    "APPVEYOR",
    "AWS_APP_ID",
    "SYSTEM_TEAMFOUNDATIONCOLLECTIONURI",
    "INPUT_AZURE_STATIC_WEB_APPS_API_TOKEN",
    "AC_APPCIRCLE",
    "bamboo_planKey",
    "BITBUCKET_COMMIT",
    "BITRISE_IO",
    "BUDDY_WORKSPACE_ID",
    "BUILDKITE",
    "CIRCLECI",
    "CIRRUS_CI",
    "CF_PAGES",
    "WORKERS_CI",
    "K_SERVICE",
    "CLOUD_RUN_JOB",
    "CODEBUILD_BUILD_ARN",
    "CF_BUILD_ID",
    "DRONE",
    "DRONE_BUILD_EVENT",
    "DSARI",
    "GITHUB_ACTIONS",
    "GITLAB_CI",
    "CI_MERGE_REQUEST_ID",
    "GO_PIPELINE_LABEL",
    "LAYERCI",
    "JENKINS_URL",
    "HUDSON_URL",
    "MAGNUM",
    "NETLIFY",
    "NEVERCODE",
    "RENDER",
    "SAILCI",
    "SEMAPHORE",
    "SCREWDRIVER",
    "SHIPPABLE",
    "TDDIUM",
    "STRIDER",
    "TEAMCITY_VERSION",
    "TRAVIS",
    "NOW_BUILDER",
    "APPCENTER_BUILD_ID",
    "STACKBLITZ",
    "STORMKIT",
    "CLEAVR",
    "ZEABUR",
    "CODESPHERE_APP_ID",
    "RAILWAY_PROJECT_ID",
    "RAILWAY_SERVICE_ID",
    "DENO_DEPLOY",
    "DENO_DEPLOYMENT_ID",
    "FIREBASE_APP_HOSTING",
  ]) {
    delete localEnv[name];
  }
  const ciEnv = { ...localEnv, CI: "1" };
  const stringCiEnv = { ...localEnv, CI: "false" };
  const teamCityEnv = { ...localEnv, TEAMCITY_VERSION: "2025.1" };
  const run = (args: string[], env = localEnv, cwd?: string) => Bun.spawnSync(
    [resolve(TESTRUNNER), ...args, "--no-progress", "--no-results", "--silent"],
    { stdout: "pipe", stderr: "pipe", env, cwd },
  );

  try {
    const external = join(tmp, "external.test.js");
    const snapshot = join(tmp, "__snapshots__", "external.test.js.snap");
    const externalSource = [
      'describe("snapshot parity", () => {',
      '  test("external values", () => {',
      '    expect({ z: 1, a: [true, "x"] }).toMatchSnapshot("object");',
      '  });',
      '  test("property shape", () => {',
      '    const key = Symbol("key");',
      '    expect({ id: 42, name: "Ada", [key]: 1 }).toMatchSnapshot({ id: expect.any(Number), [key]: 2 }, "shape");',
      '  });',
      '  test("inherited property shape", () => {',
      '    const received = Object.create({ inherited: "value" });',
      '    received.own = 1;',
      '    expect(received).toMatchSnapshot({ inherited: expect.any(String) });',
      '  });',
      '  test("primitive properties argument", () => {',
      '    expect({ value: 1 }).toMatchSnapshot(42);',
      '  });',
      '  test("sparse property shape", () => {',
      '    expect([undefined]).toMatchSnapshot([,]);',
      '  });',
      '  test("callable property shape", () => {',
      '    const fn = () => {};',
      '    expect({ fn }).toMatchSnapshot({ fn });',
      '  });',
      '  test("function property shape rejection", () => {',
      '    const fn = () => {};',
      '    fn.value = 1;',
      '    expect(() => expect(fn).toMatchSnapshot({ value: 1 })).toThrow("Received value must be an object");',
      '    expect(() => expect(fn).toMatchInlineSnapshot({ value: 1 }, `ignored`)).toThrow("Received value must be an object");',
      '  });',
      '  test("special values", () => {',
      '    const date = new Date(0);',
      '    date.toISOString = () => "instance spoofed";',
      '    Date.prototype.toISOString = () => "prototype spoofed";',
      '    const coercedInvalid = new Date(0);',
      '    coercedInvalid.valueOf = () => NaN;',
      '    Goccia.gc();',
      '    expect({ boxed: new String("ab"), coercedInvalid, date, invalid: new Date(NaN) }).toMatchSnapshot();',
      '  });',
      '  test("custom serializer", () => {',
      '    expect.addSnapshotSerializer({',
      '      test(value) { return value && value.kind === "point"; },',
      '      serialize(value, config, indentation, depth, refs, printer) {',
      '        if (value.child) {',
      '          const recursiveConfig = { ...config, plugins: config.plugins.slice(1) };',
      '          return `Point(${config.plugins.length}; ${printer(value.child, recursiveConfig, indentation, depth, refs)})`;',
      '        }',
      '        return `Point(${value.x}, ${value.y})`;',
      '      },',
      '    });',
      '    expect({ kind: "point", x: 2, y: 3 }).toMatchSnapshot("serializer");',
      '    expect({ kind: "point", child: { kind: "point", x: 9 } }).toMatchSnapshot("serializer recursion");',
      '  });',
      '  test("serializer validation is lazy", () => {',
      '    expect.addSnapshotSerializer(42);',
      '    expect(true).toBe(true);',
      '  });',
      '});',
      '',
    ].join("\n");
    writeFileSync(external, externalSource);

    let proc = run([external]);
    if (proc.exitCode !== 0)
      throw new Error(`Snapshot creation failed: ${proc.stdout}${proc.stderr}`);
    const expectedSnapshot = [
      '// Vitest Snapshot v1, https://vitest.dev/guide/snapshot.html',
      '',
      'exports[`snapshot parity > callable property shape 1`] = `',
      '{',
      '  "fn": [Function],',
      '}',
      '`;',
      '',
      'exports[`snapshot parity > custom serializer > serializer 1`] = `Point(2, 3)`;',
      '',
      'exports[`snapshot parity > custom serializer > serializer recursion 1`] = `',
      'Point(8; {',
      '  "kind": "point",',
      '  "x": 9,',
      '})',
      '`;',
      '',
      'exports[`snapshot parity > external values > object 1`] = `',
      '{',
      '  "a": [',
      '    true,',
      '    "x",',
      '  ],',
      '  "z": 1,',
      '}',
      '`;',
      '',
      'exports[`snapshot parity > inherited property shape 1`] = `',
      '{',
      '  "inherited": Any<String>,',
      '  "own": 1,',
      '}',
      '`;',
      '',
      'exports[`snapshot parity > primitive properties argument 1`] = `',
      '{',
      '  "value": 1,',
      '}',
      '`;',
      '',
      'exports[`snapshot parity > property shape > shape 1`] = `',
      '{',
      '  "id": Any<Number>,',
      '  "name": "Ada",',
      '  Symbol(key): 1,',
      '}',
      '`;',
      '',
      'exports[`snapshot parity > sparse property shape 1`] = `',
      '[',
      '  undefined,',
      ']',
      '`;',
      '',
      'exports[`snapshot parity > special values 1`] = `',
      '{',
      '  "boxed": String {',
      '    "0": "a",',
      '    "1": "b",',
      '  },',
      '  "coercedInvalid": Date { NaN },',
      '  "date": 1970-01-01T00:00:00.000Z,',
      '  "invalid": Date { NaN },',
      '}',
      '`;',
      '',
    ].join("\n");
    if (readFileSync(snapshot, "utf-8") !== expectedSnapshot)
      throw new Error(`External snapshot formatting mismatch:\n${readFileSync(snapshot, "utf-8")}`);

    proc = run([external]);
    if (proc.exitCode !== 0)
      throw new Error(`Snapshot comparison failed: ${proc.stdout}${proc.stderr}`);

    writeFileSync(external, externalSource.replace('z: 1', 'z: 2'));
    proc = run([external]);
    if (proc.exitCode === 0)
      throw new Error("Snapshot mismatch should fail without update mode");
    if (!readFileSync(snapshot, "utf-8").includes('"z": 1'))
      throw new Error("Snapshot mismatch should not write without update mode");

    proc = run([external, "--update"]);
    if (proc.exitCode !== 0 || !readFileSync(snapshot, "utf-8").includes('"z": 2'))
      throw new Error(`Snapshot --update alias failed: ${proc.stdout}${proc.stderr}`);

    const withoutSerializer = externalSource
      .replace('z: 1', 'z: 2')
      .split('  test("custom serializer"')[0] + '});\n';
    writeFileSync(external, withoutSerializer);
    proc = run([external]);
    if (proc.exitCode !== 0 || !readFileSync(snapshot, "utf-8").includes('custom serializer'))
      throw new Error("Local obsolete snapshots should be retained without failing");
    proc = run([external], ciEnv);
    if (proc.exitCode === 0)
      throw new Error("CI should fail on obsolete snapshots");
    proc = run([external, "-u"]);
    if (proc.exitCode !== 0 || readFileSync(snapshot, "utf-8").includes('custom serializer'))
      throw new Error("-u should prune obsolete snapshots");

    const skipped = join(tmp, "skipped.test.js");
    const skippedSnapshot = join(tmp, "__snapshots__", "skipped.test.js.snap");
    writeFileSync(skipped, 'test("kept while skipped", () => expect("value").toMatchSnapshot());\n');
    proc = run([skipped]);
    if (proc.exitCode !== 0 || !existsSync(skippedSnapshot))
      throw new Error("Skipped snapshot setup failed");
    writeFileSync(skipped, 'test.skip("kept while skipped", () => expect("value").toMatchSnapshot());\n');
    proc = run([skipped, "-u"]);
    if (proc.exitCode !== 0 || !existsSync(skippedSnapshot) || !readFileSync(skippedSnapshot, "utf-8").includes('kept while skipped'))
      throw new Error("-u should preserve snapshots belonging to skipped tests");

    const incomplete = join(tmp, "incomplete.test.js");
    const incompleteSnapshot = join(tmp, "__snapshots__", "incomplete.test.js.snap");
    writeFileSync(incomplete, [
      'test("first", () => expect("first").toMatchSnapshot());',
      'test("second", () => expect("second").toMatchSnapshot());',
      '',
    ].join("\n"));
    proc = run([incomplete]);
    if (proc.exitCode !== 0 || !readFileSync(incompleteSnapshot, "utf-8").includes('second 1'))
      throw new Error("Incomplete snapshot setup failed");
    writeFileSync(incomplete, [
      'test("first", () => expect({ value: 1 }).toMatchSnapshot({ value: 2 }));',
      'test("second", () => expect("second").toMatchSnapshot());',
      '',
    ].join("\n"));
    proc = run([incomplete, "-u", "--exit-on-first-failure"]);
    if (proc.exitCode === 0 || !readFileSync(incompleteSnapshot, "utf-8").includes('second 1'))
      throw new Error("An incomplete -u run should preserve unchecked snapshots");

    const empty = join(tmp, "empty.test.js");
    const emptySnapshot = join(tmp, "__snapshots__", "empty.test.js.snap");
    writeFileSync(empty, 'test("no snapshot", () => expect(true).toBe(true));\n');
    writeFileSync(emptySnapshot, '// Vitest Snapshot v1, https://vitest.dev/guide/snapshot.html\n');
    proc = run([empty, "-u"]);
    if (proc.exitCode !== 0 || existsSync(emptySnapshot))
      throw new Error("-u should delete an existing empty snapshot file");

    const missing = join(tmp, "missing.test.js");
    const missingSnapshot = join(tmp, "__snapshots__", "missing.test.js.snap");
    writeFileSync(missing, 'test("missing", () => expect("value").toMatchSnapshot());\n');
    proc = run([missing], ciEnv);
    if (proc.exitCode === 0 || existsSync(missingSnapshot))
      throw new Error("CI should fail missing snapshots without writing them");
    proc = run([missing], teamCityEnv);
    if (proc.exitCode === 0 || existsSync(missingSnapshot))
      throw new Error("TeamCity should fail missing snapshots without writing them");
    proc = run([missing], stringCiEnv);
    if (proc.exitCode === 0 || existsSync(missingSnapshot))
      throw new Error("Non-empty CI strings should use JavaScript truthiness");
    proc = run([missing, "-u"], teamCityEnv);
    if (proc.exitCode !== 0 || !existsSync(missingSnapshot))
      throw new Error("Explicit snapshot update should override CI detection");

    const inline = join(tmp, "inline.test.js");
    writeFileSync(inline, [
      'test("scalar inline", () => {',
      '  expect("hello").toMatchInlineSnapshot();',
      '});',
      '',
      'test("multiline inline", () => {',
      '  expect({ b: 2, a: 1 }).toMatchInlineSnapshot();',
      '});',
      '',
      'test("property inline", () => {',
      '  expect({ id: 42, name: "Ada" }).toMatchInlineSnapshot({ id: expect.any(Number) });',
      '});',
      '',
    ].join("\n"));
    proc = run([inline]);
    if (proc.exitCode !== 0)
      throw new Error(`Inline snapshot insertion failed: ${proc.stdout}${proc.stderr}`);
    const expectedInline = [
      'test("scalar inline", () => {',
      '  expect("hello").toMatchInlineSnapshot(`"hello"`);',
      '});',
      '',
      'test("multiline inline", () => {',
      '  expect({ b: 2, a: 1 }).toMatchInlineSnapshot(`',
      '    {',
      '      "a": 1,',
      '      "b": 2,',
      '    }',
      '  `);',
      '});',
      '',
      'test("property inline", () => {',
      '  expect({ id: 42, name: "Ada" }).toMatchInlineSnapshot({ id: expect.any(Number) }, `',
      '    {',
      '      "id": Any<Number>,',
      '      "name": "Ada",',
      '    }',
      '  `);',
      '});',
      '',
    ].join("\n");
    if (readFileSync(inline, "utf-8") !== expectedInline)
      throw new Error(`Inline snapshot formatting mismatch:\n${readFileSync(inline, "utf-8")}`);
    proc = run([inline]);
    if (proc.exitCode !== 0)
      throw new Error(`Inline snapshot comparison failed: ${proc.stdout}${proc.stderr}`);

    const unicodeInline = join(tmp, "inline-unicode.test.js");
    writeFileSync(unicodeInline,
      'test("first", () => expect(true).toBe(true));\u2028' +
      'test("unicode", () => expect("value").toMatchInlineSnapshot\u00a0());');
    proc = run([unicodeInline]);
    if (proc.exitCode !== 0 ||
        !readFileSync(unicodeInline, "utf-8").includes(
          'toMatchInlineSnapshot\u00a0(`"value"`)'))
      throw new Error(`Unicode inline snapshot update failed: ${proc.stdout}${proc.stderr}`);

    // a division right after a name that ends above U+007F: `in` once took '\u00e9' for '?' and the '/' for the
    // start of a regular expression, so the scan for the matcher's closing parenthesis read past it
    const divisionInline = join(tmp, "inline-division.test.js");
    writeFileSync(divisionInline,
      'const caf\u00e9 = 8;\n' +
      'test("division", () => expect({ n: 4 }).toMatchInlineSnapshot({ n: caf\u00e9 / 2 }));\n');
    proc = run([divisionInline]);
    if (proc.exitCode !== 0 ||
        !readFileSync(divisionInline, "utf-8").includes("toMatchInlineSnapshot({ n: caf\u00e9 / 2 }, `"))
      throw new Error(`Inline snapshot after a non-ASCII name and a division failed: ${proc.stdout}${proc.stderr}\n${readFileSync(divisionInline, "utf-8")}`);
    proc = run([divisionInline]);
    if (proc.exitCode !== 0)
      throw new Error(`The rewritten division snapshot should compare: ${proc.stdout}${proc.stderr}\n${readFileSync(divisionInline, "utf-8")}`);

    writeFileSync(inline, expectedInline.replace('`"hello"`', '`"wrong"`'));
    proc = run([inline, "--update-snapshots"]);
    if (proc.exitCode !== 0 || readFileSync(inline, "utf-8") !== expectedInline)
      throw new Error(`Inline snapshot update failed: ${proc.stdout}${proc.stderr}`);

    const bytecodeCreate = join(tmp, "inline-bytecode-create.test.js");
    writeFileSync(bytecodeCreate, [
      'test("bytecode creates after matcher text in string", () => expect("toMatchInlineSnapshot();created").toMatchInlineSnapshot());',
      'test("bytecode creates after method semicolon", () => expect({ method() { const value = 1; return value; } }).toMatchInlineSnapshot());',
      '',
    ].join("\n"));
    proc = run([bytecodeCreate]);
    if (proc.exitCode !== 0 || !readFileSync(bytecodeCreate, "utf-8").includes('toMatchInlineSnapshot(`"toMatchInlineSnapshot();created"`)') || !readFileSync(bytecodeCreate, "utf-8").includes('"method": [Function]'))
      throw new Error(`Inline snapshot creation failed: ${proc.stdout}${proc.stderr}\n${readFileSync(bytecodeCreate, "utf-8")}`);
    proc = run([bytecodeCreate]);
    if (proc.exitCode !== 0)
      throw new Error(`Rewritten inline snapshots should parse and compare: ${proc.stdout}${proc.stderr}`);

    const helper = join(tmp, "inline-helper.js");
    const leftEntry = join(tmp, "inline-left.test.js");
    const rightEntry = join(tmp, "inline-right.test.js");
    writeFileSync(helper, [
      'export const matchLeft = () => {',
      '  expect({ side: "left", nested: [1, 2] }).toMatchInlineSnapshot();',
      '};',
      '',
      'export const matchRight = () => {',
      '  expect({ side: "right", nested: [3, 4] }).toMatchInlineSnapshot();',
      '};',
      '',
    ].join("\n"));
    writeFileSync(leftEntry, [
      'import { matchLeft } from "./inline-helper.js";',
      'test("left helper", () => matchLeft());',
      '',
    ].join("\n"));
    writeFileSync(rightEntry, [
      'import { matchRight } from "./inline-helper.js";',
      'test("right helper", () => matchRight());',
      '',
    ].join("\n"));
    proc = run([leftEntry, rightEntry, "--jobs=2"]);
    const helperSource = readFileSync(helper, "utf-8");
    if (proc.exitCode !== 0 || !helperSource.includes('"side": "left"') || !helperSource.includes('"side": "right"'))
      throw new Error(`Parallel imported inline snapshot update failed: ${proc.stdout}${proc.stderr}\n${helperSource}`);
    proc = run([leftEntry, rightEntry, "--jobs=2"]);
    if (proc.exitCode !== 0)
      throw new Error(`Rewritten imported inline snapshots should compare: ${proc.stdout}${proc.stderr}`);

    const conflictingHelper = join(tmp, "inline-conflict-helper.js");
    const conflictingLeft = join(tmp, "inline-conflict-left.test.js");
    const conflictingRight = join(tmp, "inline-conflict-right.test.js");
    const conflictingSource = 'export const match = value => expect(value).toMatchInlineSnapshot();\n';
    writeFileSync(conflictingHelper, conflictingSource);
    writeFileSync(conflictingLeft, [
      'import { match } from "./inline-conflict-helper.js";',
      'test("left conflict", () => match("left"));',
      '',
    ].join("\n"));
    writeFileSync(conflictingRight, [
      'import { match } from "./inline-conflict-helper.js";',
      'test("right conflict", () => match("right"));',
      '',
    ].join("\n"));
    proc = run([conflictingLeft, conflictingRight, "--jobs=2"]);
    if (proc.exitCode === 0 || readFileSync(conflictingHelper, "utf-8") !== conflictingSource)
      throw new Error(`Conflicting shared inline snapshots should fail without writing: ${proc.stdout}${proc.stderr}`);
    proc = run([
      conflictingLeft,
      conflictingRight,
      "--jobs=2",
      "--output=compact-json",
    ]);
    const conflictResult = JSON.parse(proc.stdout.toString());
    if (proc.exitCode === 0 || conflictResult.failed !== 1 ||
        conflictResult.totalTests !== 3 ||
        !conflictResult.error?.message?.includes("Conflicting inline snapshots") ||
        conflictResult.files.some((file: { failed: number; totalTests: number }) =>
          file.failed !== 0 || file.totalTests !== 1))
      throw new Error(`Conflicting snapshots should be one process-level failure: ${proc.stdout}${proc.stderr}`);

    const attributionDir = join(tmp, "snapshot-attribution");
    mkdirSync(join(attributionDir, "dir"), { recursive: true });
    writeFileSync(join(attributionDir, "foo.js"), 'test("shallow", () => expect(true).toBe(true));\n');
    writeFileSync(join(attributionDir, "dir", "foo.js"), conflictingSource);
    writeFileSync(join(attributionDir, "left.test.js"), [
      'import { match } from "./dir/foo.js";',
      'test("left", () => match("left"));',
      '',
    ].join("\n"));
    writeFileSync(join(attributionDir, "right.test.js"), [
      'import { match } from "./dir/foo.js";',
      'test("right", () => match("right"));',
      '',
    ].join("\n"));
    proc = run([
      "foo.js",
      "dir/foo.js",
      "left.test.js",
      "right.test.js",
      "--jobs=4",
      "--output=compact-json",
    ], localEnv, attributionDir);
    const attributionResult = JSON.parse(proc.stdout.toString());
    const shallowResult = attributionResult.files.find(
      (file: { fileName: string }) => file.fileName === "foo.js",
    );
    const nestedResult = attributionResult.files.find(
      (file: { fileName: string }) => file.fileName === "dir/foo.js",
    );
    if (proc.exitCode === 0 || shallowResult?.failed !== 0 ||
        nestedResult?.failed !== 1 ||
        !nestedResult.error?.message?.includes("Conflicting inline snapshots"))
      throw new Error(`Snapshot errors should prefer the longest matching path: ${proc.stdout}${proc.stderr}`);

    const multifileExternal = join(tmp, "snapshot-multi.test.js");
    writeFileSync(multifileExternal, [
      'test("part one", () => expect("one").toMatchSnapshot());',
      '---',
      'test("part two", () => expect("two").toMatchSnapshot());',
      '',
    ].join("\n"));
    proc = run([multifileExternal, "--multifile", "--jobs=1"]);
    const multifilePartOneSnapshot = join(tmp, "__snapshots__", "snapshot-multi.test[part1].js.snap");
    const multifilePartTwoSnapshot = join(tmp, "__snapshots__", "snapshot-multi.test[part2].js.snap");
    if (proc.exitCode !== 0 || !existsSync(multifilePartOneSnapshot) || !existsSync(multifilePartTwoSnapshot))
      throw new Error(`Multifile external snapshots failed: ${proc.stdout}${proc.stderr}`);

    const multifileInline = join(tmp, "inline-multi.test.js");
    writeFileSync(multifileInline, [
      'test("inline part one", () => expect({ part: "one", nested: [1, 2] }).toMatchInlineSnapshot());',
      '---',
      'test("inline part two", () => expect({ part: "two", nested: [3, 4] }).toMatchInlineSnapshot());',
      '',
    ].join("\n"));
    proc = run([multifileInline, "--multifile", "--jobs=2"]);
    const multifileInlineSource = readFileSync(multifileInline, "utf-8");
    if (proc.exitCode !== 0 || !multifileInlineSource.includes('"part": "one"') || !multifileInlineSource.includes('"part": "two"') || !multifileInlineSource.includes("\n---\n"))
      throw new Error(`Multifile inline snapshots failed: ${proc.stdout}${proc.stderr}\n${multifileInlineSource}`);
    proc = run([multifileInline, "--multifile", "--jobs=2"]);
    if (proc.exitCode !== 0)
      throw new Error(`Rewritten multifile inline snapshots should compare: ${proc.stdout}${proc.stderr}`);

    const bracketed = join(tmp, "literal.test[part1].js");
    writeFileSync(bracketed, 'test("literal bracket", () => expect({ value: 1, nested: [2, 3] }).toMatchInlineSnapshot());\n');
    proc = run([bracketed]);
    if (proc.exitCode !== 0 || !readFileSync(bracketed, "utf-8").includes('"nested": ['))
      throw new Error(`A real bracketed filename should not be treated as a multifile section: ${proc.stdout}${proc.stderr}`);
    proc = run([bracketed]);
    if (proc.exitCode !== 0)
      throw new Error(`A top-level multiline bracketed snapshot should compare on rerun: ${proc.stdout}${proc.stderr}`);

    const stdinExternal = Bun.spawnSync(
      [resolve(TESTRUNNER), "--no-progress", "--no-results", "--silent"],
      { stdin: new Blob(['test("stdin", () => expect(1).toMatchSnapshot());\n']), stdout: "pipe", stderr: "pipe", env: localEnv },
    );
    if (stdinExternal.exitCode === 0)
      throw new Error("External snapshots from stdin should fail");
    const stdinInline = Bun.spawnSync(
      [resolve(TESTRUNNER), "--no-progress", "--no-results", "--silent"],
      { stdin: new Blob(['test("stdin", () => expect(1).toMatchInlineSnapshot(`1`));\n']), stdout: "pipe", stderr: "pipe", env: localEnv },
    );
    if (stdinInline.exitCode !== 0)
      throw new Error(`Existing inline snapshots from stdin should compare: ${stdinInline.stdout}${stdinInline.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: an expired deadline inside a toThrow callable is not a thrown error...", async () => {
  // A per-test deadline is not something the callable threw. If toThrow
  // caught the deadline's abort the assertion would report a pass and the
  // deadline would never reach the test runner, so the run would finish
  // green while having blown straight past the limit.
  const tmp = makeTmp();
  try {
    const file = join(tmp, "throw-timeout.test.js");
    writeFileSync(
      file,
      [
        // for(;;) and while are gated off by default, so spin through an
        // iterator that never reports done.
        "const forever = {",
        "  [Symbol.iterator]() {",
        "    return { next: () => ({ value: 1, done: false }) };",
        "  },",
        "};",
        "",
        'test("deadline inside toThrow", () => {',
        "  expect(() => {",
        "    for (const value of forever) {",
        "      if (value === 2) break;",
        "    }",
        "  }).toThrow();",
        "});",
        "",
      ].join("\n"),
    );

    // Report to a file: a failing test still prints its marker line to
    // stdout, so stdout is not parseable JSON here.
    const reportPath = join(tmp, "throw-timeout.json");
    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), file, "--test-timeout=300", "--no-progress", `--output=${reportPath}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode === 0)
      throw new Error("toThrow deadline: an expired deadline must not report a passing toThrow");
    const json = JSON.parse(readFileSync(reportPath, "utf-8"));
    if (json.passed !== 0 || json.failed !== 1)
      throw new Error(`toThrow deadline: expected 0 passed / 1 failed, got ${json.passed}/${json.failed}`);
    const failures = (json.files?.[0]?.failedTests ?? []).join("\n");
    if (!failures.includes("TIMEOUT"))
      throw new Error(`toThrow deadline: expected the failure to be recorded as a TIMEOUT, got ${failures}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: JSON multi-file structure...", async () => {
  const tmp = makeTmp();
  try {
    const first = join(tmp, "test-a.js");
    const second = join(tmp, "test-b.js");
    const resultsPath = join(tmp, "test-results.json");
    writeFileSync(
      first,
      [
        'describe("a", () => {',
        '  test("passes a", () => { expect(1 + 1).toBe(2); });',
        "});",
        "",
      ].join("\n"),
    );
    writeFileSync(
      second,
      [
        'describe("b", () => {',
        '  test("passes b", () => { expect(2 + 2).toBe(4); });',
        "});",
        "",
      ].join("\n"),
    );

    const proc = Bun.spawnSync([resolve(TESTRUNNER), first, second, "--no-progress", "--jobs=2", `--output=${resultsPath}`], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`TestRunner multi-file JSON exited ${proc.exitCode}: ${proc.stderr.toString()}`);

    const json = JSON.parse(readFileSync(resultsPath, "utf-8"));
    assertCommonJsonReport(json, "TestRunner multi-file JSON", 2);
    if (json.ok !== true) throw new Error(`TestRunner multi-file top-level ok should be true, got ${json.ok}`);
    if (json.error !== null) throw new Error("TestRunner multi-file top-level error should be null");
    if (json.totalFiles !== 2) throw new Error(`TestRunner multi-file totalFiles should be 2, got ${json.totalFiles}`);
    if (json.totalTests !== 2) throw new Error(`TestRunner multi-file totalTests should be 2, got ${json.totalTests}`);
    if (json.passed !== 2 || json.failed !== 0) throw new Error(`TestRunner multi-file pass/fail mismatch: ${json.passed}/${json.failed}`);
    if (json.workers.used !== 2) throw new Error(`TestRunner multi-file workers.used should be 2, got ${json.workers.used}`);
    if (json.memory.gc.allocatedDuringRunBytes <= 0)
      throw new Error("TestRunner multi-file top-level memory should include worker GC allocations");
    if (json.memory.gc.liveBytes > json.memory.gc.limitBytes * (json.workers.used + 1))
      throw new Error("TestRunner multi-file top-level live memory should not double-count per-file worker snapshots");
    if (!Array.isArray(json.results) || json.results.length !== 2) throw new Error("TestRunner multi-file results should mirror files with 2 entries");

    assertCommonJsonFile(json.files[0], "TestRunner first file", first);
    assertCommonJsonFile(json.files[1], "TestRunner second file", second);
    if (json.files[0].passed !== 1 || json.files[0].failed !== 0) throw new Error(`TestRunner first file counts mismatch: ${JSON.stringify(json.files[0])}`);
    if (json.files[1].passed !== 1 || json.files[1].failed !== 0) throw new Error(`TestRunner second file counts mismatch: ${JSON.stringify(json.files[1])}`);
    if (json.files[0].memory !== null || json.files[1].memory !== null)
      throw new Error("TestRunner multi-file per-file memory should be null when top-level memory is aggregated");
    if (json.results[0].fileName !== json.files[0].fileName || json.results[1].fileName !== json.files[1].fileName)
      throw new Error("TestRunner results[] should mirror files[] file names");
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: a directory's helpers/ and fixtures/ are not collected, a file named in one still runs...", async () => {
  const tmp = makeTmp();
  try {
    const suite = join(tmp, "suite.js");
    const helper = join(tmp, "helpers", "boom.js");
    const fixture = join(tmp, "group", "fixtures", "data", "boom.js");
    mkdirSync(dirname(helper), { recursive: true });
    mkdirSync(dirname(fixture), { recursive: true });
    writeFileSync(suite, 'test("passes", () => { expect(1).toBe(1); });\n');
    writeFileSync(helper, 'throw new Error("helper evaluated");\n');
    writeFileSync(fixture, 'throw new Error("fixture evaluated");\n');
    const resultsPath = join(tmp, "results.json");

    const whole = Bun.spawnSync([resolve(TESTRUNNER), tmp, "--no-progress", `--output=${resultsPath}`], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (whole.exitCode !== 0)
      throw new Error(`TestRunner should skip helpers/ and fixtures/ under a directory, exit ${whole.exitCode}: ${whole.stdout}${whole.stderr}`);
    const json = JSON.parse(readFileSync(resultsPath, "utf-8"));
    if (json.totalFiles !== 1 || json.passed !== 1)
      throw new Error(`TestRunner should collect only suite.js, got totalFiles ${json.totalFiles}, passed ${json.passed}`);

    for (const [file, message] of [[fixture, "fixture evaluated"], [helper, "helper evaluated"]] as const) {
      const named = Bun.spawnSync([resolve(TESTRUNNER), file, "--no-progress"], { stdout: "pipe", stderr: "pipe" });
      const output = named.stdout.toString() + named.stderr.toString();
      if (named.exitCode === 0 || !output.includes(message))
        throw new Error(`TestRunner should run ${file} when named, exit ${named.exitCode}:\n${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: a parallel worker reclaims each file's garbage before the next file...", async () => {
  // Workers run with automatic collection off. Before the runner collected
  // after each file, every object a worker allocated stayed live until the
  // worker exited, so a run held the garbage of all its files at once. With
  // the shims parsed once per thread, that alone raised the suite's peak
  // (measured when it still ran on the since-removed interpreter) from
  // 0.70 GB to 1.27 GB resident on four 64-bit workers. The
  // peak live GC heap is the observable: summed over the workers, it must not
  // grow with the number of files each worker runs.
  const tmp = makeTmp();
  try {
    const source = [
      'describe("garbage", () => {',
      '  test("allocates objects it does not keep", () => {',
      "    let total = 0;",
      "    for (const i of Array.from({ length: 5000 }, (_, k) => k)) {",
      "      const item = { index: i, pair: [i, i + 1] };",
      "      total += item.pair.length;",
      "    }",
      "    expect(total).toBe(10000);",
      "  });",
      "});",
      "",
    ].join("\n");
    const peakLiveBytes = (fileCount: number): number => {
      const dir = join(tmp, `files-${fileCount}`);
      mkdirSync(dir);
      for (let i = 0; i < fileCount; i++) writeFileSync(join(dir, `garbage-${i}.js`), source);
      const resultsPath = join(tmp, `files-${fileCount}.json`);
      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), "-P", dir, "--jobs=2", "--no-progress", `--output=${resultsPath}`],
        { stdout: "pipe", stderr: "pipe" },
      );
      if (proc.exitCode !== 0)
        throw new Error(`TestRunner garbage run (${fileCount} files) exited ${proc.exitCode}: ${proc.stderr.toString()}`);
      const json = JSON.parse(readFileSync(resultsPath, "utf-8"));
      if (json.passed !== fileCount || json.workers.used !== 2)
        throw new Error(`TestRunner garbage run (${fileCount} files) should pass on 2 workers: ${json.passed} passed, ${json.workers.used} workers`);
      return json.memory.gc.peakLiveBytes;
    };
    // Two files give each worker one; sixteen give each worker eight. With a
    // collection between files the peaks match; without one the sixteen-file
    // peak is about eight times the two-file peak.
    const oneFileEach = peakLiveBytes(2);
    const eightFilesEach = peakLiveBytes(16);
    if (eightFilesEach > oneFileEach * 2)
      throw new Error(
        `TestRunner peak live GC heap grew with the files per worker: ` +
          `${eightFilesEach} bytes for 16 files vs ${oneFileEach} bytes for 2 files on 2 workers`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Runner: --multifile --jobs=1 reclaims each section's garbage before the next section...", async () => {
  // Sequential multifile runs execute one section after another with automatic
  // collection off. Before the runner collected after each section, every freed
  // engine's garbage stayed live until the end, so memory grew about 4 MiB per
  // JSON section. The peak live GC heap is the observable: with the collection,
  // it must stay flat regardless of the section count.
  const tmp = makeTmp();
  try {
    const sectionSource = [
      "const data = [];",
      "for (const i of Array.from({ length: 5000 }, (_, k) => k)) {",
      '  data.push({ id: i, value: "x".repeat(100) });',
      "}",
      "",
    ].join("\n");

    // stdin multifile JSON runs take their own loop, so both inputs are covered.
    const peakLiveBytes = (sectionCount: number, fromStdin: boolean): number => {
      const sections = Array(sectionCount).fill(sectionSource).join("---\n");
      const label = `${fromStdin ? "stdin" : "file"} --multifile garbage run (${sectionCount} sections)`;
      let proc;
      if (fromStdin) {
        proc = Bun.spawnSync(
          [resolve(RUNNER), "-", "--multifile", "--output=json"],
          { stdin: Buffer.from(sections), stdout: "pipe", stderr: "pipe" },
        );
      } else {
        const file = join(tmp, `gc-${sectionCount}.js`);
        writeFileSync(file, sections);
        proc = Bun.spawnSync(
          [resolve(RUNNER), file, "--multifile", "--jobs=1", "--output=json"],
          { stdout: "pipe", stderr: "pipe" },
        );
      }
      if (proc.exitCode !== 0)
        throw new Error(`Runner ${label} exited ${proc.exitCode}: ${proc.stderr.toString()}`);
      const json = JSON.parse(proc.stdout.toString());
      if (!json.ok || json.files?.length !== sectionCount)
        throw new Error(`Runner ${label} should produce ${sectionCount} ok sections: ${json.ok}, ${json.files?.length} files`);
      return json.memory.gc.peakLiveBytes;
    };

    // Two sections give a baseline; sixteen sections would grow about 8x without
    // the per-section collection. With it, the sixteen-section peak stays within
    // twice the two-section peak.
    for (const fromStdin of [false, true]) {
      const twoSections = peakLiveBytes(2, fromStdin);
      const sixteenSections = peakLiveBytes(16, fromStdin);
      if (sixteenSections > twoSections * 2)
        throw new Error(
          `Runner ${fromStdin ? "stdin" : "file"} --multifile peak live GC heap grew with the section count: ` +
            `${sixteenSections} bytes for 16 sections vs ${twoSections} bytes for 2 sections`,
        );
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner: text-output --jobs=1 runs reclaim each file's garbage before the next file...", async () => {
  // The text-output sequential paths (a --multifile file, a directory or
  // several file arguments with --jobs=1) have no JSON memory report, so each section prints the live GC
  // heap it starts with. With the collection after each file, every section
  // starts from the same heap; without it, each one starts on top of the
  // garbage of all the sections before it.
  const tmp = makeTmp();
  try {
    const sectionSource = [
      "console.log(`live:${Goccia.gc.bytesAllocated}`);",
      "const data = [];",
      "for (const i of Array.from({ length: 5000 }, (_, k) => k)) {",
      '  data.push({ id: i, value: "x".repeat(100) });',
      "}",
      "",
    ].join("\n");
    const sectionCount = 16;

    const sectionStartBytes = (label: string, args: string[]): number[] => {
      const proc = Bun.spawnSync([resolve(RUNNER), ...args], { stdout: "pipe", stderr: "pipe" });
      if (proc.exitCode !== 0)
        throw new Error(`Runner ${label} garbage run exited ${proc.exitCode}: ${proc.stderr.toString()}`);
      const starts = [...proc.stdout.toString().matchAll(/live:(\d+)/g)].map((m) => Number(m[1]));
      if (starts.length !== sectionCount)
        throw new Error(`Runner ${label} garbage run should print ${sectionCount} section starts, got ${starts.length}`);
      return starts;
    };

    const requireFlat = (label: string, starts: number[]) => {
      // One section allocates about 2.4 MB, many times the starting heap, so
      // any section starting on a previous section's garbage exceeds this.
      const limit = starts[0] * 2;
      const worst = Math.max(...starts);
      if (worst > limit)
        throw new Error(
          `Runner ${label} live GC heap grew across files: a section started at ${worst} bytes, ` +
            `the first at ${starts[0]} bytes (${starts.join(", ")})`,
        );
    };

    const multifile = join(tmp, "gc-sections.js");
    writeFileSync(multifile, Array(sectionCount).fill(sectionSource).join("---\n"));
    requireFlat("--multifile --jobs=1", sectionStartBytes("--multifile --jobs=1", [multifile, "--multifile", "--jobs=1"]));

    const dir = join(tmp, "gc-dir");
    mkdirSync(dir);
    for (let i = 0; i < sectionCount; i++)
      writeFileSync(join(dir, `f${String(i).padStart(2, "0")}.js`), sectionSource);
    requireFlat("directory --jobs=1", sectionStartBytes("directory --jobs=1", [dir, "--jobs=1"]));

    // Plain file arguments run one by one without --multifile.
    const fileArgs = readdirSync(dir).sort().map((name) => join(dir, name));
    requireFlat("file arguments", sectionStartBytes("file arguments", [...fileArgs, "--jobs=1"]));
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: --output=json emits structured JSON envelope to stdout...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "test-stdout-json.js");
    writeFileSync(
      file,
      [
        'describe("a", () => {',
        '  test("passes", () => { expect(1 + 1).toBe(2); });',
        "});",
        "",
      ].join("\n"),
    );

    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), file, "--no-progress", "--output=json"],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0) throw new Error(`TestRunner --output=json exited ${proc.exitCode}: ${proc.stderr.toString()}`);

    const stdout = proc.stdout.toString();
    if (stdout.includes("Test Results"))
      throw new Error(`TestRunner --output=json should suppress human-readable summary, got: ${stdout}`);
    const json = JSON.parse(stdout);
    assertCommonJsonReport(json, "TestRunner --output=json", 1);
    if (json.ok !== true) throw new Error(`TestRunner --output=json ok should be true, got ${json.ok}`);
    if (json.totalFiles !== 1) throw new Error(`TestRunner --output=json totalFiles should be 1, got ${json.totalFiles}`);
    if (json.passed !== 1 || json.failed !== 0)
      throw new Error(`TestRunner --output=json pass/fail mismatch: ${json.passed}/${json.failed}`);
    assertCommonJsonFile(json.files[0], "TestRunner --output=json file", file);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: GOCCIA_NURSERY_KB sizes the nursery of every test file's engine...", async () => {
  const tmp = makeTmp();
  try {
    // About 4 MB of objects: no minor collection in the default 8 MB
    // nursery, hundreds in a 16 KB one. GC stress runs (scripts/engine/gcstress-tests.py)
    // rely on the variable reaching the test runner's engines too.
    const file = join(tmp, "allocates.test.js");
    writeFileSync(
      file,
      [
        'test("allocates", () => {',
        '  const kept = Array.from({ length: 20000 }, (_, i) => ({ i, s: "x" + i }));',
        "  expect(kept.length).toBe(20000);",
        "});",
        "",
      ].join("\n"),
    );
    const collections = (nurseryKb: string | undefined): number => {
      const env: Record<string, string | undefined> = { ...process.env };
      delete env.GOCCIA_NURSERY_KB;
      delete env.GOCCIA_NURSERY_MB;
      if (nurseryKb !== undefined) env.GOCCIA_NURSERY_KB = nurseryKb;
      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), "-P", file, "--no-progress", "--output=json"],
        { stdout: "pipe", stderr: "pipe", env, timeout: 60_000 },
      );
      const stdout = proc.stdout.toString();
      if (proc.exitCode !== 0)
        throw new Error(`TestRunner (GOCCIA_NURSERY_KB=${nurseryKb}) exited ${proc.exitCode}: ${stdout}\n${proc.stderr.toString()}`);
      const count = JSON.parse(stdout).memory?.gc?.collections;
      if (typeof count !== "number")
        throw new Error(`TestRunner JSON report has no memory.gc.collections: ${stdout}`);
      return count;
    };
    const plain = collections(undefined);
    const small = collections("16");
    if (small <= plain)
      throw new Error(`GOCCIA_NURSERY_KB=16 should collect more often than the default nursery, got ${small} collections against ${plain}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: --output=json keeps stdout clean when test throws...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "test-throws.js");
    writeFileSync(file, 'throw new Error("boom");\n');

    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), file, "--no-progress", "--output=json"],
      { stdout: "pipe", stderr: "pipe" },
    );
    // ExitCode must be non-zero because the test failed; stdout must still be parseable.
    if (proc.exitCode === 0)
      throw new Error(`TestRunner --output=json with throwing test should exit non-zero, got 0`);
    const stdout = proc.stdout.toString();
    if (stdout.includes("Error: boom") && !stdout.startsWith("{"))
      throw new Error(`TestRunner --output=json should not leak diagnostic before JSON, got: ${stdout.slice(0, 200)}`);
    let json: any;
    try {
      json = JSON.parse(stdout);
    } catch (e) {
      throw new Error(`TestRunner --output=json with throwing test should produce parseable JSON, got: ${stdout.slice(0, 200)}`);
    }
    if (json.ok !== false) throw new Error(`TestRunner --output=json with throwing test should mark ok=false, got ${json.ok}`);
    if (json.failed !== 1) throw new Error(`TestRunner --output=json with throwing test should mark failed=1, got ${json.failed}`);
    const errorMessage = json.files?.[0]?.errorMessage;
    if (typeof errorMessage !== "string" || errorMessage.length === 0)
      throw new Error(`TestRunner --output=json with throwing test should populate per-file errorMessage with a non-empty string, got: ${JSON.stringify(errorMessage)}`);
  } finally {
    clean(tmp);
  }
});

// A file-level throw emits no per-test reporter output, so the case above cannot
// catch the reporter markers the testing library writes straight to stdout for
// individual tests. These scenarios cover every marker-producing shape.
await section("TestRunner: JSON output keeps stdout clean, and hooks and suite errors are counted...", async () => {
  const scenarios: Array<{
    name: string;
    source: string;
    // suiteErrors: describe/hook failures. Vitest keeps these OUT of
    // `failed` (affected tests report as skipped) and fails the file
    // instead, so they are asserted separately. Defaults to 0.
    // totalTests: tests the runner actually entered. Defaults to
    // passed + failed + skipped, which is the only shape that does not hold
    // when collection aborts and the file is discarded whole.
    expected: {
      passed: number;
      failed: number;
      skipped: number;
      suiteErrors?: number;
      totalTests?: number;
    };
    // Reporter markers this shape can leak beyond the shared set below.
    extraMarkers?: string[];
  }> = [
    {
      name: "a test assertion fails",
      source: 'test("fails", () => { expect(1).toBe(2); });\n',
      expected: { passed: 0, failed: 1, skipped: 0 },
    },
    {
      name: "multiple tests fail across suites",
      source: [
        'describe("first", () => {',
        '  test("fails a", () => { expect(1).toBe(2); });',
        "});",
        'describe("second", () => {',
        '  test("fails b", () => { expect("x").toBe("y"); });',
        "});",
        "",
      ].join("\n"),
      expected: { passed: 0, failed: 2, skipped: 0 },
    },
    {
      name: "a run mixes passes, failures, todo and skipped tests",
      source: [
        'describe("mixed", () => {',
        '  test("passes", () => { expect(1 + 1).toBe(2); });',
        '  test("fails", () => { expect(1).toBe(2); });',
        '  test.todo("todo");',
        '  test.skip("skipped", () => {});',
        "});",
        "",
      ].join("\n"),
      expected: { passed: 1, failed: 1, skipped: 2 },
    },
    {
      // A throwing beforeAll aborts its suite: every test in it (and in
      // any descendant suite) reports as SKIPPED, and the hook failure is
      // a suite error rather than a failed test. Matches Vitest exactly.
      name: "a beforeAll hook throws",
      source: [
        'describe("suite", () => {',
        '  beforeAll(() => { throw new Error("beforeAll exploded"); });',
        '  test("t1", () => { expect(1).toBe(1); });',
        '  test("t2", () => { expect(2).toBe(2); });',
        "});",
        "",
      ].join("\n"),
      expected: { passed: 0, failed: 0, skipped: 2, suiteErrors: 1 },
    },
    {
      // A throwing afterAll is a teardown failure: the suite's tests have
      // already run and keep their passes, so nothing is skipped and the
      // hook is recorded as a suite error. Matches Vitest exactly.
      name: "an afterAll hook throws",
      source: [
        'describe("suite", () => {',
        '  afterAll(() => { throw new Error("afterAll exploded"); });',
        '  test("t1", () => { expect(1).toBe(1); });',
        '  test("t2", () => { expect(2).toBe(2); });',
        "});",
        "",
      ].join("\n"),
      expected: { passed: 2, failed: 0, skipped: 0, suiteErrors: 1 },
    },
    {
      // Scope check: a failed beforeAll skips the suite's own tests AND
      // every test in its descendant suites -- the child's test never
      // runs even though the child itself has no failing hook.
      name: "a beforeAll hook throws in a suite with nested child suites",
      source: [
        'describe("parent", () => {',
        '  beforeAll(() => { throw new Error("parent beforeAll exploded"); });',
        '  test("direct", () => { expect(1).toBe(1); });',
        '  describe("child", () => {',
        '    test("nested", () => { expect(2).toBe(2); });',
        "  });",
        "});",
        "",
      ].join("\n"),
      expected: { passed: 0, failed: 0, skipped: 2, suiteErrors: 1 },
    },
    {
      // Scope check, other direction: an inner suite's failed beforeAll
      // must NOT affect the outer suite's own tests or a sibling suite.
      name: "a nested suite's beforeAll throws without affecting siblings",
      source: [
        'describe("outer", () => {',
        '  test("outer-test", () => { expect(1).toBe(1); });',
        '  describe("inner", () => {',
        '    beforeAll(() => { throw new Error("inner beforeAll exploded"); });',
        '    test("inner-test", () => { expect(2).toBe(2); });',
        "  });",
        '  describe("sibling", () => {',
        '    test("sibling-test", () => { expect(3).toBe(3); });',
        "  });",
        "});",
        "",
      ].join("\n"),
      expected: { passed: 2, failed: 0, skipped: 1, suiteErrors: 1 },
    },
    {
      // A describe callback that throws aborts collection for the WHOLE
      // file, exactly as Vitest does: no test runs, not even in the
      // passing suite below. Collection-time; hook and test failures are
      // execution-time and leave collected results intact.
      name: "a describe block throws during registration",
      source: [
        'describe("boom", () => { throw new Error("registration exploded"); });',
        'describe("ok", () => { test("passes", () => { expect(1).toBe(1); }); });',
        "",
      ].join("\n"),
      expected: { passed: 0, failed: 0, skipped: 0, suiteErrors: 1, totalTests: 0 },
      extraMarkers: ["Error in describe block"],
    },
    {
      // The decisive collection-abort property: a suite collected BEFORE
      // the throwing describe is discarded too, so its test never runs.
      // Verified against Vitest, which reports zero tests for this shape.
      name: "a describe block throws after an earlier suite was collected",
      source: [
        'describe("collected first", () => {',
        '  test("earlier", () => { expect(1).toBe(1); });',
        "});",
        'describe("boom", () => { throw new Error("registration exploded"); });',
        'describe("collected last", () => {',
        '  test("later", () => { expect(2).toBe(2); });',
        "});",
        "",
      ].join("\n"),
      expected: { passed: 0, failed: 0, skipped: 0, suiteErrors: 1, totalTests: 0 },
      extraMarkers: ["Error in describe block"],
    },
  ];

  // Both JSON shapes: compact-json shares the envelope's count fields but
  // omits build/memory/stdout/stderr, so it needs its own coverage.
  for (const outputFlag of ["--output=json", "--output=compact-json"]) {
  for (const scenario of scenarios) {
    const label = `TestRunner ${outputFlag} when ${scenario.name}`;
    console.log(`TestRunner: ${outputFlag} keeps stdout clean when ${scenario.name}...`);
    const tmp = makeTmp();
    try {
      const file = join(tmp, "test-reporter-markers.js");
      writeFileSync(file, scenario.source);

      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), file, "--no-progress", outputFlag],
        { stdout: "pipe", stderr: "pipe" },
      );
      if (proc.exitCode === 0)
        throw new Error(`${label} should exit non-zero because tests failed, got 0`);

      const stdout = proc.stdout.toString();
      for (const marker of ["❌", "📝", "⏸️", "Test Results", ...(scenario.extraMarkers ?? [])]) {
        if (stdout.includes(marker))
          throw new Error(`${label} leaked reporter output ${marker} to stdout, got: ${stdout.slice(0, 200)}`);
      }

      let json: any;
      try {
        json = JSON.parse(stdout);
      } catch {
        throw new Error(`${label} should produce parseable JSON on stdout, got: ${stdout.slice(0, 200)}`);
      }

      if (json.ok !== false) throw new Error(`${label} ok should be false, got ${json.ok}`);
      if (json.passed !== scenario.expected.passed)
        throw new Error(`${label} passed should be ${scenario.expected.passed}, got ${json.passed}`);
      if (json.failed !== scenario.expected.failed)
        throw new Error(`${label} failed should be ${scenario.expected.failed}, got ${json.failed}`);
      if (json.skipped !== scenario.expected.skipped)
        throw new Error(`${label} skipped should be ${scenario.expected.skipped}, got ${json.skipped}`);
      const expectedSuiteErrors = scenario.expected.suiteErrors ?? 0;
      if (json.suiteErrors !== expectedSuiteErrors)
        throw new Error(`${label} suiteErrors should be ${expectedSuiteErrors}, got ${json.suiteErrors}`);
      // A collection abort discards the file, so the tests registered before
      // the throwing describe must not be counted as run either. Without
      // this the retained registrations of the "collected first" shape pass
      // undetected.
      const expectedTotalTests =
        scenario.expected.totalTests ??
        scenario.expected.passed + scenario.expected.failed + scenario.expected.skipped;
      if (json.totalTests !== expectedTotalTests)
        throw new Error(`${label} totalTests should be ${expectedTotalTests}, got ${json.totalTests}`);
      const failedTests = json.files?.[0]?.failedTests;
      // failedTests stays the human-visible detail channel for BOTH
      // failed tests and suite errors, so it carries one entry each.
      const expectedDetails = scenario.expected.failed + expectedSuiteErrors;
      if (!Array.isArray(failedTests) || failedTests.length !== expectedDetails)
        throw new Error(`${label} should report ${expectedDetails} failedTests entries, got: ${JSON.stringify(failedTests)}`);
    } finally {
      clean(tmp);
    }
  }
  }

  // The worker-merge path aggregates counts differently from the single-file
  // path, so pin the describe-error accounting there too: the throwing file
  // must flip its own ok and the top-level ok while the clean sibling file
  // stays ok, and the merged `failed` must carry the registration error.
  {
    const label = "TestRunner --output=json --jobs when a describe block throws";
    console.log("TestRunner: --output=json counts a throwing describe under --jobs...");
    const tmp = makeTmp();
    try {
      const bad = join(tmp, "test-describe-throws.js");
      const good = join(tmp, "test-describe-clean.js");
      writeFileSync(bad, [
        'describe("boom", () => { throw new Error("registration exploded"); });',
        'describe("ok", () => { test("passes", () => { expect(1).toBe(1); }); });',
        "",
      ].join("\n"));
      writeFileSync(good, 'describe("clean", () => { test("passes", () => { expect(2).toBe(2); }); });\n');

      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), bad, good, "--jobs=2", "--no-progress", "--output=json"],
        { stdout: "pipe", stderr: "pipe" },
      );
      if (proc.exitCode === 0)
        throw new Error(`${label} should exit non-zero because a describe block threw, got 0`);

      const stdout = proc.stdout.toString();
      let json: any;
      try {
        json = JSON.parse(stdout);
      } catch {
        throw new Error(`${label} should produce parseable JSON on stdout, got: ${stdout.slice(0, 200)}`);
      }

      if (json.ok !== false) throw new Error(`${label} ok should be false, got ${json.ok}`);
      if (json.failed !== 0) throw new Error(`${label} merged failed should be 0, got ${json.failed}`);
      if (json.suiteErrors !== 1) throw new Error(`${label} merged suiteErrors should be 1, got ${json.suiteErrors}`);
      // Only the clean sibling contributes a pass: collection aborted for
      // the throwing file, so its own passing suite never ran either.
      if (json.passed !== 1) throw new Error(`${label} merged passed should be 1, got ${json.passed}`);

      const badResult = json.files?.find((f: any) => String(f.fileName).endsWith("test-describe-throws.js"));
      const goodResult = json.files?.find((f: any) => String(f.fileName).endsWith("test-describe-clean.js"));
      if (badResult?.ok !== false)
        throw new Error(`${label} the throwing file should report ok=false, got ${badResult?.ok}`);
      if (badResult?.suiteErrors !== 1)
        throw new Error(`${label} the throwing file should report suiteErrors=1, got ${badResult?.suiteErrors}`);
      if (badResult?.passed !== 0)
        throw new Error(`${label} the throwing file should run no tests at all, got passed=${badResult?.passed}`);
      // Same guard as the single-file scenarios: a retained registration
      // would surface here as a non-zero total for the discarded file.
      if (badResult?.totalTests !== 0)
        throw new Error(`${label} the throwing file should report totalTests=0, got ${badResult?.totalTests}`);
      if (goodResult?.passed !== 1)
        throw new Error(`${label} the clean sibling file should keep its pass, got ${goodResult?.passed}`);
      if (!badResult?.failedTests?.some((t: string) => t.includes('Describe "boom"')))
        throw new Error(`${label} should keep the describe error visible in failedTests, got: ${JSON.stringify(badResult?.failedTests)}`);
      if (goodResult?.ok !== true)
        throw new Error(`${label} the clean sibling file should stay ok, got ${goodResult?.ok}`);
    } finally {
      clean(tmp);
    }
  }

  // Body-execution guard. A failed beforeEach produces IDENTICAL counts
  // whether or not the body runs (the test fails either way), so counts
  // cannot detect a regression here -- only the body's side effects can.
  // Vitest and bun both skip the body; running it executes user code
  // against a fixture the hook failed to build.
  {
    const label = "TestRunner beforeEach failure skips the test body";
    console.log("TestRunner: a failed beforeEach does not run the test body...");
    const tmp = makeTmp();
    try {
      const file = join(tmp, "test-beforeeach-body.js");
      writeFileSync(file, [
        'describe("suite", () => {',
        '  beforeEach(() => { console.log("RAN:beforeEach"); throw new Error("beforeEach exploded"); });',
        '  test("t1", () => { console.log("RAN:body1"); expect(1).toBe(1); });',
        '  test("t2", () => { console.log("RAN:body2"); expect(2).toBe(2); });',
        "});",
        "",
      ].join("\n"));

      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), file, "--no-progress"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const all = proc.stdout.toString() + proc.stderr.toString();
      if (!all.includes("RAN:beforeEach"))
        throw new Error(`${label} should still run the beforeEach hook, got: ${all.slice(0, 300)}`);
      if (all.includes("RAN:body1") || all.includes("RAN:body2"))
        throw new Error(`${label} must NOT execute the test body after the hook failed, got: ${all.slice(0, 300)}`);
      if (proc.exitCode === 0)
        throw new Error(`${label} should exit non-zero, got 0`);

      // The skipped body writes no detail line of its own, so the entry is
      // built from the fallback. Without the hook's message carried into it,
      // the JSON payload names the failed test and never says why.
      const jsonProc = Bun.spawnSync(
        [resolve(TESTRUNNER), file, "--no-progress", "--output=json"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const json = JSON.parse(jsonProc.stdout.toString());
      const details: string[] = json.files?.[0]?.failedTests ?? [];
      if (details.length !== 2)
        throw new Error(`${label} should report both tests as failed, got: ${JSON.stringify(details)}`);
      for (const detail of details)
        if (!detail.includes("beforeEach exploded"))
          throw new Error(
            `${label} failedTests entry must carry the hook failure message, got: ${JSON.stringify(details)}`,
          );
    } finally {
      clean(tmp);
    }
  }

  // Uncatchable-limit teardown guard. afterEach / onTestFinished are GUEST code:
  // on an ordinary failure they MUST run (fixtures still need tearing down), but
  // once a hard memory limit has fired the guest may not execute past it. The
  // per-test finally distinguishes the two through the in-flight exception, so
  // pin BOTH directions here. Each test prints "RAN:body" before its outcome and
  // "RAN:afterEach" from the hook; the body marker proves stdout was captured up
  // to the abort, so an ABSENT afterEach marker means the hook was skipped, not
  // merely buffered away.
  {
    const label = "TestRunner afterEach vs uncatchable limit";

    // (a) Ordinary failing test: afterEach still runs.
    console.log("TestRunner: afterEach runs after an ordinary test failure...");
    {
      const tmp = makeTmp();
      try {
        const file = join(tmp, "afterEach-normal.test.js");
        writeFileSync(file, [
          'describe("suite", () => {',
          '  afterEach(() => { console.log("RAN:afterEach"); });',
          '  test("t", () => { console.log("RAN:body"); expect(1).toBe(2); });',
          "});",
          "",
        ].join("\n"));

        const proc = Bun.spawnSync(
          [resolve(TESTRUNNER), file, "--no-progress"],
          { stdout: "pipe", stderr: "pipe" },
        );
        const all = proc.stdout.toString() + proc.stderr.toString();
        if (!all.includes("RAN:body"))
          throw new Error(`${label} (normal) should run the test body, got: ${all.slice(0, 300)}`);
        if (!all.includes("RAN:afterEach"))
          throw new Error(`${label} (normal) must run afterEach on an ordinary failure, got: ${all.slice(0, 300)}`);
        if (proc.exitCode === 0)
          throw new Error(`${label} (normal) should exit non-zero for the failing test, got 0`);
      } finally {
        clean(tmp);
      }
    }

    // (b) A test that trips --max-memory once: the refusal is a
    // catchable RangeError at the next back edge or call (ADR 0185), an
    // ordinary failure of the test, so afterEach still runs.
    console.log("TestRunner: afterEach runs after a memory refusal fails the test...");
    {
      const tmp = makeTmp();
      try {
        const file = join(tmp, "afterEach-refusal.test.js");
        writeFileSync(file, [
          'describe("suite", () => {',
          '  afterEach(() => { console.log("RAN:afterEach"); });',
          '  test("t", () => { console.log("RAN:body"); const a = new Array(10000000).fill(0); expect(a.length).toBe(10000000); });',
          "});",
          "",
        ].join("\n"));

        const proc = Bun.spawnSync(
          [resolve(TESTRUNNER), file, "--no-progress", "--max-memory=67108864"],
          { stdout: "pipe", stderr: "pipe" },
        );
        const all = proc.stdout.toString() + proc.stderr.toString();
        if (!all.includes("RAN:body"))
          throw new Error(`${label} (refusal) should run the body up to the refusal, got: ${all.slice(0, 400)}`);
        if (!/exceeds the configured memory limit/.test(all))
          throw new Error(`${label} (refusal) should fail the test with the memory refusal, got: ${all.slice(0, 400)}`);
        if (!all.includes("RAN:afterEach"))
          throw new Error(`${label} (refusal) must run afterEach after a catchable refusal, got: ${all.slice(0, 400)}`);
        if (proc.exitCode === 0)
          throw new Error(`${label} (refusal) should exit non-zero for the failed test, got 0`);
      } finally {
        clean(tmp);
      }
    }

    // (c) A test that catches every refusal and keeps what it allocated: after
    // eight refusals that free nothing the limit ends the run past every
    // handler (MemoryLimitError, "Live heap of N bytes exceeds the memory
    // limit", or, when the refusals were reservations', "An allocation of N
    // bytes does not fit under the memory limit"), so the guest hook does not
    // run.
    console.log("TestRunner: afterEach is skipped when the memory limit ends the run...");
    {
      const tmp = makeTmp();
      try {
        const file = join(tmp, "afterEach-memory.test.js");
        writeFileSync(file, [
          'describe("suite", () => {',
          '  afterEach(() => { console.log("RAN:afterEach"); });',
          '  test("t", () => {',
          '    console.log("RAN:body");',
          "    const keep = [];",
          "    for (const _ of Array(100000).keys()) {",
          '      try { for (const j of Array(1000).keys()) keep.push({ j, s: "x" + j }); } catch (e) {}',
          "    }",
          "  });",
          "});",
          "",
        ].join("\n"));

        const proc = Bun.spawnSync(
          [resolve(TESTRUNNER), file, "--no-progress", "--max-memory=16777216"],
          { stdout: "pipe", stderr: "pipe", timeout: 120_000 },
        );
        const all = proc.stdout.toString() + proc.stderr.toString();
        if (!all.includes("RAN:body"))
          throw new Error(`${label} (memory) should run the body up to the abort, got: ${all.slice(0, 400)}`);
        if (!/exceeds the memory limit|does not fit under the memory limit/.test(all))
          throw new Error(`${label} (memory) should abort on the memory limit, got: ${all.slice(0, 400)}`);
        if (all.includes("RAN:afterEach"))
          throw new Error(`${label} (memory) must NOT run afterEach after the limit ended the run, got: ${all.slice(0, 400)}`);
        if (proc.exitCode === 0)
          throw new Error(`${label} (memory) should abort with a non-zero exit, got 0`);
      } finally {
        clean(tmp);
      }
    }
  }

  // The worker-merge path aggregates counts separately from the single-file
  // path, so pin the hook-failure accounting there too: the file with the
  // throwing beforeAll must flip its own ok and the top-level ok, while the
  // clean sibling file stays ok and the merged `failed` carries the hook.
  {
    const label = "TestRunner --output=json --jobs when a beforeAll hook throws";
    console.log("TestRunner: --output=json counts a throwing beforeAll under --jobs...");
    const tmp = makeTmp();
    try {
      const bad = join(tmp, "test-hook-throws.js");
      const good = join(tmp, "test-hook-clean.js");
      writeFileSync(bad, [
        'describe("suite", () => {',
        '  beforeAll(() => { throw new Error("beforeAll exploded"); });',
        '  test("t1", () => { expect(1).toBe(1); });',
        "});",
        "",
      ].join("\n"));
      writeFileSync(good, 'describe("clean", () => { test("passes", () => { expect(2).toBe(2); }); });\n');

      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), bad, good, "--jobs=2", "--no-progress", "--output=json"],
        { stdout: "pipe", stderr: "pipe" },
      );
      if (proc.exitCode === 0)
        throw new Error(`${label} should exit non-zero because a beforeAll hook threw, got 0`);

      const stdout = proc.stdout.toString();
      let json: any;
      try {
        json = JSON.parse(stdout);
      } catch {
        throw new Error(`${label} should produce parseable JSON on stdout, got: ${stdout.slice(0, 200)}`);
      }

      if (json.ok !== false) throw new Error(`${label} ok should be false, got ${json.ok}`);
      if (json.failed !== 0) throw new Error(`${label} merged failed should be 0, got ${json.failed}`);
      if (json.suiteErrors !== 1) throw new Error(`${label} merged suiteErrors should be 1, got ${json.suiteErrors}`);
      if (json.skipped !== 1) throw new Error(`${label} merged skipped should be 1, got ${json.skipped}`);

      const badResult = json.files?.find((f: any) => String(f.fileName).endsWith("test-hook-throws.js"));
      const goodResult = json.files?.find((f: any) => String(f.fileName).endsWith("test-hook-clean.js"));
      if (badResult?.ok !== false)
        throw new Error(`${label} the hook-failing file should report ok=false, got ${badResult?.ok}`);
      if (badResult?.suiteErrors !== 1)
        throw new Error(`${label} the hook-failing file should report suiteErrors=1, got ${badResult?.suiteErrors}`);
      if (badResult?.skipped !== 1)
        throw new Error(`${label} the hook-failing file's test should report as skipped, got ${badResult?.skipped}`);
      if (!badResult?.failedTests?.some((t: string) => t.includes('Hook "beforeAll"')))
        throw new Error(`${label} should keep the hook error visible in failedTests, got: ${JSON.stringify(badResult?.failedTests)}`);
      if (goodResult?.ok !== true)
        throw new Error(`${label} the clean sibling file should stay ok, got ${goodResult?.ok}`);
    } finally {
      clean(tmp);
    }
  }

  // A suite error never enters `failed`, so a bail keyed on `failed` alone
  // walks straight past a file that already died. Both the sequential loop
  // and the worker pool have to stop, and the human summary must not call
  // the run green.
  {
    const label = "TestRunner --exit-on-first-failure on a suite error";
    console.log("TestRunner: --exit-on-first-failure stops on a suite error...");
    const tmp = makeTmp();
    try {
      // "a-" sorts first so the failing file is the one the runner reaches
      // first on both paths.
      const failing = join(tmp, "a-suite-error.test.js");
      writeFileSync(failing, [
        'describe("suite", () => {',
        '  beforeAll(() => { throw new Error("beforeAll exploded"); });',
        '  test("t1", () => { expect(1).toBe(1); });',
        "});",
        "",
      ].join("\n"));

      // Slow enough that a second worker cannot drain the whole queue in the
      // window before the first file's failure cancels it.
      const laterFiles: string[] = [];
      for (const index of [1, 2, 3, 4, 5]) {
        const later = join(tmp, `b-later-${index}.test.js`);
        writeFileSync(later, [
          `test("later ${index}", () => {`,
          // Array methods, not a traditional for loop: those need
          // --compat-traditional-for-loop and would fail the file for the
          // wrong reason.
          "  const total = Array.from({ length: 200000 }, (_, i) => i)",
          "    .reduce((sum, value) => sum + value, 0);",
          `  console.log("RAN:later-${index}");`,
          "  expect(total > 0).toBe(true);",
          "});",
          "",
        ].join("\n"));
        laterFiles.push(later);
      }

      // Sequential: the loop must break before the next file is opened.
      const sequential = Bun.spawnSync(
        [resolve(TESTRUNNER), failing, ...laterFiles, "--jobs=1", "--no-progress",
          "--exit-on-first-failure"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const sequentialOut = sequential.stdout.toString() + sequential.stderr.toString();
      if (sequential.exitCode === 0)
        throw new Error(`${label} sequential should exit non-zero, got 0`);
      for (const index of [1, 2, 3, 4, 5])
        if (sequentialOut.includes(`RAN:later-${index}`))
          throw new Error(
            `${label} sequential kept running files after the suite error: ${sequentialOut.slice(0, 400)}`,
          );
      // The summary must not claim the run passed when only a suite errored.
      if (sequentialOut.includes("All tests passed"))
        throw new Error(`${label} printed the all-passed summary for a suite error: ${sequentialOut.slice(0, 400)}`);

      // Parallel: the pool must cancel the queue, so at least one queued file
      // never runs and never appears as a synthesised failure.
      const parallel = Bun.spawnSync(
        [resolve(TESTRUNNER), failing, ...laterFiles, "--jobs=2", "--no-progress",
          "--exit-on-first-failure", "--output=json"],
        { stdout: "pipe", stderr: "pipe" },
      );
      if (parallel.exitCode === 0)
        throw new Error(`${label} parallel should exit non-zero, got 0`);
      const parallelJson = JSON.parse(parallel.stdout.toString());
      if (parallelJson.ok !== false)
        throw new Error(`${label} parallel ok should be false, got ${parallelJson.ok}`);
      if (!Array.isArray(parallelJson.files) || parallelJson.files.length >= 6)
        throw new Error(
          `${label} parallel ran every queued file instead of bailing, got ${parallelJson.files?.length} file results`,
        );
      // Cancelled files are omitted, not reported as failures of their own.
      if (parallelJson.failed !== 0)
        throw new Error(
          `${label} parallel should not synthesise failures for cancelled files, got failed=${parallelJson.failed}`,
        );
      if (parallelJson.suiteErrors !== 1)
        throw new Error(`${label} parallel suiteErrors should be 1, got ${parallelJson.suiteErrors}`);
    } finally {
      clean(tmp);
    }
  }
});

await section("TestRunner: an unhandled promise rejection fails whatever left it...", async () => {
  const tmp = makeTmp();
  try {
    const kinds = join(tmp, "kinds.test.js");
    writeFileSync(
      kinds,
      [
        'describe("describe body", () => {',
        '  Promise.reject(new Error("describe rejection"));',
        '  test("still runs", () => { expect(1).toBe(1); });',
        "});",
        'describe("tests", () => {',
        '  afterEach(() => { globalThis.afterEachRan = true; });',
        '  test("leaves a rejection", () => { Promise.reject(new Error("test rejection")); });',
        '  test("unawaited async throw", () => { (async () => { throw new TypeError("async throw"); })(); });',
        '  test("handles it later", async () => { const rejected = Promise.reject(new Error("handled")); await null; await rejected.catch(() => {}); });',
        '  test("asserts on it", async () => { await expect(Promise.reject(new Error("asserted"))).rejects.toThrow("asserted"); });',
        '  test("is not blamed for its neighbours", () => { expect(globalThis.afterEachRan).toBe(true); });',
        "});",
        'describe("hooks", () => {',
        '  beforeAll(() => { Promise.reject(new Error("hook rejection")); });',
        '  test("is skipped", () => { expect(1).toBe(1); });',
        "});",
        "",
      ].join("\n"),
    );
    const topLevel = join(tmp, "top-level.test.js");
    writeFileSync(
      topLevel,
      [
        'Promise.reject(new Error("top-level rejection"));',
        'describe("suite", () => { test("never runs", () => { expect(1).toBe(1); }); });',
        "",
      ].join("\n"),
    );
    const throwingHooks = join(tmp, "throwing-hooks");
    mkdirSync(throwingHooks);
    writeFileSync(
      join(throwingHooks, "a-first.test.js"),
      [
        'describe("throws before", () => {',
        '  beforeAll(() => { Promise.reject(new Error("left by beforeAll")); throw new Error("beforeAll throws"); });',
        '  test("is skipped", () => { expect(1).toBe(1); });',
        "});",
        'describe("is not blamed", () => { test("passes", () => { expect(1).toBe(1); }); });',
        'describe("throws after", () => {',
        '  afterAll(() => { Promise.reject(new Error("left by afterAll")); throw new Error("afterAll throws"); });',
        '  test("passes", () => { expect(1).toBe(1); });',
        "});",
        "",
      ].join("\n"),
    );
    const throwingJobs = join(tmp, "throwing-jobs.test.js");
    writeFileSync(
      throwingJobs,
      [
        'describe("describe body", () => {',
        '  queueMicrotask(() => { throw new Error("job from a describe body"); });',
        '  test("still runs", () => { expect(1).toBe(1); });',
        "});",
        'describe("hook", () => {',
        '  beforeEach(() => { queueMicrotask(() => { throw new Error("job from a hook"); }); return Promise.resolve(); });',
        '  test("fails with the hook", () => { expect(1).toBe(1); });',
        "});",
        'describe("later suite", () => { test("still runs", () => { expect(1).toBe(1); }); });',
        "",
      ].join("\n"),
    );
    writeFileSync(
      join(throwingHooks, "b-second.test.js"),
      'describe("next file", () => { test("is clean", () => { expect(1).toBe(1); }); });\n',
    );
    const run = (file: string, extraArgs: string[] = []): any => {
      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), "-P", file, "--no-progress", "--output=json", ...extraArgs],
        { stdout: "pipe", stderr: "pipe" },
      );
      if (proc.exitCode !== 1)
        throw new Error(`TestRunner should exit 1 for an unhandled rejection, got ${proc.exitCode}: ${proc.stderr.toString()}`);
      return JSON.parse(proc.stdout.toString());
    };
    const kindsFile = run(kinds).files[0];
    const failures = kindsFile.failedTests.join("\n");
    const expected = [
      "Unhandled promise rejection outside a test: Error: describe rejection",
      'Test "leaves a rejection" in suite "tests": unhandled promise rejection: Error: test rejection',
      'Test "unawaited async throw" in suite "tests": unhandled promise rejection: TypeError: async throw',
      'Hook "beforeAll" in suite "hooks" failed: Unhandled promise rejection: Error: hook rejection',
    ];
    for (const line of expected)
      if (!failures.includes(line))
        throw new Error(`TestRunner should report ${JSON.stringify(line)}, got:\n${failures}`);
    if (kindsFile.failedTests.length !== expected.length)
      throw new Error(`TestRunner should fail only what left a rejection, got:\n${failures}`);
    if (kindsFile.passed !== 4 || kindsFile.failed !== 2 || kindsFile.suiteErrors !== 2)
      throw new Error(`TestRunner should count 4 passed, 2 failed and 2 suite errors, got ${JSON.stringify({ passed: kindsFile.passed, failed: kindsFile.failed, suiteErrors: kindsFile.suiteErrors })}`);

    // What the file's own top level leaves rejected fails the file before
    // anything is collected, like a top-level throw.
    const topLevelFile = run(topLevel).files[0];
    if (!String(topLevelFile.errorMessage).includes("Error: top-level rejection") || topLevelFile.passed !== 0)
      throw new Error(`TestRunner should fail the file for a top-level rejection, got ${JSON.stringify({ errorMessage: topLevelFile.errorMessage, passed: topLevelFile.passed })}`);

    // A hook that throws still owns what it left rejected: neither the next
    // suite's tests nor the next file on the thread are blamed for it.
    const hookRun = run(throwingHooks, ["--jobs=1"]);
    const observed = hookRun.files.map((file: any) => ({
      file: String(file.fileName).replace(/\\/g, "/").split("/").pop(),
      ok: file.ok,
      passed: file.passed,
      failed: file.failed,
      failures: file.failedTests,
    }));
    const expectedHooks = [
      {
        file: "a-first.test.js",
        ok: false,
        passed: 2,
        failed: 0,
        failures: [
          'Hook "beforeAll" in suite "throws before" failed: Callback threw an exception: Error: beforeAll throws',
          'Hook "afterAll" in suite "throws after" failed: Callback threw an exception: Error: afterAll throws',
        ],
      },
      { file: "b-second.test.js", ok: true, passed: 1, failed: 0, failures: [] },
    ];
    if (JSON.stringify(observed) !== JSON.stringify(expectedHooks))
      throw new Error(`TestRunner should keep a throwing hook's rejection with the hook, got ${JSON.stringify(observed)}`);

    // A queued job that throws fails the unit that queued it; the rest of
    // the file still runs.
    const jobsFile = run(throwingJobs).files[0];
    const jobFailures = jobsFile.failedTests.join("\n");
    if (jobsFile.passed !== 2 || jobsFile.failed !== 1 || jobsFile.suiteErrors !== 1 ||
        !jobFailures.includes("Uncaught exception outside a test: Error: job from a describe body") ||
        !jobFailures.includes("job from a hook"))
      throw new Error(`TestRunner should fail only the unit whose queued job threw, got ${JSON.stringify({ passed: jobsFile.passed, failed: jobsFile.failed, suiteErrors: jobsFile.suiteErrors, failures: jobsFile.failedTests, errorMessage: jobsFile.errorMessage })}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: work the tests leave pending runs, and a rejection it leaves fails the file...", async () => {
  // runTests runs after the file. Work left pending once it returns, here by
  // afterAll, still runs before the file ends, and a rejection that work
  // leaves fails the file.
  const tmp = makeTmp();
  try {
    const file = join(tmp, "late.test.js");
    writeFileSync(
      file,
      [
        'test("leaves a timer", () => { setTimeout(() => console.log("TIMER " + "AFTER TEST"), 5); });',
        "afterAll(() => {",
        '  setTimeout(() => console.log("TIMER " + "AFTER ALL"), 5);',
        '  setTimeout(() => { Promise.reject(new Error("late rejection")); }, 10);',
        "});",
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), "-P", file, "--no-progress"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const out = proc.stdout.toString() + proc.stderr.toString();
    for (const line of ["TIMER AFTER TEST", "TIMER AFTER ALL"])
      if (!containsLine(out, line))
        throw new Error(`TestRunner should run ${JSON.stringify(line)}, got:\n${out}`);
    if (proc.exitCode !== 1 || !out.includes("late.test.js: Error: late rejection"))
      throw new Error(`TestRunner should fail the file for a late rejection, got exit ${proc.exitCode}:\n${out}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: an interval afterAll leaves does not run after the report, even beside a pending timer...", async () => {
  // The drain after the report runs the timers the tests left, not their
  // intervals: no test is left to take an interval callback's exception, so
  // one that threw there would be lost and the file would pass (ADR 0259).
  const tmp = makeTmp();
  try {
    const file = join(tmp, "late-interval.test.js");
    writeFileSync(
      file,
      [
        'test("body", () => { expect(true).toBe(true); });',
        "afterAll(() => {",
        '  setInterval(() => { console.log("INTERVAL " + "AFTER ALL"); throw new Error("interval error"); }, 1);',
        '  setTimeout(() => console.log("TIMEOUT " + "AFTER ALL"), 2);',
        "});",
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), "-P", file, "--no-progress"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (!containsLine(out, "TIMEOUT AFTER ALL"))
      throw new Error(`TestRunner should run the timeout afterAll leaves, got:\n${out}`);
    if (out.includes("INTERVAL AFTER ALL") || proc.exitCode !== 0)
      throw new Error(`TestRunner should not run the interval afterAll leaves, got exit ${proc.exitCode}:\n${out}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: a file that fails with work still queued does not reach the next file...", async () => {
  const tmp = makeTmp();
  try {
    // A queued job belongs to the engine that queued it. When a file ends
    // abnormally the job used to stay on the worker thread and run inside the
    // next file, against an engine that had been freed: an access violation
    // that aborted the whole run and named the innocent file. The jobs build
    // their message, so a code frame quoting the source cannot match it.
    const passingFile = 'describe("next file", () => { test("is clean", async () => { await null; expect(1 + 1).toBe(2); }); });\n';
    const cases: { name: string; first: string; args: string[]; error: string; firstPassed: number }[] = [
      {
        name: "file timeout",
        first: [
          'describe("slow", () => {',
          '  test("queues a job and then exceeds the file timeout", () => {',
          '    queueMicrotask(() => console.log("leaked " + "job ran"));',
          // Small arrays: a single huge one is refused on 32-bit targets.
          "    const until = Date.now() + 10000;",
          "    Array.from({ length: 10000 }).some(() => Array.from({ length: 1000 }).some(() => Date.now() > until));",
          "  });",
          "});",
          "",
        ].join("\n"),
        args: ["--timeout=300ms", "--test-timeout=0"],
        error: "file timed out after 300ms",
        firstPassed: 0,
      },
      {
        name: "top-level throw",
        first: [
          'queueMicrotask(() => console.log("leaked " + "job ran"));',
          'Promise.resolve().then(() => console.log("leaked " + "job ran"));',
          'throw new Error("top-level throw");',
          "",
        ].join("\n"),
        args: [],
        error: "Error: top-level throw",
        firstPassed: 0,
      },
      {
        // The file reaches its end, so nothing unwinds; the hook failed
        // before its job could run.
        name: "throwing hook",
        first: [
          'describe("hook", () => {',
          '  afterAll(() => { queueMicrotask(() => console.log("leaked " + "job ran")); throw new Error("afterAll throws"); });',
          '  test("passes", () => { expect(1).toBe(1); });',
          "});",
          "",
        ].join("\n"),
        args: [],
        error: "",
        firstPassed: 1,
      },
    ];
    for (const testCase of cases) {
      const dir = join(tmp, testCase.name.replace(/ /g, "-"));
      mkdirSync(dir);
      writeFileSync(join(dir, "a-first.test.js"), testCase.first);
      writeFileSync(join(dir, "b-second.test.js"), passingFile);
      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), "-P", dir, "--jobs=1", "--no-progress", "--output=json", ...testCase.args],
        { stdout: "pipe", stderr: "pipe", timeout: 60_000 },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      const label = `TestRunner (${testCase.name})`;
      if (proc.exitCode !== 1 || output.includes("Integrity fault"))
        throw new Error(`${label} should fail only the first file, got exit ${proc.exitCode}: ${output.slice(0, 600)}`);
      const files = JSON.parse(proc.stdout.toString()).files.map((file: any) => ({
        file: String(file.fileName).replace(/\\/g, "/").split("/").pop(),
        ok: file.ok,
        passed: file.passed,
        error: testCase.error !== "" && String(file.errorMessage ?? "").includes(testCase.error),
      }));
      const expected = [
        { file: "a-first.test.js", ok: false, passed: testCase.firstPassed, error: testCase.error !== "" },
        { file: "b-second.test.js", ok: true, passed: 1, error: false },
      ];
      if (JSON.stringify(files) !== JSON.stringify(expected))
        throw new Error(`${label} should report the first file's failure and run the next file, got ${JSON.stringify(files)}`);

      // The JSON reporter mutes the console, so only a plain run can show a
      // leaked job that ran without faulting.
      const plain = Bun.spawnSync(
        [resolve(TESTRUNNER), "-P", dir, "--jobs=1", "--no-progress", ...testCase.args],
        { stdout: "pipe", stderr: "pipe", timeout: 60_000 },
      );
      const plainOutput = plain.stdout.toString() + plain.stderr.toString();
      if (plain.exitCode !== 1 || /Integrity fault|leaked job ran/.test(plainOutput))
        throw new Error(`${label} should not run the first file's queued job, got exit ${plain.exitCode}: ${plainOutput.slice(-600)}`);
    }

    // The same holds inside one file: a sibling suite still runs after a
    // failed beforeAll, and is not handed the timer or the job it left.
    const siblings = join(tmp, "siblings.test.js");
    writeFileSync(
      siblings,
      [
        'describe("failed hook", () => {',
        "  beforeAll(() => {",
        '    setTimeout(() => console.log("leaked " + "timer ran"), 0);',
        '    queueMicrotask(() => console.log("leaked " + "job ran"));',
        '    throw new Error("beforeAll throws");',
        "  });",
        '  test("is skipped", () => { expect(1).toBe(1); });',
        "});",
        'describe("sibling suite", () => {',
        '  test("runs", async () => { await null; expect(1).toBe(1); console.log("sibling " + "suite ran"); });',
        "});",
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), "-P", siblings, "--no-progress"],
      { stdout: "pipe", stderr: "pipe", timeout: 60_000 },
    );
    const output = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 1 || !output.includes("beforeAll throws") || !output.includes("sibling suite ran") || /leaked (timer|job) ran/.test(output))
      throw new Error(`TestRunner should drop what a failed hook left pending, got exit ${proc.exitCode}: ${output.slice(-600)}`);

    // A hook fails the same way when its promise rejects or it leaves a
    // rejection behind, without throwing.
    const failedAsyncHooks: { name: string; hook: string; error: string }[] = [
      { name: "rejected", hook: 'async () => { TIMER; throw new Error("beforeAll rejects"); }', error: "beforeAll rejects" },
      { name: "unhandled", hook: '() => { TIMER; Promise.reject(new Error("beforeAll leaves a rejection")); }', error: "beforeAll leaves a rejection" },
      // A failed expect records the failure and returns.
      { name: "asserting", hook: '() => { TIMER; expect("hook value").toBe("expected"); }', error: 'Hook "beforeAll" in suite "failed hook" failed' },
    ];
    for (const failedHook of failedAsyncHooks) {
      const file = join(tmp, `async-hook-${failedHook.name}.test.js`);
      writeFileSync(
        file,
        [
          'describe("failed hook", () => {',
          `  beforeAll(${failedHook.hook.replace("TIMER", 'setTimeout(() => console.log("leaked " + "timer ran"), 0)')});`,
          '  test("is skipped", () => { expect(1).toBe(1); });',
          "});",
          'describe("sibling suite", () => {',
          '  test("runs", async () => {',
          "    await new Promise((resolve) => setTimeout(resolve, 30));",
          "    expect(1).toBe(1);",
          '    console.log("sibling " + "suite ran");',
          "  });",
          "});",
          "",
        ].join("\n"),
      );
      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), "-P", file, "--no-progress"],
        { stdout: "pipe", stderr: "pipe", timeout: 60_000 },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode !== 1 || !output.includes(failedHook.error) || !output.includes("sibling suite ran") || /leaked timer ran/.test(output))
        throw new Error(`TestRunner (${failedHook.name} hook) should drop the timer a failed async hook left, got exit ${proc.exitCode}: ${output.slice(-600)}`);
    }

    // Only the hook that failed loses its timer: one that succeeds after it
    // keeps the timer it scheduled, which runs at the end of the next test.
    const keptTimer = join(tmp, "kept-timer.test.js");
    writeFileSync(
      keptTimer,
      [
        'describe("hooks", () => {',
        '  beforeEach(() => { setTimeout(() => console.log("leaked " + "timer ran"), 0); expect("hook value").toBe("expected"); });',
        '  beforeEach(() => { setTimeout(() => console.log("kept " + "timer ran"), 0); });',
        '  test("runs", async () => {',
        "    await new Promise((resolve) => setTimeout(resolve, 30));",
        "  });",
        "});",
        "",
      ].join("\n"),
    );
    const keptProc = Bun.spawnSync(
      [resolve(TESTRUNNER), "-P", keptTimer, "--no-progress"],
      { stdout: "pipe", stderr: "pipe", timeout: 60_000 },
    );
    const keptOutput = keptProc.stdout.toString() + keptProc.stderr.toString();
    if (keptProc.exitCode !== 1 || !keptOutput.includes("kept timer ran") || /leaked timer ran/.test(keptOutput))
      throw new Error(`TestRunner should drop only the failed hook's timer, got exit ${keptProc.exitCode}: ${keptOutput.slice(-600)}`);

    // A describe body whose queued job throws fails the file, and the tests
    // still run. The first of them pumps timers, and must not be handed the
    // one the describe body left.
    const collection = join(tmp, "collection.test.js");
    writeFileSync(
      collection,
      [
        'describe("collection", () => {',
        '  setTimeout(() => console.log("leaked " + "timer ran"), 0);',
        '  queueMicrotask(() => { throw new Error("job from a describe body"); });',
        '  queueMicrotask(() => console.log("leaked " + "job ran"));',
        '  test("runs", async () => {',
        "    await new Promise((resolve) => setTimeout(resolve, 30));",
        "    expect(1).toBe(1);",
        '    console.log("first " + "test ran");',
        "  });",
        "});",
        "",
      ].join("\n"),
    );
    const collectionProc = Bun.spawnSync(
      [resolve(TESTRUNNER), "-P", collection, "--no-progress"],
      { stdout: "pipe", stderr: "pipe", timeout: 60_000 },
    );
    const collectionOutput = collectionProc.stdout.toString() + collectionProc.stderr.toString();
    if (collectionProc.exitCode !== 1 || !collectionOutput.includes("Uncaught exception outside a test: Error: job from a describe body") || !collectionOutput.includes("first test ran") || /leaked (timer|job) ran/.test(collectionOutput))
      throw new Error(`TestRunner should drop what a describe body left pending when its job throws, got exit ${collectionProc.exitCode}: ${collectionOutput.slice(-600)}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: --output=json keeps stdout clean when script logs to console...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "test-with-log.js");
    writeFileSync(
      file,
      [
        'console.log("THIS WOULD LEAK");',
        'console.error("THIS TOO");',
        'test("ok", () => { expect(1).toBe(1); });',
        "",
      ].join("\n"),
    );

    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), file, "--no-progress", "--output=json"],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0) throw new Error(`TestRunner --output=json with console output exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const stdout = proc.stdout.toString();
    if (stdout.includes("THIS WOULD LEAK") || stdout.includes("THIS TOO"))
      throw new Error(`TestRunner --output=json should suppress test-script console output, got: ${stdout.slice(0, 200)}`);
    const json = JSON.parse(stdout);
    if (json.ok !== true) throw new Error(`TestRunner --output=json with console output ok should be true, got ${json.ok}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: --output=json keeps stdout clean when --coverage is enabled...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "test-coverage.js");
    writeFileSync(file, 'test("ok", () => { expect(1 + 1).toBe(2); });\n');

    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), file, "--no-progress", "--output=json", "--coverage"],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0) throw new Error(`TestRunner --output=json --coverage exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const stdout = proc.stdout.toString();
    if (stdout.includes("Coverage Summary"))
      throw new Error(`TestRunner --output=json should suppress coverage summary on stdout, got: ${stdout.slice(0, 200)}`);
    const json = JSON.parse(stdout);
    if (json.ok !== true) throw new Error(`TestRunner --output=json --coverage ok should be true, got ${json.ok}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: --output=compact-json omits build, memory, stdout, stderr...", async () => {
  const tmp = makeTmp();
  try {
    const first = join(tmp, "test-compact-a.js");
    const second = join(tmp, "test-compact-b.js");
    writeFileSync(
      first,
      [
        'describe("a", () => {',
        '  test("passes a", () => { expect(1 + 1).toBe(2); });',
        "});",
        "",
      ].join("\n"),
    );
    writeFileSync(
      second,
      [
        'describe("b", () => {',
        '  test("passes b", () => { expect(2 + 2).toBe(4); });',
        "});",
        "",
      ].join("\n"),
    );

    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), first, second, "--no-progress", "--jobs=2", "--output=compact-json"],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0) throw new Error(`TestRunner --output=compact-json exited ${proc.exitCode}: ${proc.stderr.toString()}`);

    const stdout = proc.stdout.toString();
    if (stdout.includes("Test Results"))
      throw new Error(`TestRunner --output=compact-json should suppress human-readable summary, got: ${stdout}`);
    const json = JSON.parse(stdout);
    if ("build" in json) throw new Error("TestRunner --output=compact-json should omit top-level build");
    if ("memory" in json) throw new Error("TestRunner --output=compact-json should omit top-level memory");
    if ("stdout" in json) throw new Error("TestRunner --output=compact-json should omit top-level stdout");
    if ("stderr" in json) throw new Error("TestRunner --output=compact-json should omit top-level stderr");
    if (json.ok !== true) throw new Error(`TestRunner --output=compact-json ok should be true, got ${json.ok}`);
    if (json.totalFiles !== 2) throw new Error(`TestRunner --output=compact-json totalFiles should be 2, got ${json.totalFiles}`);
    if (json.passed !== 2 || json.failed !== 0)
      throw new Error(`TestRunner --output=compact-json pass/fail mismatch: ${json.passed}/${json.failed}`);
    if (typeof json.timing?.total_ns !== "number")
      throw new Error("TestRunner --output=compact-json timing should be present");
    if (typeof json.workers?.used !== "number")
      throw new Error("TestRunner --output=compact-json workers should be present");
    if (!Array.isArray(json.files) || json.files.length !== 2)
      throw new Error("TestRunner --output=compact-json files should have two entries");
    for (const [idx, file] of (json.files as any[]).entries()) {
      if ("memory" in file) throw new Error(`TestRunner --output=compact-json files[${idx}] memory should be omitted`);
      if ("stdout" in file) throw new Error(`TestRunner --output=compact-json files[${idx}] stdout should be omitted`);
      if ("stderr" in file) throw new Error(`TestRunner --output=compact-json files[${idx}] stderr should be omitted`);
      if (typeof file.fileName !== "string")
        throw new Error(`TestRunner --output=compact-json files[${idx}] fileName should be present`);
      if (typeof file.timing?.total_ns !== "number")
        throw new Error(`TestRunner --output=compact-json files[${idx}] timing should be present`);
      if (file.passed !== 1 || file.failed !== 0)
        throw new Error(`TestRunner --output=compact-json files[${idx}] pass/fail mismatch: ${JSON.stringify(file)}`);
    }
  } finally {
    clean(tmp);
  }
});

const JSON_ERROR_OUTPUT_FLAGS = ["--output=json", "--output=compact-json"] as const;
const JSON_ERROR_SPAWN_TIMEOUT_MS = 60_000;

// One failed file through the test runner: its exit status, the counts, files[0].error and its alias
// results[0].error against the expected object, errorMessage and failedTests.
function assertTestRunnerFileError(options: {
  cwd: string;
  fileArg: string;
  expectedFailedTestPrefix?: string;
  extraArgs?: string[];
  outputFlag: string;
  label: string;
  expectedError: unknown;
  expectedErrorSource?: string;
  expectedErrorMessage?: string;
}) {
  const { cwd, fileArg, extraArgs = [], outputFlag, label, expectedError, expectedErrorMessage } = options;
  const failedTestPrefix = options.expectedFailedTestPrefix ?? fileArg;
  const expectedSource = options.expectedErrorSource ?? "expected";
  const trProc = Bun.spawnSync(
    [resolve(TESTRUNNER), ...extraArgs, fileArg, "--no-progress", outputFlag],
    { cwd, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
  );
  if (trProc.exitCode === 0 || trProc.exitCode === null)
    throw new Error(`TestRunner (${label}, ${outputFlag}) should exit non-zero, got ${trProc.exitCode}`);

  const trJson = JSON.parse(trProc.stdout.toString());
  const trEntry = trJson.files?.[0];
  const trResult = trJson.results?.[0];

  if (trJson.ok !== false || trJson.failed !== 1 || trJson.totalTests !== 1)
    throw new Error(`TestRunner (${label}, ${outputFlag}) unexpected counts: ${JSON.stringify(trJson)}`);
  if (JSON.stringify(trEntry?.error) !== JSON.stringify(expectedError))
    throw new Error(
      `TestRunner (${label}, ${outputFlag}) error mismatch: ` +
        `testrunner=${JSON.stringify(trEntry?.error)} ${expectedSource}=${JSON.stringify(expectedError)}`,
    );
  if (JSON.stringify(trResult?.error) !== JSON.stringify(expectedError))
    throw new Error(
      `TestRunner (${label}, ${outputFlag}) results[0].error mismatch: ` +
        `testrunner=${JSON.stringify(trResult?.error)} ${expectedSource}=${JSON.stringify(expectedError)}`,
    );
  if (expectedErrorMessage !== undefined) {
    if (trEntry?.errorMessage !== expectedErrorMessage)
      throw new Error(
        `TestRunner (${label}, ${outputFlag}) unexpected errorMessage: got ${JSON.stringify(trEntry?.errorMessage)}, expected ${JSON.stringify(expectedErrorMessage)}`,
      );
  } else if (typeof trEntry?.errorMessage !== "string" || trEntry.errorMessage.length === 0) {
    throw new Error(`TestRunner (${label}, ${outputFlag}) missing errorMessage: ${JSON.stringify(trEntry)}`);
  }
  if (!Array.isArray(trEntry?.failedTests) || trEntry.failedTests.length !== 1 ||
      trEntry.failedTests[0] !== `${failedTestPrefix}: ${trEntry.errorMessage}`)
    throw new Error(`TestRunner (${label}, ${outputFlag}) unexpected failedTests: ${JSON.stringify(trEntry?.failedTests)}`);

  return { trJson, trEntry, trResult };
}

// The same file through GocciaRunner and the test runner: the test runner's error object is GocciaRunner's.
function assertRunnerTestRunnerErrorParity(options: {
  cwd: string;
  fileArg: string;
  expectedFailedTestPrefix?: string;
  extraArgs?: string[];
  outputFlag: string;
  label: string;
  expectedErrorMessage?: string;
}) {
  const { cwd, fileArg, extraArgs = [], outputFlag, label } = options;
  const runnerProc = Bun.spawnSync(
    [resolve(RUNNER), ...extraArgs, fileArg, outputFlag],
    { cwd, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
  );
  if (runnerProc.exitCode === 0 || runnerProc.exitCode === null)
    throw new Error(`Runner (${label}, ${outputFlag}) should exit non-zero, got ${runnerProc.exitCode}`);

  const runnerJson = JSON.parse(runnerProc.stdout.toString());
  const runnerError = runnerJson.files?.[0]?.error;
  if (runnerJson.ok !== false || JSON.stringify(runnerJson.error) !== JSON.stringify(runnerError))
    throw new Error(
      `Runner (${label}, ${outputFlag}) unexpected error: top=${JSON.stringify(runnerJson.error)} file=${JSON.stringify(runnerError)}`,
    );

  const { trJson, trEntry, trResult } = assertTestRunnerFileError({
    cwd,
    fileArg,
    expectedFailedTestPrefix: options.expectedFailedTestPrefix,
    extraArgs,
    outputFlag,
    label,
    expectedError: runnerError,
    expectedErrorSource: "runner",
    expectedErrorMessage: options.expectedErrorMessage,
  });

  return { runnerJson, runnerError, trJson, trEntry, trResult };
}

await section("TestRunner: --output=json reports compile, load, and limit error type and position matching GocciaRunner...", async () => {
  const tmp = makeNativeTmp();
  try {
    const cases: Array<{
      name: string;
      relPath: string;
      source: string;
      extraArgs?: string[];
      expectedType: string;
      expectedMessage?: string;
      expectedLine: number | null;
      expectedColumn: number | null;
      expectedErrorMessage?: string;
    }> = [
      {
        name: "parser error",
        relPath: "parse-error.test.js",
        source: [
          'describe("d", () => { test("t", () => { expect(1).toBe(1); }); });',
          "const a = ;",
          "",
        ].join("\n"),
        expectedType: "SyntaxError",
        expectedLine: 2,
        expectedColumn: 11,
        expectedErrorMessage: "Expected expression",
      },
      {
        name: "compiler early error (two constructors)",
        relPath: "two-constructors.test.js",
        source: [
          'describe("d", () => { test("t", () => { expect(1).toBe(1); }); });',
          "class C {",
          "  constructor() {}",
          "  constructor() {}",
          "}",
          "",
        ].join("\n"),
        expectedType: "SyntaxError",
        expectedLine: 4,
        expectedColumn: 3,
        expectedErrorMessage: "A class may only have one constructor",
      },
      {
        name: "compiler early error (duplicate parameter)",
        relPath: "duplicate-param.test.js",
        source: [
          'describe("d", () => { test("t", () => { expect(1).toBe(1); }); });',
          "const f = (a, a) => a;",
          "",
        ].join("\n"),
        expectedType: "SyntaxError",
        expectedLine: 2,
        expectedColumn: 11,
        expectedErrorMessage: "Duplicate parameter name not allowed",
      },
      {
        name: "compiler early error (invalid assignment target)",
        relPath: "invalid-assignment.test.js",
        source: [
          'describe("d", () => { test("t", () => { expect(1).toBe(1); }); });',
          "1 = 2;",
          "",
        ].join("\n"),
        expectedType: "SyntaxError",
        expectedLine: 2,
        expectedColumn: 1,
        expectedErrorMessage: "Invalid assignment target",
      },
      {
        name: "subdirectory file",
        relPath: join("nested", "sub-parse.test.js"),
        source: "const a = ;\n",
        expectedType: "SyntaxError",
        expectedLine: 1,
        expectedColumn: 11,
        expectedErrorMessage: "Expected expression",
      },
      {
        name: "module parser error",
        relPath: "module-parse.test.js",
        source: [
          "export const x = 1;",
          "const a = ;",
          "",
        ].join("\n"),
        extraArgs: ["--source-type=module"],
        expectedType: "SyntaxError",
        expectedLine: 2,
        expectedColumn: 11,
        expectedErrorMessage: "Expected expression",
      },
      {
        name: "module compiler early error",
        relPath: "module-early.test.js",
        source: [
          "export class C {",
          "  constructor() {}",
          "  constructor() {}",
          "}",
          "",
        ].join("\n"),
        extraArgs: ["--source-type=module"],
        expectedType: "SyntaxError",
        expectedLine: 3,
        expectedColumn: 3,
        expectedErrorMessage: "SyntaxError: A class may only have one constructor",
      },
      {
        name: "non-ASCII file name",
        relPath: "café-parse.test.js",
        source: "const a = ;\n",
        expectedType: "SyntaxError",
        expectedLine: 1,
        expectedColumn: 11,
        expectedErrorMessage: "Expected expression",
      },
      {
        name: "thrown TypeError while loading",
        relPath: "load-throw.test.js",
        source: [
          "const helper = () => 1;",
          'throw new TypeError("boom");',
          "",
        ].join("\n"),
        expectedType: "TypeError",
        expectedMessage: "boom",
        expectedLine: 2,
        expectedColumn: 7,
        expectedErrorMessage: "TypeError: boom",
      },
      {
        name: "thrown object with a name and no message",
        relPath: "load-throw-name-only.test.js",
        source: 'throw { name: "OnlyName" };\n',
        expectedType: "OnlyName",
        expectedMessage: "",
        expectedLine: null,
        expectedColumn: null,
        expectedErrorMessage: "OnlyName",
      },
      {
        name: "top-level --timeout",
        relPath: "limit-top-timeout.test.js",
        source: "while (true) {}\n",
        extraArgs: ["--compat-while-loops", "--timeout=150"],
        expectedType: "TimeoutError",
        expectedMessage: "file timed out after 150ms",
        expectedLine: null,
        expectedColumn: null,
        expectedErrorMessage: "file timed out after 150ms",
      },
      {
        name: "top-level --max-instructions",
        relPath: "limit-top-instructions.test.js",
        source: "while (true) {}\n",
        extraArgs: ["--compat-while-loops", "--max-instructions=50000"],
        expectedType: "InstructionLimitError",
        expectedMessage: "Execution exceeded instruction limit of 50000",
        expectedLine: null,
        expectedColumn: null,
        expectedErrorMessage: "Error: Execution exceeded instruction limit of 50000",
      },
      {
        name: "top-level uncatchable --max-memory",
        relPath: "limit-top-memory.test.js",
        source: [
          "const keep = [];",
          "for (const _ of Array(100000).keys()) { try { keep.push(new Uint8Array(65536)); } catch (e) { break; } }",
          "for (const _ of Array(100).keys()) { try { new Uint8Array(1048576); } catch (e) {} }",
          "",
        ].join("\n"),
        extraArgs: ["--max-memory=16777216"],
        expectedType: "MemoryLimitError",
        expectedMessage: "An allocation of 1048576 bytes does not fit under the memory limit of 16777216 bytes",
        expectedLine: null,
        expectedColumn: null,
        expectedErrorMessage: "RangeError: An allocation of 1048576 bytes does not fit under the memory limit of 16777216 bytes",
      },
    ];

    mkdirSync(join(tmp, "nested"), { recursive: true });
    for (const c of cases) {
      writeFileSync(join(tmp, c.relPath), c.source);
    }

    for (const c of cases) {
      for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
        const { trEntry } = assertRunnerTestRunnerErrorParity({
          cwd: tmp,
          fileArg: c.relPath,
          extraArgs: c.extraArgs,
          outputFlag,
          label: c.name,
          expectedErrorMessage: c.expectedErrorMessage,
        });
        if (trEntry?.error?.type !== c.expectedType ||
            (c.expectedMessage !== undefined && trEntry?.error?.message !== c.expectedMessage) ||
            trEntry?.error?.line !== c.expectedLine ||
            trEntry?.error?.column !== c.expectedColumn ||
            trEntry?.error?.fileName !== c.relPath)
          throw new Error(
            `TestRunner (${c.name}, ${outputFlag}) error mismatch: got ${JSON.stringify(trEntry?.error)}, ` +
              `expected type=${c.expectedType} message=${c.expectedMessage ?? "(any)"} ` +
              `line=${c.expectedLine} col=${c.expectedColumn} fileName=${c.relPath}`,
          );
      }
    }

    // Limits hit in a test, a hook or a describe body, which GocciaRunner cannot run, produce the same structured
    // error object. A describe body runs while the file loads, so its errorMessage carries that phase's prefix.
    const suiteLimitCases: Array<{
      name: string;
      relPath: string;
      source: string;
      extraArgs: string[];
      expectedType: string;
      expectedMessage: string;
      expectedErrorMessage: string;
      minSuiteNanoseconds?: number;
    }> = [
      {
        name: "in-test --timeout",
        relPath: "limit-test-timeout.test.js",
        source: 'test("t", () => { while (true) {} });\n',
        extraArgs: ["--compat-while-loops", "--timeout=150"],
        expectedType: "TimeoutError",
        expectedMessage: "file timed out after 150ms",
        expectedErrorMessage: "file timed out after 150ms",
        minSuiteNanoseconds: 1_000_000,
      },
      {
        name: "in-test --max-instructions",
        relPath: "limit-test-instructions.test.js",
        source: 'test("t", () => { while (true) {} });\n',
        extraArgs: ["--compat-while-loops", "--max-instructions=50000"],
        expectedType: "InstructionLimitError",
        expectedMessage: "Execution exceeded instruction limit of 50000",
        expectedErrorMessage: "Execution exceeded instruction limit of 50000",
      },
      {
        name: "beforeAll --max-instructions",
        relPath: "limit-beforeall-instructions.test.js",
        source: 'beforeAll(() => { while (true) {} });\ntest("t", () => { expect(1).toBe(1); });\n',
        extraArgs: ["--compat-while-loops", "--max-instructions=50000"],
        expectedType: "InstructionLimitError",
        expectedMessage: "Execution exceeded instruction limit of 50000",
        expectedErrorMessage: "Execution exceeded instruction limit of 50000",
      },
      {
        name: "afterAll --max-instructions",
        relPath: "limit-afterall-instructions.test.js",
        source: 'afterAll(() => { while (true) {} });\ntest("t", () => { expect(1).toBe(1); });\n',
        extraArgs: ["--compat-while-loops", "--max-instructions=50000"],
        expectedType: "InstructionLimitError",
        expectedMessage: "Execution exceeded instruction limit of 50000",
        expectedErrorMessage: "Execution exceeded instruction limit of 50000",
      },
      {
        name: "afterEach --max-instructions",
        relPath: "limit-aftereach-instructions.test.js",
        source: 'afterEach(() => { while (true) {} });\ntest("t", () => { expect(1).toBe(1); });\n',
        extraArgs: ["--compat-while-loops", "--max-instructions=50000"],
        expectedType: "InstructionLimitError",
        expectedMessage: "Execution exceeded instruction limit of 50000",
        expectedErrorMessage: "Execution exceeded instruction limit of 50000",
      },
      {
        name: "describe body --max-instructions",
        relPath: "limit-describe-instructions.test.js",
        source: 'describe("d", () => { while (true) {} });\n',
        extraArgs: ["--compat-while-loops", "--max-instructions=50000"],
        expectedType: "InstructionLimitError",
        expectedMessage: "Execution exceeded instruction limit of 50000",
        expectedErrorMessage: "Error: Execution exceeded instruction limit of 50000",
      },
      {
        name: "in-test uncatchable --max-memory",
        relPath: "limit-test-memory.test.js",
        source: [
          'test("t", () => {',
          "  const keep = [];",
          "  for (const _ of Array(100000).keys()) { try { keep.push(new Uint8Array(65536)); } catch (e) { break; } }",
          "  for (const _ of Array(100).keys()) { try { new Uint8Array(1048576); } catch (e) {} }",
          "});",
          "",
        ].join("\n"),
        extraArgs: ["--max-memory=16777216"],
        expectedType: "MemoryLimitError",
        expectedMessage: "An allocation of 1048576 bytes does not fit under the memory limit of 16777216 bytes",
        expectedErrorMessage: "An allocation of 1048576 bytes does not fit under the memory limit of 16777216 bytes",
      },
    ];
    for (const c of suiteLimitCases) {
      writeFileSync(join(tmp, c.relPath), c.source);
    }
    for (const c of suiteLimitCases) {
      for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
        const { trJson } = assertTestRunnerFileError({
          cwd: tmp,
          fileArg: c.relPath,
          extraArgs: c.extraArgs,
          outputFlag,
          label: c.name,
          expectedError: {
            type: c.expectedType,
            message: c.expectedMessage,
            line: null,
            column: null,
            fileName: c.relPath,
          },
          expectedErrorMessage: c.expectedErrorMessage,
        });
        // A timeout reads the same whether it stops the file's load or one of its tests. Only the time the suites
        // ran tells the two apart: microseconds for a file that never reached its suites, and the rest of the
        // timeout for one stopped inside a test. The bound is far below that rest, so a slow load does not fail it.
        if (c.minSuiteNanoseconds !== undefined && !(trJson.durationNanoseconds >= c.minSuiteNanoseconds))
          throw new Error(
            `TestRunner (${c.name}, ${outputFlag}) was not stopped inside its suites: ` +
              `durationNanoseconds=${JSON.stringify(trJson.durationNanoseconds)}`,
          );
      }
    }

    // Parallel workers (--jobs=2) with --hide-paths preserve structured suite-abort errors.
    for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
      const parProc = Bun.spawnSync(
        [
          resolve(TESTRUNNER),
          "--compat-while-loops",
          "--max-instructions=50000",
          "--hide-paths",
          "--jobs=2",
          "--no-progress",
          outputFlag,
          join(tmp, "limit-test-instructions.test.js"),
          join(tmp, "limit-beforeall-instructions.test.js"),
        ],
        { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
      );
      if (parProc.exitCode === 0 || parProc.exitCode === null)
        throw new Error(`TestRunner (parallel suite limits, ${outputFlag}) should exit non-zero, got ${parProc.exitCode}`);
      const parJson = JSON.parse(parProc.stdout.toString());
      if (parJson.ok !== false || parJson.failed !== 2 || parJson.totalFiles !== 2)
        throw new Error(`TestRunner (parallel suite limits, ${outputFlag}) unexpected totals: ${JSON.stringify(parJson)}`);
      for (const expectedName of ["limit-test-instructions.test.js", "limit-beforeall-instructions.test.js"]) {
        const entry = parJson.files?.find((f: any) => f.fileName === expectedName);
        if (entry?.error?.type !== "InstructionLimitError" ||
            entry?.error?.message !== "Execution exceeded instruction limit of 50000" ||
            entry?.error?.line !== null ||
            entry?.error?.column !== null ||
            entry?.error?.fileName !== expectedName)
          throw new Error(`TestRunner (parallel suite limits, ${outputFlag}) mismatch for ${expectedName}: ${JSON.stringify(entry?.error)}`);
      }
    }

    // A catchable memory refusal inside a test stays that test's own RangeError with files[].error null.
    const catchableMemFile = "limit-test-mem-catchable.test.js";
    writeFileSync(join(tmp, catchableMemFile), 'test("t", () => { new Uint8Array(100 * 1024 * 1024); });\n');
    for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
      const memProc = Bun.spawnSync(
        [resolve(TESTRUNNER), "--max-memory=20000000", catchableMemFile, "--no-progress", outputFlag],
        { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
      );
      if (memProc.exitCode === 0 || memProc.exitCode === null)
        throw new Error(`TestRunner (catchable in-test --max-memory, ${outputFlag}) should exit non-zero, got ${memProc.exitCode}`);
      const memJson = JSON.parse(memProc.stdout.toString());
      const memEntry = memJson.files?.[0];
      if (memJson.ok !== false || memJson.failed !== 1 || memEntry?.error !== null || memEntry?.errorMessage !== "")
        throw new Error(`TestRunner (catchable in-test --max-memory, ${outputFlag}) should leave files[0].error null: ${JSON.stringify(memEntry)}`);
    }

    // Absolute path and --hide-paths match GocciaRunner field for field under both JSON forms.
    const absFile = join(tmp, "parse-error.test.js");
    for (const [label, extraArgs, expectedFileName] of [
      ["absolute path", [], absFile],
      ["--hide-paths on absolute path", ["--hide-paths"], "parse-error.test.js"],
    ] as const) {
      for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
        const { trEntry } = assertRunnerTestRunnerErrorParity({
          cwd: tmp,
          fileArg: absFile,
          expectedFailedTestPrefix: expectedFileName,
          extraArgs: [...extraArgs],
          outputFlag,
          label,
        });
        if (trEntry?.error?.fileName !== expectedFileName)
          throw new Error(
            `TestRunner (${label}, ${outputFlag}) fileName mismatch: got ${JSON.stringify(trEntry?.error?.fileName)}, expected ${JSON.stringify(expectedFileName)}`,
          );
      }
    }

    // Accented path with --hide-paths and a virtual module address with accented text, U+FFFF, and a lone surrogate keep error.fileName intact.
    const accentedDir = join(tmp, "caf\u00e9");
    mkdirSync(accentedDir, { recursive: true });
    const accentedFile = join(accentedDir, "err\u00e9.test.js");
    writeFileSync(accentedFile, 'test("t", () => { expect(1).toBe(1); });\nconst a = ;\n');
    const vmodDir = join(tmp, "vmod-error-filename");
    mkdirSync(vmodDir, { recursive: true });
    writeFileSync(
      join(vmodDir, "goccia.json"),
      '{"modules": {"v:\u00e9\\uFFFF\\uD800": {"content": "throw new Error(\\"boom\\");"}}}\n',
    );
    writeFileSync(join(vmodDir, "vmod.test.js"), 'import "v:\u00e9\\uFFFF\\uD800";\n');
    for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
      const accProc = Bun.spawnSync(
        [resolve(TESTRUNNER), accentedFile, "--hide-paths", "--no-progress", outputFlag],
        { cwd: accentedDir, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
      );
      if (accProc.exitCode === 0 || accProc.exitCode === null)
        throw new Error(`TestRunner (accented --hide-paths, ${outputFlag}) should exit non-zero, got ${accProc.exitCode}`);
      const accJson = JSON.parse(accProc.stdout.toString("utf8"));
      if (accJson.files?.[0]?.error?.fileName !== "err\u00e9.test.js")
        throw new Error(
          `TestRunner (accented --hide-paths, ${outputFlag}) fileName mismatch: got ${JSON.stringify(accJson.files?.[0]?.error?.fileName)}`,
        );

      const vmodProc = Bun.spawnSync(
        [resolve(TESTRUNNER), "vmod.test.js", "--no-progress", outputFlag],
        { cwd: vmodDir, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
      );
      if (vmodProc.exitCode === 0 || vmodProc.exitCode === null)
        throw new Error(`TestRunner (virtual module fileName, ${outputFlag}) should exit non-zero, got ${vmodProc.exitCode}`);
      const vmodJson = JSON.parse(vmodProc.stdout.toString("utf8"));
      if (vmodJson.files?.[0]?.error?.fileName !== "v:\u00e9\uFFFF\uD800")
        throw new Error(
          `TestRunner (virtual module fileName, ${outputFlag}) fileName mismatch: got ${JSON.stringify(vmodJson.files?.[0]?.error?.fileName)}`,
        );
    }

    // Multiple files in one directory where only one fails to compile (with -P and without, both JSON forms).
    const multiDir = join(tmp, "multi");
    mkdirSync(multiDir, { recursive: true });
    writeFileSync(join(multiDir, "a-good.test.js"), 'test("ok", () => { expect(1).toBe(1); });\n');
    writeFileSync(join(multiDir, "b-broken.test.js"), 'test("t", () => { expect(1).toBe(1); });\nconst a = ;\n');
    for (const extraArgs of [[], ["-P"]]) {
      for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
        const trProc = Bun.spawnSync(
          [resolve(TESTRUNNER), ...extraArgs, "multi", "--no-progress", outputFlag],
          { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
        );
        if (trProc.exitCode === 0 || trProc.exitCode === null)
          throw new Error(`TestRunner (multi ${extraArgs.join(" ")}, ${outputFlag}) should exit non-zero, got ${trProc.exitCode}`);
        const trJson = JSON.parse(trProc.stdout.toString());
        if (trJson.passed !== 1 || trJson.failed !== 1 || trJson.totalFiles !== 2)
          throw new Error(`TestRunner (multi ${extraArgs.join(" ")}, ${outputFlag}) unexpected totals: ${JSON.stringify(trJson)}`);
        const badFile = trJson.files?.find((f: any) => String(f.fileName).endsWith("b-broken.test.js"));
        const goodFile = trJson.files?.find((f: any) => String(f.fileName).endsWith("a-good.test.js"));
        if (goodFile?.ok !== true || goodFile?.error !== null)
          throw new Error(`TestRunner (multi ${extraArgs.join(" ")}, ${outputFlag}) good file should stay ok: ${JSON.stringify(goodFile)}`);
        if (badFile?.error?.type !== "SyntaxError" || badFile?.error?.line !== 2 ||
            badFile?.error?.column !== 11 || badFile?.error?.fileName !== badFile?.fileName)
          throw new Error(`TestRunner (multi ${extraArgs.join(" ")}, ${outputFlag}) bad file error mismatch: ${JSON.stringify(badFile?.error)}`);
      }
    }

    // Host-side failure before Engine.Run keeps files[0].error untyped with message from errorMessage under both JSON forms.
    const goodFile = join(tmp, "host-setup-fallback.test.js");
    writeFileSync(goodFile, 'test("ok", () => { expect(1).toBe(1); });\n');
    const badGlobals = join(tmp, "missing-globals.json");
    for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
      const setupProc = Bun.spawnSync(
        [resolve(TESTRUNNER), goodFile, `--globals=${badGlobals}`, "--no-progress", outputFlag],
        { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
      );
      if (setupProc.exitCode === 0 || setupProc.exitCode === null)
        throw new Error(`TestRunner host-setup failure (${outputFlag}) should exit non-zero, got ${setupProc.exitCode}`);
      const setupJson = JSON.parse(setupProc.stdout.toString());
      const setupEntry = setupJson.files?.[0];
      if (typeof setupEntry?.errorMessage !== "string" || setupEntry.errorMessage.length === 0 ||
          setupEntry?.error?.type !== "" ||
          setupEntry?.error?.message !== setupEntry.errorMessage ||
          setupEntry?.error?.line !== null ||
          setupEntry?.error?.column !== null ||
          setupEntry?.error?.fileName !== null)
        throw new Error(`TestRunner host-setup failure (${outputFlag}) should preserve untyped error: ${JSON.stringify(setupEntry)}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner and TestRunner: --output=json reports thrown non-error values matching plain output...", async () => {
  const tmp = makeNativeTmp();
  try {
    const cases: Array<{
      name: string;
      relPath: string;
      source: string;
      expectedMessage: string;
    }> = [
      {
        name: "thrown string",
        relPath: "throw-string.test.js",
        source: 'throw "plain";\n',
        expectedMessage: "plain",
      },
      {
        name: "thrown number",
        relPath: "throw-number.test.js",
        source: "throw 42;\n",
        expectedMessage: "42",
      },
      {
        name: "thrown plain object",
        relPath: "throw-object.test.js",
        source: "throw { code: 7 };\n",
        expectedMessage: "[object Object]",
      },
      {
        name: "thrown symbol",
        relPath: "throw-symbol.test.js",
        source: 'throw Symbol("tag");\n',
        expectedMessage: "Symbol(tag)",
      },
      {
        name: "thrown bigint",
        relPath: "throw-bigint.test.js",
        source: "throw 123n;\n",
        expectedMessage: "123",
      },
      {
        name: "thrown Proxy",
        relPath: "throw-proxy.test.js",
        source: 'throw new Proxy({}, { get() { throw new Error("trap"); } });\n',
        expectedMessage: "[object Proxy]",
      },
    ];

    for (const c of cases) {
      writeFileSync(join(tmp, c.relPath), c.source);
    }

    for (const c of cases) {
      const runnerPlain = Bun.spawnSync(
        [resolve(RUNNER), c.relPath],
        { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: JSON_ERROR_SPAWN_TIMEOUT_MS },
      );
      if (runnerPlain.exitCode === 0 || runnerPlain.exitCode === null)
        throw new Error(`Runner (${c.name}, plain) should exit non-zero, got ${runnerPlain.exitCode}`);
      const plainText = normalizeLineEndings(runnerPlain.stdout.toString()).trim();
      if (plainText !== c.expectedMessage)
        throw new Error(`Runner (${c.name}, plain) expected ${JSON.stringify(c.expectedMessage)}, got ${JSON.stringify(plainText)}`);

      for (const outputFlag of JSON_ERROR_OUTPUT_FLAGS) {
        const { runnerError } = assertRunnerTestRunnerErrorParity({
          cwd: tmp,
          fileArg: c.relPath,
          outputFlag,
          label: c.name,
          expectedErrorMessage: c.expectedMessage,
        });
        if (runnerError?.type !== "Error" ||
            runnerError?.message !== c.expectedMessage ||
            runnerError?.line !== null ||
            runnerError?.column !== null ||
            runnerError?.fileName !== c.relPath)
          throw new Error(
            `Runner (${c.name}, ${outputFlag}) unexpected error shape: ${JSON.stringify(runnerError)}`,
          );
      }
    }
  } finally {
    clean(tmp);
  }
});

// -- Source maps (Loader) -------------------------------------------------------

await section("Loader: source maps...", async () => {
  const tmp = makeTmp();
  try {
    const jsxSource = [
      "const createElement = (t, p, ...c) => ({ t, p, c });",
      'const el = <div id="test">hello</div>;',
      "el;",
      "",
    ].join("\n");

    console.log("Loader: source map...");
    const jsxPath = join(tmp, "test.jsx");
    writeFileSync(jsxPath, jsxSource);
    await $`${RUNNER} --source-map ${jsxPath}`.quiet();
    const mapPath = jsxPath.replace(/\.jsx$/, ".jsx.map");
    if (!existsSync(mapPath)) throw new Error("Source map should exist");
    assertValidSourceMap(mapPath);

    console.log("Loader: source map custom path...");
    const customMapPath = join(tmp, "custom.map");
    await $`${RUNNER} --source-map=${customMapPath} ${jsxPath}`.quiet();
    if (!existsSync(customMapPath)) throw new Error("Custom source map should exist");
    assertValidSourceMap(customMapPath);

    console.log("Loader: no --source-map -> no .map...");
    const noMapJsxPath = join(tmp, "nomap.jsx");
    writeFileSync(noMapJsxPath, jsxSource);
    await $`${RUNNER} ${noMapJsxPath}`.quiet();
    const noMapPath = noMapJsxPath.replace(/\.jsx$/, ".jsx.map");
    if (existsSync(noMapPath)) throw new Error("No .map file should exist without --source-map");

    console.log("Loader: stdin --source-map rejection...");
    const stdinRes = await $`echo 'const x = 1;' | ${RUNNER} --source-map 2>&1`.nothrow();
    const stdinOut = stdinRes.text().toLowerCase();
    if (!stdinOut.includes("error") && !stdinOut.includes("cannot") && !stdinOut.includes("require")) {
      throw new Error(`Stdin --source-map should produce an error, got: ${stdinRes.text()}`);
    }
  } finally {
    clean(tmp);
  }
});

// ============================================================================
// GocciaBundler
// ============================================================================

await section("Bundler: compile, output paths, stdin, directories and source maps...", async () => {
  const tmp = makeTmp();
  try {
    console.log("Bundler: single file compile + roundtrip...");
    const singleFile = join(tmp, "single.js");
    writeFileSync(singleFile, "const x = 2 + 2;\nx;\n");
    const singleOut = await $`${BUNDLER} ${singleFile} 2>&1`.text();
    const singleGbc = singleFile.replace(/\.js$/, ".gbc");
    if (!existsSync(singleGbc)) throw new Error(".gbc should exist");
    if (!singleOut.includes("Compiled to")) throw new Error('Output should contain "Compiled to"');

    // Roundtrip
    const roundtripOut = await $`${RUNNER} --print ${singleGbc} 2>&1`.text();
    if (!containsLine(roundtripOut, "4")) throw new Error(`Roundtrip should print 4 on its own line, got: ${roundtripOut}`);

    console.log("Bundler: custom --output path...");
    const customOut = join(tmp, "custom.gbc");
    const customSrc = join(tmp, "custom.js");
    writeFileSync(customSrc, "const y = 3 + 3;\ny;\n");
    await $`${BUNDLER} ${customSrc} --output=${customOut}`.quiet();
    if (!existsSync(customOut)) throw new Error("Custom --output .gbc should exist");

    console.log("Bundler: compatibility arguments object roundtrip...");
    const argumentsSrc = join(tmp, "arguments.js");
    const argumentsOut = join(tmp, "arguments.gbc");
    writeFileSync(
      argumentsSrc,
      [
        "var count = function() { return arguments.length; };",
        "count(1, 2);",
        "",
      ].join("\n"),
    );
    await $`${BUNDLER} ${argumentsSrc} --output=${argumentsOut} --compat-var --compat-function --compat-arguments-object`.quiet();
    const argumentsRoundtrip = await $`${RUNNER} --print ${argumentsOut} --compat-var --compat-function --compat-arguments-object 2>&1`.text();
    if (!containsLine(argumentsRoundtrip, "2"))
      throw new Error(`Arguments-object roundtrip should print 2, got: ${argumentsRoundtrip}`);

    console.log("Bundler: repeated NaN constants compile + roundtrip...");
    const nanSrc = join(tmp, "nan-constants.js");
    const nanOut = join(tmp, "nan-constants.gbc");
    writeFileSync(
      nanSrc,
      [
        'console.log("NaN =", NaN);',
        'console.log("NaN2 =", NaN);',
        "",
      ].join("\n"),
    );
    await $`${BUNDLER} ${nanSrc} --output=${nanOut}`.quiet();
    if (!existsSync(nanOut)) throw new Error("Repeated NaN constants should compile to .gbc");
    const nanRoundtrip = await $`${RUNNER} ${nanOut} 2>&1`.text();
    if (!nanRoundtrip.includes("NaN = NaN") || !nanRoundtrip.includes("NaN2 = NaN"))
      throw new Error(`Repeated NaN roundtrip should print both lines, got: ${nanRoundtrip}`);

    console.log("Bundler: stdin compile with --output...");
    const stdinOut = join(tmp, "stdin.gbc");
    await $`echo 'const z = 5 + 5; z;' | ${BUNDLER} --output=${stdinOut}`.quiet();
    if (!existsSync(stdinOut)) throw new Error("Stdin --output .gbc should exist");
    const stdinRoundtrip = await $`${RUNNER} --print ${stdinOut} 2>&1`.text();
    if (!containsLine(stdinRoundtrip, "10")) throw new Error(`Stdin roundtrip should print 10 on its own line, got: ${stdinRoundtrip}`);

    console.log("Bundler: stdin without --output should fail...");
    const stdinNoOutput = await $`echo '1 + 1;' | ${BUNDLER} 2>&1`.nothrow();
    if (stdinNoOutput.exitCode === 0) throw new Error("Stdin without --output should exit non-zero");

    console.log("Bundler: directory compile...");
    const dirSrc = join(tmp, "dir-src");
    mkdirSync(dirSrc);
    writeFileSync(join(dirSrc, "a.js"), "1 + 1;\n");
    writeFileSync(join(dirSrc, "b.js"), "2 + 2;\n");
    await $`${BUNDLER} ${dirSrc}`.quiet();
    if (!existsSync(join(dirSrc, "a.gbc"))) throw new Error("Directory compile should create a.gbc");
    if (!existsSync(join(dirSrc, "b.gbc"))) throw new Error("Directory compile should create b.gbc");

    console.log("Bundler: multiple files...");
    const multiA = join(tmp, "multi-a.js");
    const multiB = join(tmp, "multi-b.js");
    writeFileSync(multiA, "10 + 10;\n");
    writeFileSync(multiB, "20 + 20;\n");
    await $`${BUNDLER} ${multiA} ${multiB}`.quiet();
    if (!existsSync(join(tmp, "multi-a.gbc"))) throw new Error("multi-a.gbc should exist");
    if (!existsSync(join(tmp, "multi-b.gbc"))) throw new Error("multi-b.gbc should exist");

    console.log("Bundler: .gbc rejection...");
    const gbcInput = join(tmp, "reject.gbc");
    writeFileSync(gbcInput, "not real bytecode");
    const gbcReject = await $`${BUNDLER} ${gbcInput} 2>&1`.nothrow();
    if (gbcReject.exitCode === 0) throw new Error(".gbc input should be rejected");

    // -- Bundler source maps --

    const jsxSource = [
      "const createElement = (t, p, ...c) => ({ t, p, c });",
      'const el = <div id="test">hello</div>;',
      "el;",
      "",
    ].join("\n");

    console.log("Bundler: --source-map option...");
    const smSrc = join(tmp, "sm.jsx");
    writeFileSync(smSrc, jsxSource);
    await $`${BUNDLER} ${smSrc} --source-map`.quiet();
    const smMap = join(tmp, "sm.map");
    if (!existsSync(join(tmp, "sm.gbc"))) throw new Error("--source-map: .gbc should exist");
    if (!existsSync(smMap)) throw new Error("--source-map: .map should exist");
    if (existsSync(join(tmp, "sm.jsx.map"))) throw new Error("--source-map should not write map beside source extension");
    assertValidSourceMap(smMap);

    console.log("Bundler: --source-map defaults beside custom --output...");
    const smOutSrc = join(tmp, "sm-output.jsx");
    const smOutDir = join(tmp, "maps");
    const smOutGbc = join(smOutDir, "out.gbc");
    const smOutMap = join(smOutDir, "out.map");
    mkdirSync(smOutDir, { recursive: true });
    writeFileSync(smOutSrc, jsxSource);
    await $`${BUNDLER} ${smOutSrc} --output=${smOutGbc} --source-map`.quiet();
    if (!existsSync(smOutGbc)) throw new Error("--source-map with --output: .gbc should exist");
    if (!existsSync(smOutMap)) throw new Error("--source-map with --output: .map should exist beside .gbc");
    if (existsSync(join(tmp, "sm-output.map")) || existsSync(join(tmp, "sm-output.jsx.map")))
      throw new Error("--source-map with --output should not write .map beside source");
    assertValidSourceMap(smOutMap);

    console.log("Bundler: --source-map=<custom path>...");
    const smCustomSrc = join(tmp, "sm-custom.jsx");
    const smCustomMap = join(tmp, "custom-output.map");
    writeFileSync(smCustomSrc, jsxSource);
    await $`${BUNDLER} ${smCustomSrc} --source-map=${smCustomMap}`.quiet();
    if (!existsSync(smCustomMap)) throw new Error("Custom map should exist");
    assertValidSourceMap(smCustomMap);

    console.log("Bundler: no --source-map -> no .map...");
    const noSmSrc = join(tmp, "no-sm.jsx");
    writeFileSync(noSmSrc, jsxSource);
    await $`${BUNDLER} ${noSmSrc}`.quiet();
    if (existsSync(join(tmp, "no-sm.map"))) throw new Error("No .map file should exist without --source-map");
    if (existsSync(join(tmp, "no-sm.jsx.map"))) throw new Error("No .map file should exist without --source-map");

    console.log("Bundler: stdin --source-map --output...");
    const stdinSmOut = join(tmp, "stdin-sm.gbc");
    await $`echo ${jsxSource} | ${BUNDLER} --source-map --output=${stdinSmOut}`.quiet();
    const stdinSmMap = join(tmp, "stdin-sm.map");
    if (!existsSync(stdinSmOut)) throw new Error("Stdin --source-map: .gbc should exist");
    if (!existsSync(stdinSmMap)) throw new Error("Stdin --source-map: .map should exist beside .gbc");
    assertValidSourceMap(stdinSmMap);
  } finally {
    clean(tmp);
  }
});

await section("Bundler: constants folding to Infinity, NaN and -0 compile + roundtrip...", async () => {
  const tmp = makeTmp();
  try {
    // [constant expression, the value it folds to]. String(-0) is "0", so the
    // program names -0 through Object.is.
    const folds: [string, string][] = [
      ["1 / 0", "Infinity"],
      ["1e308 * 10", "Infinity"],
      ["2 ** 1024", "Infinity"],
      ["-1 / 0", "-Infinity"],
      ["-1e308 * 10", "-Infinity"],
      ["0 / 0", "NaN"],
      ["Infinity - Infinity", "NaN"],
      ["0 * -1", "-0"],
      ["0 / -1", "-0"],
    ];
    const expected = folds.map(([expression, value]) => `fold ${expression} = ${value}`).join("\n");
    const foldLines = (output: string): string =>
      normalizeLineEndings(output)
        .split("\n")
        .filter((line) => line.startsWith("fold "))
        .join("\n");
    const run = (...args: string[]): string =>
      foldLines(Bun.spawnSync([RUNNER, ...args], { stdout: "pipe", stderr: "pipe" }).stdout.toString());

    const src = join(tmp, "folded.js");
    const gbc = join(tmp, "folded.gbc");
    writeFileSync(
      src,
      [
        'const show = (value) => (Object.is(value, -0) ? "-0" : String(value));',
        ...folds.map(
          ([expression], i) => `const c${i} = ${expression};\nconsole.log("fold ${expression} =", show(c${i}));`,
        ),
        "",
      ].join("\n"),
    );
    const compile = Bun.spawnSync([BUNDLER, src, `--output=${gbc}`], { stdout: "pipe", stderr: "pipe" });
    if (compile.exitCode !== 0 || !existsSync(gbc))
      throw new Error(
        `Folded non-finite constants should compile to .gbc, got exit ${compile.exitCode}: ${compile.stdout.toString()}${compile.stderr.toString()}`,
      );
    const fromSource = run(src);
    if (fromSource !== expected)
      throw new Error(`Folded constants run from source should print:\n${expected}\ngot:\n${fromSource}`);
    const fromGbc = run(gbc);
    if (fromGbc !== expected)
      throw new Error(`Folded constants roundtrip should print:\n${expected}\ngot:\n${fromGbc}`);

    // Each worker thread has its own floating-point state.
    const dir = join(tmp, "workers");
    mkdirSync(dir);
    writeFileSync(join(dir, "a.js"), 'console.log("fold a =", 1 / 0);\n');
    writeFileSync(join(dir, "b.js"), 'console.log("fold b =", 0 / 0);\n');
    const parallel = Bun.spawnSync([BUNDLER, dir, "--jobs=2"], { stdout: "pipe", stderr: "pipe" });
    if (parallel.exitCode !== 0)
      throw new Error(
        `Folded non-finite constants should compile on worker threads, got exit ${parallel.exitCode}: ${parallel.stdout.toString()}${parallel.stderr.toString()}`,
      );
    const fromWorkers = `${run(join(dir, "a.gbc"))}\n${run(join(dir, "b.gbc"))}`;
    if (fromWorkers !== "fold a = Infinity\nfold b = NaN")
      throw new Error(`Worker-compiled folded constants should print Infinity and NaN, got:\n${fromWorkers}`);
  } finally {
    clean(tmp);
  }
});

// ============================================================================
// GocciaBenchmarkRunner
// ============================================================================

await section("Bundler: source and precompiled module graphs agree...", verifyAotModules);
await section("Bundler: nested outputs and collision preflight preserve files...", verifyBundlerLayout);
await section("Bundler: repeated builds are byte-identical across worker counts...", verifyBundlerReproducibility);
await section("Bundler: independently compiled classes keep private storage isolated...", verifyBundlerPrivateIsolation);

await section("Allocation profiling: host callbacks and native re-entry...", verifyAllocationProfiles);
await section("Compile profiling: per-function parse and compile records...", verifyCompileProfiles);
await section("Compile profiling: every counter grows with its shape...", verifyCompileCounterGrowth);
await section("Compile profiling: a chain of '<' costs probe tokens in proportion to its length...", verifyTypeArgumentProbeBound);
await section("Compile profiling: nested arrow parameter groups cost probe tokens in proportion to their size...", verifyArrowProbeBound);

await section("Directory profiling: all files, modes and deterministic captures...", verifyDirectoryProfiles);
await section("Function profiling: module evaluation across awaits and source-goal retries...", verifyModuleProfiles);
await section("Function profiling: recursive totals stay within profiled time...", verifyRecursiveTotals);

await section("BenchmarkRunner: results are reported under a polluted Array.prototype...", async () => {
  // The results array is new, so its elements are made with
  // CreateDataPropertyOrThrow (ES2026 §7.3.6), which never consults an index
  // setter the benchmark file put on Array.prototype.
  const tmp = makeTmp();
  try {
    const benchFile = join(tmp, "polluted.js");
    const outFile = join(tmp, "polluted.json");
    writeFileSync(benchFile, microbenchModule([
      'Object.defineProperty(Array.prototype, "0", { set() {}, configurable: true });',
      'group("g", () => { bench("one", () => 1 + 1); bench("two", () => 2 + 2); });',
    ]));
    const proc = Bun.spawnSync(
      [resolve(BENCHRUNNER), benchFile, "--source-type=module", "--no-progress", "--format=json", `--output=${outFile}`],
      {
        stdout: "pipe",
        stderr: "pipe",
        env: { ...process.env, GOCCIA_BENCH_CALIBRATION_MS: "50", GOCCIA_BENCH_ROUNDS: "3" } as Record<string, string>,
        timeout: 120_000,
      },
    );
    if (proc.exitCode !== 0) throw new Error(`exit ${proc.exitCode}: ${proc.stderr.toString()}`);
    const file = JSON.parse(readFileSync(outFile, "utf-8")).files[0];
    const names = (file.benchmarks ?? []).map((b: any) => b?.name);
    if (file.ok !== true || JSON.stringify(names) !== JSON.stringify(["one", "two"]))
      throw new Error(`both benchmarks should be reported, got ok=${file.ok} ${JSON.stringify(names)}`);
  } finally {
    clean(tmp);
  }
});

await section("BenchmarkRunner: file, stdin, JSON output, profiles and the microbench API...", async () => {
  const tmp = makeTmp();
  const benchEnv = {
    ...process.env,
    GOCCIA_BENCH_CALIBRATION_MS: "50",
    GOCCIA_BENCH_ROUNDS: "3",
  } as Record<string, string>;

  try {
    const stdinSource = microbenchModule([
      'group("stdin", () => {',
      '  bench("sum", () => 1 + 1);',
      "});",
    ]);

    console.log("BenchmarkRunner: file benchmark...");
    const fileOut = join(tmp, "file.json");
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), "benchmarks/fibonacci.js", "--source-type=module", "--no-progress", "--format=json", `--output=${fileOut}`],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode !== 0) throw new Error(`File benchmark exit ${proc.exitCode}: ${proc.stderr.toString()}`);
    }
    const fileJson = readFileSync(fileOut, "utf-8");
    if (!fileJson.includes('"fileName":')) throw new Error('File JSON should contain "fileName":');
    if (fileJson.includes('"file":')) throw new Error('File JSON should not contain duplicate "file" alias');
    if (!fileJson.includes('"totalBenchmarks":')) throw new Error('File JSON should contain "totalBenchmarks":');
    {
      const json = JSON.parse(fileJson);
      if (typeof json.build?.version !== "string") throw new Error("Benchmark JSON build.version should be present");
      if (json.fileName !== undefined) throw new Error(`Benchmark JSON fileName should only be present per-file, got ${json.fileName}`);
      if (json.files?.[0]?.fileName !== "benchmarks/fibonacci.js") throw new Error(`Benchmark JSON fileName mismatch: ${json.files?.[0]?.fileName}`);
      if (!Array.isArray(json.output)) throw new Error("Benchmark JSON output should be an array");
      if (json.error !== null) throw new Error("Benchmark JSON error should be null");
      if (typeof json.timing?.total_ns !== "number") throw new Error("Benchmark JSON timing.total_ns should be present");
      if (typeof json.memory?.gc?.limitBytes !== "number") throw new Error("Benchmark JSON memory.gc.limitBytes should be present");
      if ("maxBytes" in json.memory.gc) throw new Error("Benchmark JSON memory.gc.maxBytes should not be present; use limitBytes");
      if (typeof json.memory?.heap?.endAllocatedBytes !== "number") throw new Error("Benchmark JSON memory.heap.endAllocatedBytes should be present");
      if (typeof json.workers?.used !== "number") throw new Error("Benchmark JSON workers.used should be present");
    }
    {
      const parsed = JSON.parse(fileJson);
      const valid = parsed.files
        .flatMap((file: { benchmarks: Array<Record<string, unknown>> }) => file.benchmarks)
        .filter((bench: Record<string, unknown>) =>
          !("error" in bench) &&
          typeof bench.opsPerSec === "number" && bench.opsPerSec > 0 &&
          typeof bench.meanMs === "number" && bench.meanMs > 0 &&
          typeof bench.iterations === "number" && bench.iterations > 0
        );
      if (valid.length === 0) throw new Error("Benchmark JSON should contain at least one valid result");
    }

    console.log("BenchmarkRunner: microbench API is module-only and accepts wrappers...");
    const moduleOnlyOut = join(tmp, "module-only.json");
    const moduleOnlySource = microbenchModuleWithExports(
      "bench as microBench, group as microGroup, summary, boxplot",
      [
        'if (typeof bench !== "undefined") throw new Error("ambient bench should not exist");',
        'if (typeof group !== "undefined") throw new Error("ambient group should not exist");',
        'if (typeof suite !== "undefined") throw new Error("ambient suite should not exist");',
        'if (typeof runBenchmarks !== "undefined") throw new Error("ambient runBenchmarks should not exist");',
        "summary(() => {",
        "  boxplot(() => {",
        '    microGroup("module-only", () => {',
        '      microBench("sum", () => 1 + 1);',
        '      microBench("array map", () => [1, 2, 3, 4].map((value) => value + 1));',
        '      microBench("special numbers", () => Number.isNaN(NaN) && Number.isFinite(Infinity));',
        "    });",
        "  });",
        "});",
        'microBench("outside wrappers", () => 2 + 2);',
      ],
    );
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), "--source-type=module", "--no-progress", "--format=json", `--output=${moduleOnlyOut}`],
        {
          stdin: new TextEncoder().encode(moduleOnlySource),
          stdout: "pipe",
          stderr: "pipe",
          env: benchEnv,
          timeout: 120_000,
        },
      );
      if (proc.exitCode !== 0) throw new Error(`Module-only microbench API exit ${proc.exitCode}: ${proc.stderr.toString()}`);
    }
    {
      const json = JSON.parse(readFileSync(moduleOnlyOut, "utf-8"));
      if (json.files?.[0]?.benchmarks?.[0]?.name !== "sum")
        throw new Error(`Module-only microbench JSON should contain benchmark name "sum", got: ${JSON.stringify(json.files?.[0]?.benchmarks)}`);
      if (json.totalBenchmarks !== 4)
        throw new Error(`Module-only microbench JSON should contain totalBenchmarks: 4, got ${json.totalBenchmarks}`);
      for (const benchmark of json.files[0].benchmarks) {
        if (!(benchmark.sampleCount > 0 && benchmark.sampleCount <= benchmark.iterations && benchmark.sampleCount <= 10_000))
          throw new Error(`Benchmark sampleCount should be bounded by calibrated iterations and the fixed cap: ${JSON.stringify(benchmark)}`);
        if (!(benchmark.minSampleMs <= benchmark.p25Ms &&
              benchmark.p25Ms <= benchmark.medianMs &&
              benchmark.medianMs <= benchmark.p75Ms &&
              benchmark.p75Ms <= benchmark.p99Ms &&
              benchmark.p99Ms <= benchmark.p999Ms &&
              benchmark.p999Ms <= benchmark.maxSampleMs))
          throw new Error(`Benchmark percentiles should be ordered: ${JSON.stringify(benchmark)}`);
        if (benchmark.name === "outside wrappers") {
          if (benchmark.summaryScope !== null || benchmark.boxplotScope !== null || benchmark.relative !== null)
            throw new Error(`Unwrapped benchmark should stay outside scoped views: ${JSON.stringify(benchmark)}`);
        } else {
          if (benchmark.summaryScope !== 1 || benchmark.boxplotScope !== 1)
            throw new Error(`Benchmark wrapper scopes should be retained: ${JSON.stringify(benchmark)}`);
          if (typeof benchmark.relative?.median !== "number" ||
              typeof benchmark.relative?.low !== "number" ||
              typeof benchmark.relative?.high !== "number" ||
              typeof benchmark.relative?.inconclusive !== "boolean")
            throw new Error(`Benchmark relative comparison should be structured: ${JSON.stringify(benchmark)}`);
        }
      }

      const scopedBenchmarks = json.files[0].benchmarks.filter(
        (benchmark: Record<string, unknown>) => benchmark.summaryScope === 1,
      );
      const baseline = scopedBenchmarks.reduce(
        (fastest: any, benchmark: any) => benchmark.medianMs < fastest.medianMs ? benchmark : fastest,
      );
      if (baseline.relative.median !== 1 || baseline.relative.low !== 1 ||
          baseline.relative.high !== 1 || baseline.relative.inconclusive !== false)
        throw new Error(`Summary baseline should compare exactly to itself: ${JSON.stringify(baseline)}`);
      for (const benchmark of scopedBenchmarks) {
        if (benchmark === baseline) continue;
        const { low, high } = benchmark.relative;
        if (!Number.isFinite(low) || !Number.isFinite(high) || low > high)
          throw new Error(`Summary relative bounds should be finite and ordered: ${JSON.stringify(benchmark)}`);
        const expectedInconclusive = low <= 1 && high >= 1;
        if (benchmark.relative.inconclusive !== expectedInconclusive)
          throw new Error(`Summary overlap classification should match its range: ${JSON.stringify(benchmark)}`);
      }

    }

    const consoleProc = Bun.spawnSync(
      [resolve(BENCHRUNNER), "--source-type=module", "--no-progress"],
      {
        stdin: new TextEncoder().encode(moduleOnlySource),
        stdout: "pipe",
        stderr: "pipe",
        env: benchEnv,
        timeout: 120_000,
      },
    );
    if (consoleProc.exitCode !== 0)
      throw new Error(`Module-only microbench console exit ${consoleProc.exitCode}: ${consoleProc.stderr.toString()}`);
    const consoleOutput = consoleProc.stdout.toString();
    for (const expected of ["p75", "p99", "p999", "boxplot", "summary", "fastest:"])
      if (!consoleOutput.includes(expected))
        throw new Error(`Module-only microbench console should contain ${expected}: ${consoleOutput}`);

    console.log("BenchmarkRunner: async summary and boxplot callbacks retain scopes...");
    const asyncScopeSource = microbenchModuleWithExports(
      "bench, summary, boxplot",
      [
        "await boxplot(async () => {",
        "  await Promise.resolve();",
        "  await summary(async () => {",
        "    await Promise.resolve();",
        '    bench("async fast", () => 1 + 1);',
        '    bench("async slow", () => [1, 2, 3, 4].map((value) => value + 1));',
        "  });",
        "});",
      ],
    );
    {
      const asyncScopesOut = join(tmp, "async-scopes.json");
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), "--source-type=module", "--no-progress", "--format=json", `--output=${asyncScopesOut}`],
        {
          stdin: new TextEncoder().encode(asyncScopeSource),
          stdout: "pipe",
          stderr: "pipe",
          env: benchEnv,
          timeout: 120_000,
        },
      );
      if (proc.exitCode !== 0)
        throw new Error(`Async microbench scopes exit ${proc.exitCode}: ${proc.stderr.toString()}`);
      const benchmarks = JSON.parse(readFileSync(asyncScopesOut, "utf-8")).files?.[0]?.benchmarks;
      if (!Array.isArray(benchmarks) || benchmarks.length !== 2 ||
          benchmarks.some((benchmark: any) => benchmark.summaryScope !== 1 || benchmark.boxplotScope !== 1))
        throw new Error(`Async microbench callbacks should retain both scopes: ${JSON.stringify(benchmarks)}`);
    }

    console.log("BenchmarkRunner: deterministic profile mode...");
    const profileBench = join(tmp, "profile-deterministic.js");
    const profileOut = join(tmp, "profile.json");
    writeFileSync(profileBench, microbenchModule([
      'let count = 0;',
      "const profiledBenchmark = {",
      "  *run() {",
      "    const state = { value: 1 };",
      "    yield async () => {",
      "      count = count + await Promise.resolve(state.value);",
      "    };",
      '      if (count !== 1) { throw new Error("expected one deterministic run, got " + count); }',
      "  },",
      "}.run;",
      'group("profile", () => {',
      '  bench("runs once", profiledBenchmark);',
      "});",
    ]));
    {
      const proc = Bun.spawnSync(
        [
          resolve(BENCHRUNNER),
          profileBench,
          "--source-type=module",
          "--profile-deterministic",
          "--profile=all",
          `--profile-output=${profileOut}`,
          "--no-progress",
          "--format=compact-json",
        ],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode !== 0) throw new Error(`Deterministic profile benchmark exit ${proc.exitCode}: ${proc.stderr.toString()}`);
      const report = JSON.parse(proc.stdout.toString());
      const bench = report.files?.[0]?.benchmarks?.[0];
      if (bench?.iterations !== 1)
        throw new Error(`Deterministic profile report should record one iteration, got ${bench?.iterations}`);
    }
    {
      const profile = JSON.parse(readFileSync(profileOut, "utf-8"));
      if (!Array.isArray(profile.opcodes) || profile.opcodes.length === 0)
        throw new Error("Deterministic profile should include opcode counts");
      if (!Array.isArray(profile.functions) || profile.functions.length === 0)
        throw new Error("Deterministic profile should include function counts");
      if (!profile.functions.some((fn: Record<string, unknown>) => typeof fn.allocations === "number" && fn.allocations > 0))
        throw new Error("Deterministic profile should include positive function allocation counts");
    }
    const scriptRunProfileBench = join(tmp, "profile-deterministic-script-run.js");
    const scriptRunProfileOut = join(tmp, "profile-script-run.json");
    writeFileSync(scriptRunProfileBench, microbenchModuleWithExports("bench, group, run", [
      "let count = 0;",
      'group("profile-script-run", () => {',
      '  bench("reruns deterministically", () => { count++; });',
      "});",
      "run();",
    ]));
    {
      const proc = Bun.spawnSync(
        [
          resolve(BENCHRUNNER),
          scriptRunProfileBench,
          "--source-type=module",
          "--profile-deterministic",
          "--profile=all",
          `--profile-output=${scriptRunProfileOut}`,
          "--no-progress",
          "--format=compact-json",
        ],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode !== 0) throw new Error(`Deterministic script-run profile benchmark exit ${proc.exitCode}: ${proc.stderr.toString()}`);
      const report = JSON.parse(proc.stdout.toString());
      const bench = report.files?.[0]?.benchmarks?.[0];
      if (bench?.iterations !== 1)
        throw new Error(`Deterministic script-run profile report should record one iteration, got ${bench?.iterations}`);
    }
    {
      const profile = JSON.parse(readFileSync(scriptRunProfileOut, "utf-8"));
      if (!Array.isArray(profile.opcodes) || profile.opcodes.length === 0)
        throw new Error("Deterministic script-run profile should include opcode counts");
      if (!Array.isArray(profile.functions) || profile.functions.length === 0)
        throw new Error("Deterministic script-run profile should include function counts");
    }

    console.log("BenchmarkRunner: file benchmark JSON output...");
    if (!fileJson.includes('"totalBenchmarks":')) throw new Error('JSON should contain totalBenchmarks');

    console.log("BenchmarkRunner: multi-file JSON structure...");
    const benchA = join(tmp, "bench-a.js");
    const benchB = join(tmp, "bench-b.js");
    const multiBenchOut = join(tmp, "bench-multi.json");
    writeFileSync(benchA, microbenchModule(['group("a", () => { bench("one", () => 1 + 1); });']));
    writeFileSync(benchB, microbenchModule(['group("b", () => { bench("two", () => 2 + 2); });']));
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), benchA, benchB, "--source-type=module", "--no-progress", "--jobs=2", "--format=json", `--output=${multiBenchOut}`],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode !== 0) throw new Error(`Multi-file benchmark JSON exit ${proc.exitCode}: ${proc.stderr.toString()}`);
    }
    {
      const json = JSON.parse(readFileSync(multiBenchOut, "utf-8"));
      assertCommonJsonReport(json, "Benchmark multi-file JSON", 2);
      if (json.ok !== true) throw new Error(`Benchmark multi-file top-level ok should be true, got ${json.ok}`);
      if (json.error !== null) throw new Error("Benchmark multi-file top-level error should be null");
      if (json.totalBenchmarks !== 2) throw new Error(`Benchmark multi-file totalBenchmarks should be 2, got ${json.totalBenchmarks}`);
      if (json.workers.used !== 2) throw new Error(`Benchmark multi-file workers.used should be 2, got ${json.workers.used}`);
      if (json.memory.gc.allocatedDuringRunBytes <= 0)
        throw new Error("Benchmark multi-file top-level memory should include worker GC allocations");
      if (json.memory.gc.collections <= 0)
        throw new Error("Benchmark multi-file top-level memory should include worker GC collections");
      if (json.memory.gc.liveBytes > json.memory.gc.limitBytes * (json.workers.used + 1))
        throw new Error("Benchmark multi-file top-level live memory should not double-count per-file worker snapshots");
      assertCommonJsonFile(json.files[0], "Benchmark first file", benchA);
      assertCommonJsonFile(json.files[1], "Benchmark second file", benchB);
      if (json.files[0].benchmarks?.[0]?.name !== "one") throw new Error(`Benchmark first file entry mismatch: ${JSON.stringify(json.files[0].benchmarks)}`);
      if (json.files[1].benchmarks?.[0]?.name !== "two") throw new Error(`Benchmark second file entry mismatch: ${JSON.stringify(json.files[1].benchmarks)}`);
      if (json.files[0].memory !== null || json.files[1].memory !== null)
        throw new Error("Benchmark multi-file per-file memory should be null when top-level memory is aggregated");
    }

    console.log("BenchmarkRunner: files run one at a time unless --jobs asks for more...");
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), benchA, benchB, "--source-type=module", "--no-progress", "--format=json", `--output=${multiBenchOut}`],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode !== 0) throw new Error(`Default-jobs benchmark exit ${proc.exitCode}: ${proc.stderr.toString()}`);
      const json = JSON.parse(readFileSync(multiBenchOut, "utf-8"));
      // ADR 0240: files measured side by side share the processors and the JIT
      if (json.workers.used !== 1 || json.jobCount !== 1)
        throw new Error(`Benchmark default should run one file at a time, got workers ${JSON.stringify(json.workers)}, jobCount ${json.jobCount}`);
      if (json.totalBenchmarks !== 2) throw new Error(`Default-jobs benchmark totalBenchmarks should be 2, got ${json.totalBenchmarks}`);
    }

    console.log("BenchmarkRunner: --format=compact-json omits build, memory, stdout, stderr...");
    const compactBenchOut = join(tmp, "bench-compact.json");
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), benchA, benchB, "--source-type=module", "--no-progress", "--jobs=2", "--format=compact-json", `--output=${compactBenchOut}`],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode !== 0) throw new Error(`Benchmark --format=compact-json exit ${proc.exitCode}: ${proc.stderr.toString()}`);
    }
    {
      const json = JSON.parse(readFileSync(compactBenchOut, "utf-8"));
      if ("build" in json) throw new Error("Benchmark --format=compact-json should omit top-level build");
      if ("memory" in json) throw new Error("Benchmark --format=compact-json should omit top-level memory");
      if ("stdout" in json) throw new Error("Benchmark --format=compact-json should omit top-level stdout");
      if ("stderr" in json) throw new Error("Benchmark --format=compact-json should omit top-level stderr");
      if (json.ok !== true) throw new Error(`Benchmark --format=compact-json ok should be true, got ${json.ok}`);
      if (json.totalBenchmarks !== 2) throw new Error(`Benchmark --format=compact-json totalBenchmarks should be 2, got ${json.totalBenchmarks}`);
      if (typeof json.timing?.total_ns !== "number") throw new Error("Benchmark --format=compact-json timing should be present");
      if (typeof json.workers?.used !== "number") throw new Error("Benchmark --format=compact-json workers should be present");
      if (!Array.isArray(json.files) || json.files.length !== 2) throw new Error("Benchmark --format=compact-json files should have two entries");
      for (const [idx, file] of (json.files as any[]).entries()) {
        if ("memory" in file) throw new Error(`Benchmark --format=compact-json files[${idx}] memory should be omitted`);
        if ("stdout" in file) throw new Error(`Benchmark --format=compact-json files[${idx}] stdout should be omitted`);
        if ("stderr" in file) throw new Error(`Benchmark --format=compact-json files[${idx}] stderr should be omitted`);
        if (typeof file.fileName !== "string") throw new Error(`Benchmark --format=compact-json files[${idx}] fileName should be present`);
        if (!Array.isArray(file.benchmarks) || file.benchmarks.length !== 1)
          throw new Error(`Benchmark --format=compact-json files[${idx}] benchmarks length mismatch: ${JSON.stringify(file.benchmarks)}`);
      }
    }

    console.log("BenchmarkRunner: benchmark failure JSON output...");
    const failBench = join(tmp, "benchmark-fail.js");
    const failOut = join(tmp, "benchmark-fail.json");
    writeFileSync(failBench, microbenchModule(['group("fail", () => { bench("boom", () => { throw new Error("boom"); }); });']));
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), failBench, "--source-type=module", "--no-progress", "--format=json", `--output=${failOut}`],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode === 0) throw new Error("Failing benchmark JSON export should fail");
    }
    {
      const json = JSON.parse(readFileSync(failOut, "utf-8"));
      const file = json.files?.[0];
      if (json.ok !== false) throw new Error(`Failing benchmark run should mark top-level ok=false, got ${json.ok}`);
      if (file?.ok !== false) throw new Error(`Failing benchmark file should mark ok=false, got ${file?.ok}`);
      if (typeof file?.error?.message !== "string") throw new Error("Failing benchmark file should include shared error object");
    }
    console.log("BenchmarkRunner: generator cleanup preserves original benchmark failure...");
    const cleanupFailBench = join(tmp, "benchmark-cleanup-fail.js");
    const cleanupFailOut = join(tmp, "benchmark-cleanup-fail.json");
    writeFileSync(cleanupFailBench, microbenchModule([
      "const bodyErrorWins = {",
      "  *run() {",
      "    try {",
      '      yield () => { throw new Error("body failure"); };',
      "    } finally {",
      '      throw new Error("cleanup failure");',
      "    }",
      "  },",
      "}.run;",
      'group("cleanup", () => {',
      '  bench("body error wins", bodyErrorWins);',
      "});",
    ]));
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), cleanupFailBench, "--source-type=module", "--no-progress", "--format=json", `--output=${cleanupFailOut}`],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode === 0) throw new Error("Generator cleanup failure preservation benchmark should fail");
    }
    {
      assertPreservesBodyFailure(cleanupFailOut, "Generator cleanup");
    }
    console.log("BenchmarkRunner: deterministic generator cleanup preserves original benchmark failure...");
    const deterministicCleanupFailOut = join(tmp, "benchmark-cleanup-fail-deterministic.json");
    const deterministicCleanupProfileOut = join(tmp, "benchmark-cleanup-fail-profile.json");
    {
      const proc = Bun.spawnSync(
        [
          resolve(BENCHRUNNER),
          cleanupFailBench,
          "--source-type=module",
          "--profile-deterministic",
          "--profile=all",
          `--profile-output=${deterministicCleanupProfileOut}`,
          "--no-progress",
          "--format=json",
          `--output=${deterministicCleanupFailOut}`,
        ],
        { stdout: "pipe", stderr: "pipe", env: benchEnv, timeout: 120_000 },
      );
      if (proc.exitCode === 0) throw new Error("Deterministic generator cleanup failure preservation benchmark should fail");
    }
    {
      assertPreservesBodyFailure(deterministicCleanupFailOut, "Deterministic generator cleanup");
    }

    console.log("BenchmarkRunner: callback timeout is enforced...");
    {
      const timeoutSource = microbenchModule([
        'group("limit", () => {',
        '  bench("loop", () => { while (true) {} });',
        "});",
      ]);
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), "--source-type=module", "--no-progress", "--timeout=1"],
        {
          stdin: new TextEncoder().encode(timeoutSource),
          stdout: "pipe",
          stderr: "pipe",
          env: benchEnv,
          timeout: 10_000,
        },
      );
      if (proc.exitCode === 0) throw new Error("Benchmark callback timeout should fail");
    }

    console.log("BenchmarkRunner: stdin benchmark...");
    const stdinOutPath = join(tmp, "stdin.json");
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), "--source-type=module", "--no-progress", "--format=json", `--output=${stdinOutPath}`],
        {
          stdin: new TextEncoder().encode(stdinSource),
          stdout: "pipe",
          stderr: "pipe",
          env: benchEnv,
          timeout: 120_000,
        },
      );
      if (proc.exitCode !== 0) throw new Error(`Stdin benchmark exit ${proc.exitCode}: ${proc.stderr.toString()}`);
    }
    const stdinJson = readFileSync(stdinOutPath, "utf-8");
    {
      const json = JSON.parse(stdinJson);
      if (json.files?.[0]?.benchmarks?.[0]?.name !== "sum") throw new Error('Stdin JSON should contain benchmark name "sum"');
      if (json.totalBenchmarks !== 1) throw new Error(`Stdin JSON should contain totalBenchmarks: 1, got ${json.totalBenchmarks}`);
    }

    console.log("BenchmarkRunner: script-callable run avoids auto-run double measurement...");
    const repeatedRunOutPath = join(tmp, "repeated-run.json");
    {
      const repeatedRunSource = microbenchModuleWithExports("bench, group, run", [
        "let setupCount = 0;",
        "const failsIfMeasuredTwice = {",
        "  *run() {",
        "    setupCount++;",
        '    if (setupCount > 1) throw new Error("benchmark was measured more than once");',
        "    yield () => 1 + 1;",
        "  },",
        "}.run;",
        'group("twice", () => {',
        '  bench("sum", failsIfMeasuredTwice);',
        "});",
        "run();",
        "Goccia.gc();",
      ]);
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), "--source-type=module", "--no-progress", "--format=json", `--output=${repeatedRunOutPath}`],
        {
          stdin: new TextEncoder().encode(repeatedRunSource),
          stdout: "pipe",
          stderr: "pipe",
          env: benchEnv,
          timeout: 120_000,
        },
      );
      if (proc.exitCode !== 0) throw new Error(`Repeated benchmark run exit ${proc.exitCode}: ${proc.stderr.toString()}`);
    }
    {
      const json = JSON.parse(readFileSync(repeatedRunOutPath, "utf-8"));
      if (json.files?.[0]?.benchmarks?.[0]?.name !== "sum") throw new Error('Repeated benchmark JSON should contain benchmark name "sum"');
      if (json.totalBenchmarks !== 1) throw new Error(`Repeated benchmark JSON should contain totalBenchmarks: 1, got ${json.totalBenchmarks}`);
    }

    console.log("BenchmarkRunner: async generator benchmark...");
    const asyncGeneratorBcOutPath = join(tmp, "async-generator-bc.json");
    {
      const asyncGeneratorSource = microbenchModule([
        'group("async generator", () => {',
        "  const source = { async *values() { yield 1; yield 2; } };",
        '  bench("consume", async () => {',
        "      let sum = 0;",
        "      for await (const value of source.values()) sum = sum + value;",
        "      return sum;",
        "  });",
        "});",
      ]);
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), "--source-type=module", "--no-progress", "--format=json", `--output=${asyncGeneratorBcOutPath}`],
        {
          stdin: new TextEncoder().encode(asyncGeneratorSource),
          stdout: "pipe",
          stderr: "pipe",
          env: benchEnv,
          timeout: 120_000,
        },
      );
      if (proc.exitCode !== 0) throw new Error(`Bytecode async generator benchmark exit ${proc.exitCode}: ${proc.stderr.toString()}`);
    }
    const asyncGeneratorBcJson = JSON.parse(readFileSync(asyncGeneratorBcOutPath, "utf-8"));
    const asyncGeneratorBench = (asyncGeneratorBcJson.files ?? [])
      .flatMap((file: { benchmarks?: Array<Record<string, unknown>> }) => file.benchmarks ?? [])
      .find((bench: Record<string, unknown>) => bench.name === "consume");
    if (!asyncGeneratorBench) throw new Error('Bytecode async generator JSON should contain benchmark named "consume"');
    if (typeof asyncGeneratorBench.opsPerSec !== "number" || asyncGeneratorBench.opsPerSec <= 0) {
      throw new Error("Bytecode async generator benchmark should report positive opsPerSec");
    }

    console.log("BenchmarkRunner: no valid benchmarks fail...");
    const emptyBcOutPath = join(tmp, "empty-bc.json");
    {
      const proc = Bun.spawnSync(
        [resolve(BENCHRUNNER), "--source-type=module", "--no-progress", "--format=json", `--output=${emptyBcOutPath}`],
        {
          stdin: new TextEncoder().encode("const value = 1;\n"),
          stdout: "pipe",
          stderr: "pipe",
          env: benchEnv,
          timeout: 120_000,
        },
      );
      if (proc.exitCode === 0) throw new Error("Bytecode benchmark with no valid results should fail");
    }
    {
      const json = JSON.parse(readFileSync(emptyBcOutPath, "utf-8"));
      const file = json.files?.[0];
      if (json.ok !== false) throw new Error(`No-valid benchmark run should mark top-level ok=false, got ${json.ok}`);
      if (file?.ok !== false) throw new Error(`No-valid benchmark file should mark ok=false, got ${file?.ok}`);
      if (typeof file?.error?.message !== "string") throw new Error("No-valid benchmark file should include shared error object");
    }
  } finally {
    clean(tmp);
  }
});

// ============================================================================
// GocciaREPL
// ============================================================================

await section("BenchmarkRunner: a rejection a bench body leaves is forgotten, not kept alive...", async () => {
  const tmp = makeTmp();
  try {
    // A benchmark measures and does not assert, and its bodies run after the
    // engine's own run has ended. A promise left rejected there used to stay
    // rooted past the engine's life, and the next collection walked into it.
    const file = join(tmp, "rejects.js");
    writeFileSync(
      file,
      microbenchModule([
        'group("rejections", () => {',
        '  bench("leaves a rejection", () => { Promise.reject("err"); });',
        "});",
      ]),
    );
    for (const sourceType of [[], ["--source-type=module"]]) {
      const proc = Bun.spawnSync([BENCHRUNNER, file, ...sourceType], { stdout: "pipe", stderr: "pipe" });
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode !== 0 || !output.includes("leaves a rejection") || /violation|Error:/i.test(output))
        throw new Error(`BenchmarkRunner (${sourceType.join(" ")}) should run a bench that leaves a rejection, got exit ${proc.exitCode}: ${output.slice(-600)}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("REPL: banner...", async () => {
  const out = await $`echo '' | ${REPL} 2>&1`.text();
  if (!out.includes("Goccia REPL")) throw new Error(`Banner should contain "Goccia REPL", got: ${out.slice(0, 200)}`);
  if (!out.includes("(bytecode)")) throw new Error(`Banner should contain "(bytecode)", got: ${out.slice(0, 200)}`);
});

await section("REPL: expression evaluation...", async () => {
  const out = await $`echo '2 + 2;' | ${REPL} 2>&1`.text();
  if (!out.includes("4")) throw new Error(`Expression 2+2 should produce 4, got: ${out}`);
});

await section("REPL: Maps, Sets and RegExps display their contents, whatever a script replaced...", async () => {
  // the display (host.js's REPL formatter) brands values through captured getters and joins with captured methods
  const input = [
    "Array.prototype.join = () => 'patched';",
    "String.prototype.padStart = () => 'patched';",
    "new Map([[1, 'a']]);",
    "new Set([2]);",
    "/x/g;",
    "",
  ].join("\n");
  const out = await $`printf '%s' ${input} | ${REPL} 2>&1`.text();
  // each result on a line of its own (the input lines echo the source, /x/g; among them); where the input is not
  // echoed (Windows) a result line starts with the prompt
  const lines = normalizeLineEndings(out).split("\n").map((line) => line.replace(/^> /, "").trim());
  for (const shown of ["Map(1) { 1 => 'a' }", "Set(1) { 2 }", "/x/g"])
    if (!lines.includes(shown)) throw new Error(`REPL should display ${shown}, got: ${out}`);
});

await section("REPL: ASI mode...", async () => {
  const out = await $`printf 'const x = 5\nx\n' | ${REPL} --compat-asi 2>&1`.text();
  if (!out.includes("5")) throw new Error(`ASI mode should produce 5, got: ${out}`);
});

await section("REPL: error recovery...", async () => {
  const out = await $`printf 'const x = ;\n2 + 2;\n' | ${REPL} 2>&1`.text();
  if (!out.includes("4")) throw new Error(`After error, second expression should produce 4, got: ${out}`);
});

// The lines of a REPL session's output, each without the prompt a REPL that
// does not echo piped input prints its output after.
function replOutputLines(stdout: string): string[] {
  return normalizeLineEndings(stdout).split("\n").map((line) => line.replace(/^(> )+/, ""));
}

await section("REPL: a spent execution limit leaves the session usable and takes the line's queued work with it...", async () => {
  for (const [flag, diagnostic] of [
    ["--max-instructions=1000", "Fatal error: Execution exceeded instruction limit of 1000"],
    ["--timeout=100ms", "Fatal error: file timed out after 100ms"],
  ]) {
    const proc = Bun.spawnSync([REPL, "--compat-while-loops", flag], {
      stdin: new TextEncoder().encode(
        'Promise.resolve(1).then(() => console.log("JOB FROM ABORTED LINE")); setTimeout(() => console.log("TIMER FROM ABORTED LINE"), 0); while (true) {}\n6 * 7;\n',
      ),
      stdout: "pipe",
      stderr: "pipe",
      timeout: 10_000,
    });
    const stdout = proc.stdout.toString();
    const stderr = proc.stderr.toString();
    const lines = replOutputLines(stdout);
    if (proc.exitCode !== 0 || !lines.includes("42") || !`${stdout}\n${stderr}`.includes(diagnostic))
      throw new Error(`REPL did not recover after ${flag}: ${stdout}\n${stderr}`);
    // The aborted line's job and timer never run, not even with the next line.
    if (lines.includes("JOB FROM ABORTED LINE") || lines.includes("TIMER FROM ABORTED LINE"))
      throw new Error(`REPL ran an aborted line's queued work after ${flag}: ${stdout}\n${stderr}`);
  }
});

await section("REPL: a line that throws takes its queued jobs and timers with it...", async () => {
  const proc = Bun.spawnSync([REPL], {
    stdin: new TextEncoder().encode(
      'Promise.resolve().then(() => console.log("JOB FROM THROWN LINE")); setTimeout(() => console.log("TIMER FROM THROWN LINE"), 0); throw new Error("boom")\n1 + 1\n',
    ),
    stdout: "pipe",
    stderr: "pipe",
    timeout: 10_000,
  });
  const stdout = proc.stdout.toString();
  const stderr = proc.stderr.toString();
  const lines = replOutputLines(`${stdout}\n${stderr}`);
  if (proc.exitCode !== 0 || !lines.includes("2") || !lines.includes("Error: boom"))
    throw new Error(`REPL did not report the thrown line and go on: ${stdout}\n${stderr}`);
  if (lines.includes("JOB FROM THROWN LINE") || lines.includes("TIMER FROM THROWN LINE"))
    throw new Error(`REPL ran a thrown line's queued work with the next line: ${stdout}\n${stderr}`);
});

await section("REPL: a timer callback that throws is reported like a line that throws, and the session continues...", async () => {
  // Without a test runner a timer's exception is an uncaught error, as a
  // throwing queued callback is: the line fails with it, located where it
  // was thrown, and the timers behind it go with the line (Node stops at the
  // first one too).
  const proc = Bun.spawnSync([REPL], {
    stdin: new TextEncoder().encode(
      'setTimeout(() => console.log("TIMER " + "BEFORE"), 0); setTimeout(() => { throw new Error("from a timer") }, 0); setTimeout(() => console.log("TIMER " + "AFTER"), 0); "line " + "value"\n6 * 7\n',
    ),
    stdout: "pipe",
    stderr: "pipe",
    timeout: 10_000,
  });
  const stdout = proc.stdout.toString();
  const stderr = proc.stderr.toString();
  const lines = replOutputLines(`${stdout}\n${stderr}`);
  if (proc.exitCode !== 0 || !lines.includes("Error: from a timer") || !lines.includes("42"))
    throw new Error(`REPL did not report the timer's exception and go on: ${stdout}\n${stderr}`);
  if (!stdout.includes("--> REPL:1:"))
    throw new Error(`REPL did not locate the timer's exception: ${stdout}\n${stderr}`);
  if (!lines.includes("TIMER BEFORE") || lines.includes("TIMER AFTER") || lines.includes("line value"))
    throw new Error(`REPL should run the timers before the throw and drop the rest: ${stdout}\n${stderr}`);
});

await section("REPL: an unhandled promise rejection is reported and the session continues...", async () => {
  const out = await $`printf 'Promise.reject(new Error("repl rejection"));\n6 * 7;\n' | ${REPL} 2>&1`.text();
  // Reported as an uncaught error, not echoed as a value. Where the terminal
  // does not echo piped input the report follows the prompt on its line.
  if (!normalizeLineEndings(out).split("\n").some((line) => line.endsWith("Error: repl rejection")) || out.includes("Promise {"))
    throw new Error(`REPL should report the unhandled rejection, got: ${out}`);
  if (!normalizeLineEndings(out).split("\n").some((line) => line.endsWith("42")))
    throw new Error(`REPL should keep evaluating after an unhandled rejection, got: ${out}`);

  // A line that fails takes what it left rejected with it: the next line is
  // not blamed for it.
  const next = await $`printf 'Promise.reject(new Error("left by a failing line")); throw new Error("line throws");\n10 + 1;\n' | ${REPL} 2>&1`.text();
  if (!next.includes("Error: line throws") || !normalizeLineEndings(next).split("\n").some((line) => line.endsWith("11")) || next.includes("Error: left by a failing line"))
    throw new Error(`REPL should not carry a failed line's rejection into the next line, got: ${next}`);
});

await section("REPL: an uncaught bytecode throw prints its location, code frame and suggestion...", async () => {
  // A guest throw escapes the VM as EGocciaBytecodeThrow; the REPL renders it
  // like the runner does rather than as a bare `Error: <message>` line.
  const src = 'null.x\nthrow new TypeError("boom")\n';
  const proc = Bun.spawnSync([REPL], {
    stdin: new TextEncoder().encode(src),
    stdout: "pipe",
    stderr: "pipe",
  });
  const out = normalizeLineEndings(`${proc.stdout.toString()}${proc.stderr.toString()}`);
  const lines = out.split("\n");
  if (proc.exitCode !== 0)
    throw new Error(`REPL uncaught-throw session failed: ${out}`);
  if (out.includes("Error: TypeError"))
    throw new Error(`REPL should not print a bare "Error: <message>" line for a guest throw, got: ${out}`);
  for (const expected of [
    "TypeError: Cannot read properties of null (reading 'x')",
    "  Suggestion: check that the value is not null or undefined before accessing properties",
    "  --> REPL:1:6",
    "   1 | null.x",
    "TypeError: boom",
    "  --> REPL:1:7",
    '   1 | throw new TypeError("boom")',
  ]) {
    if (!lines.some((line) => line.endsWith(expected)))
      throw new Error(`REPL uncaught throw should print ${JSON.stringify(expected)}, got: ${out}`);
  }
});

await section("REPL: repeated tagged template execution...", async () => {
  const src = [
    "globalThis.tag = (strings) => { globalThis.firstTemplate = strings; return strings[0]; }; tag`first`;",
    'globalThis.tag = (strings) => globalThis.firstTemplate === strings ? "stale" : strings[0]; tag`second`;',
  ].join("\n") + "\n";

  const proc = Bun.spawnSync([REPL], {
    stdin: new TextEncoder().encode(src),
    stdout: "pipe",
    stderr: "pipe",
  });
  const out = `${proc.stdout.toString()}${proc.stderr.toString()}`;
  if (proc.exitCode !== 0)
    throw new Error(`REPL tagged-template run failed: ${out}`);
  if (!out.includes("'first'") || !out.includes("'second'") ||
      out.includes("'stale'"))
    throw new Error(`REPL should keep repeated parse template sites distinct, got: ${out}`);
});

// ============================================================================
// GocciaRunner sandbox mode
// ============================================================================

await section("Runner: eval is absent in host and sandbox mode, even with the other dynamic-code switches...", async () => {
  // eval is an engine option only (EnableEval, #2065): no flag or config key
  // installs it, so neither mode exposes it, nor does a ShadowRealm child,
  // even after the script defines a global named eval itself.
  const probe = [
    'console.log("eval:" + typeof eval + ":" + ("eval" in globalThis));',
    'if (typeof ShadowRealm === "function") {',
    '  console.log("child:" + new ShadowRealm().evaluate("typeof eval"));',
    '  globalThis.eval = () => "fake";',
    '  console.log("child-after-own-eval:" + new ShadowRealm().evaluate("typeof eval"));',
    "}",
    "",
  ].join("\n");
  const host = Bun.spawnSync(
    [RUNNER, "--unsafe-function-constructor", "--unsafe-shadowrealm"],
    { stdin: new TextEncoder().encode(probe), stdout: "pipe", stderr: "pipe" },
  );
  const hostOut = host.stdout.toString();
  if (host.exitCode !== 0 || !containsLine(hostOut, "eval:undefined:false") ||
      !containsLine(hostOut, "child:undefined") ||
      !containsLine(hostOut, "child-after-own-eval:undefined"))
    throw new Error(`Runner host mode exposed eval (exit ${host.exitCode}): ${hostOut}${host.stderr.toString()}`);

  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [{ path: "/main.js", text: probe }]);
    const sandbox = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const sandboxOut = sandbox.stdout.toString();
    if (sandbox.exitCode !== 0 || !containsLine(sandboxOut, "eval:undefined:false"))
      throw new Error(`Runner sandbox mode exposed eval (exit ${sandbox.exitCode}): ${sandboxOut}${sandbox.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a thrown stack cannot read a host file into the diagnostic...", async () => {
  // A code frame's source must come from what the engine parsed, not from a
  // path lifted out of a script-controlled `stack` string. In the sandbox this
  // is load-bearing: reading such a path would bypass the sandbox.fs.path
  // capability gate and hand guest code the contents of any host file through
  // the reported ErrorMessage/ErrorOutput.
  const tmp = makeNativeTmp();
  try {
    const secretPath = join(tmp, "HOST_SECRET.txt");
    const secretMarker = "SANDBOX_HOST_SECRET_LEAKED";
    writeFileSync(secretPath, `${secretMarker}\nsecond line\n`);
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          `const forged = { name: "Error", message: "forged", stack: "Error: forged\\n    at f (${secretPath.replace(/\\/g, "\\\\")}:1:1)" };`,
          "throw forged;",
        ].join("\n"),
      },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const combined = proc.stdout.toString() + proc.stderr.toString();
    if (combined.includes(secretMarker))
      throw new Error(
        `SECURITY: Sandbox mode leaked a host file named by a thrown stack: ${combined}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Runner: an aborted fetch frees its slot at once, so requests queued behind aborted ones start...", async () => {
  // docs/built-ins-fetch.md: each host thread runs at most 16 requests, and an
  // abort stops the request's worker wherever it waits on the network, so its
  // slot frees within one poll (#2216). Sixteen requests to a server that
  // accepts and never answers hold every slot, plus four waiting their turn;
  // once all are aborted, a request to a server that answers starts and is
  // answered at once. Over https the aborted requests wait in their TLS
  // handshakes (OpenSSL, SecureTransport or SChannel). The first runs have no
  // deadline, so the hung sockets have no timeout; the last has a run
  // deadline, which sends each connection attempt through a thread of its own.
  // Then the same through the test runner's per-test timeout.
  let connections = 0;
  const silent = Bun.listen({ hostname: "127.0.0.1", port: 0, socket: { open() { connections++; }, data() {} } });
  const answering = Bun.serve({ hostname: "127.0.0.1", port: 0, fetch: () => new Response("ok") });
  const tmp = makeNativeTmp();
  try {
    const cases: [string, string[]][] = [
      ["http", []],
      ["https", []],
      ["http", ["--timeout=20000"]],
    ];
    for (const [scheme, extra] of cases) {
      connections = 0;
      const hung = `${scheme}://127.0.0.1:${silent.port}/`;
      writeFileSync(
        join(tmp, "slots.js"),
        [
          "const controllers = Array.from({ length: 20 }, () => new AbortController());",
          `const aborted = controllers.map((c) => fetch(${JSON.stringify(hung)}, { signal: c.signal }).then(() => "ok", (e) => e.name));`,
          // Let the sixteen running requests connect and block before the aborts.
          "Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 1000);",
          "for (const c of controllers) c.abort();",
          "console.log((await Promise.all(aborted)).every((r) => r === 'AbortError'));",
          "const started = Date.now();",
          `const response = await fetch(${JSON.stringify(`http://127.0.0.1:${answering.port}/`)});`,
          "console.log(response.status, Date.now() - started < 2000);",
          "",
        ].join("\n"),
      );
      const run = Bun.spawn([RUNNER, `--allow-net=127.0.0.1`, ...extra, join(tmp, "slots.js")], {
        stdout: "pipe",
        stderr: "pipe",
        timeout: 30_000,
      });
      const out = await new Response(run.stdout).text();
      const err = await new Response(run.stderr).text();
      await run.exited;
      const lines = normalizeLineEndings(out).split("\n").slice(0, 2);
      const label = `${scheme} ${extra.join(" ")}`.trim();
      if (JSON.stringify(lines) !== JSON.stringify(["true", "200 true"]))
        throw new Error(`${label}: the request after the aborted ones should be answered at once: got ${JSON.stringify(lines)} ${err}`);
      if (connections !== 16)
        throw new Error(`${label}: sixteen requests should have run and the waiting four never connected: ${connections} connections`);
    }

    // A timed-out test drops its requests as an abort does: sixteen tests that
    // each time out on the silent server leave the last test the slots. The
    // per-test timeout also gives each socket a timeout, 100 ms plus 2 s of
    // slack, which the sixteen tests end well before.
    const suite = join(tmp, "slots.test.js");
    const lines = ['describe("slots", () => {'];
    for (const i of Array.from({ length: 16 }, (_, k) => k))
      lines.push(`  test("hangs ${i}", async () => { await fetch("http://127.0.0.1:${silent.port}/${i}"); });`);
    lines.push(`  test("still fetches", async () => { expect((await fetch("http://127.0.0.1:${answering.port}/")).status).toBe(200); });`);
    lines.push("});", "");
    writeFileSync(suite, lines.join("\n"));
    const reportPath = join(tmp, "slots.json");
    const tests = Bun.spawn(
      [resolve(TESTRUNNER), suite, "-P", "--allow-net=127.0.0.1", "--test-timeout=100", "--no-progress", `--output=${reportPath}`],
      { stdout: "pipe", stderr: "pipe", timeout: 60_000 },
    );
    await new Response(tests.stdout).text();
    await tests.exited;
    const report = JSON.parse(readFileSync(reportPath, "utf-8"));
    const failures: string[] = report.files?.[0]?.failedTests ?? [];
    if (report.failed !== 16 || report.passed !== 1)
      throw new Error(`16 tests timed out on a silent server should leave the last test a slot, got ${report.passed}/${report.failed}: ${failures.join(", ")}`);
  } finally {
    silent.stop(true);
    answering.stop(true);
    clean(tmp);
  }
});

// A run the memory limit ended: the RangeError of a refusal, or, once eight
// refusals in a row freed nothing, the uncatchable Live heap error (ADR 0185)
// or, when they were reservations', the allocation error (ADR 0210).
// Each request whose reservation is refused is rejected on its own, so a script
// that keeps issuing requests reaches the eighth.
const REFUSED_RESERVATION = /An allocation of \d+ bytes does not fit under the memory limit of \d+ bytes/;
const LIVE_HEAP_OVER_LIMIT = /Live heap of \d+ bytes exceeds the memory limit of \d+ bytes/;
function refusedByMemoryLimit(out: string): boolean {
  return (out.includes("RangeError") && out.includes("memory limit")) ||
    LIVE_HEAP_OVER_LIMIT.test(out) ||
    REFUSED_RESERVATION.test(out);
}

async function runFetchScript(tmp: string, name: string, lines: string[], extra: string[] = []) {
  const script = join(tmp, name);
  writeFileSync(script, [...lines, ""].join("\n"));
  // spawned asynchronously: the server answers from this process's event loop
  const run = Bun.spawn([resolve(RUNNER), script, "--allow-net=127.0.0.1", ...extra], {
    stdout: "pipe",
    stderr: "pipe",
    timeout: 60_000,
  });
  const out = (await new Response(run.stdout).text()) + (await new Response(run.stderr).text());
  await run.exited;
  return { out, exitCode: run.exitCode };
}

await section("Runner: the run's deadline ends a run whose requests are waiting for a worker...", async () => {
  const silent = Bun.listen({ hostname: "127.0.0.1", port: 0, socket: { data() {} } });
  const tmp = makeNativeTmp();
  try {
    const url = `http://127.0.0.1:${silent.port}/`;
    const started = Date.now();
    const { out, exitCode } = await runFetchScript(
      tmp,
      "deadline.js",
      [`await Promise.all(Array.from({ length: 40 }, () => fetch(${JSON.stringify(url)})));`, 'console.log("answered");'],
      ["--timeout=500"],
    );
    if (exitCode === 0 || !out.includes("timed out after 500ms") || out.includes("answered"))
      throw new Error(`--timeout should end the run with waiting requests (exit ${exitCode}):\n${out}`);
    if (Date.now() - started > 20_000) throw new Error("the run should end at its deadline");
  } finally {
    silent.stop(true);
    clean(tmp);
  }
});

await section("Runner: a waiting request's storage counts against --max-memory...", async () => {
  // 2000 requests with a 64 KiB header each wait behind 16 that never get an
  // answer. Their host-side copies (~256 MiB) are charged against the limit, so
  // the run ends with the memory-limit error instead of growing without bound.
  const silent = Bun.listen({ hostname: "127.0.0.1", port: 0, socket: { data() {} } });
  const tmp = makeNativeTmp();
  try {
    const url = `http://127.0.0.1:${silent.port}/`;
    const script = join(tmp, "memory.js");
    writeFileSync(script, [
      'const big = "v".repeat(64 * 1024);',
      `const requests = Array.from({ length: 2000 }, () => fetch(${JSON.stringify(url)}, { headers: { "x-big": big } }));`,
      'console.log("loop-done");',
      "await Promise.all(requests);",
      'console.log("answered");',
      "",
    ].join("\n"));
    const run = await runWithPeakRss([resolve(RUNNER), script, "--allow-net=127.0.0.1", "--max-memory=16MiB", "--timeout=20s"]);
    if (run.exitCode === 0 || !refusedByMemoryLimit(run.output))
      throw new Error(`the waiting requests should exhaust --max-memory (exit ${run.exitCode}):\n${run.output}`);
    // a line of its own: an uncaught error's source excerpt can show the line that prints the word
    if (containsLine(run.output, "loop-done"))
      throw new Error(`the memory limit should end the run before all 2000 calls are made:\n${run.output}`);
    assertPeakRssBelow(run, "waiting fetch requests under --max-memory=16MiB", 160 * 1024 * 1024);
  } finally {
    silent.stop(true);
    clean(tmp);
  }
});

await section("Runner: a waiting request is charged for its URL as percent-encoded, not as written...", async () => {
  // Each "€" in the path is one UTF-16 unit as written and nine ("%E2%82%AC")
  // once the request URL is normalized, which is the copy a waiting request
  // keeps: 200 of them hold about 69 MiB, past a 32 MiB limit, while their
  // URLs as written would fit.
  const silent = Bun.listen({ hostname: "127.0.0.1", port: 0, socket: { data() {} } });
  const tmp = makeNativeTmp();
  try {
    const url = `http://127.0.0.1:${silent.port}/`;
    const { out, exitCode } = await runFetchScript(
      tmp,
      "encoded.js",
      [
        `const url = ${JSON.stringify(url)} + "\u20ac".repeat(20000);`,
        "const requests = Array.from({ length: 200 }, () => fetch(url));",
        'console.log("loop-done");',
        "await Promise.all(requests);",
        'console.log("answered");',
      ],
      ["--max-memory=32MiB", "--timeout=20s"],
    );
    // The refusal is the request's own reservation, and the eighth in a row ends the run (ADR 0210) while the
    // loop is still making calls: 200 requests would need about 69 MiB.
    if (exitCode === 0 || !REFUSED_RESERVATION.test(out))
      throw new Error(`the waiting requests' encoded URLs should exhaust --max-memory (exit ${exitCode}):\n${out}`);
    if (containsLine(out, "loop-done"))
      throw new Error(`the eighth refused reservation should end the run before all 200 calls are made:\n${out}`);
  } finally {
    silent.stop(true);
    clean(tmp);
  }
});

/** Runs `script` with --output=json and returns the bytes the whole run allocated (-1 when the JSON has none);
 *  throws with `what` when the run does not exit 0. */
function allocatedDuringRun(script: string, what: string): number {
  const run = Bun.spawnSync([resolve(RUNNER), "--output=json", script], { stdout: "pipe", stderr: "pipe", timeout: 30_000 });
  if (run.exitCode !== 0)
    throw new Error(`${what} (exit ${run.exitCode}):\n${run.stdout.toString()}${run.stderr.toString()}`);
  return JSON.parse(run.stdout.toString()).memory?.gc?.allocatedDuringRunBytes ?? -1;
}

await section("Runner: a fetch of a network URL builds no URL object to read its scheme...", async () => {
  // fetch reads the scheme from the string and builds a URL object only for a data: URL. Before #2737 every call
  // built one and dropped it, about 352 KiB for this URL: twenty refused calls allocated 7.4 MiB, against about
  // 0.5 MiB now, most of it what an empty script allocates.
  const tmp = makeNativeTmp();
  try {
    const script = join(tmp, "denied-no-url-alloc.js");
    writeFileSync(
      script,
      [
        'const url = "http://blocked.invalid/" + "\\u20ac".repeat(20000);',
        "await Promise.all(Array.from({ length: 20 }, () => fetch(url).catch(() => {})));",
        "",
      ].join("\n"),
    );
    const allocated = allocatedDuringRun(script, "the refused fetches should be caught");
    if (allocated < 0 || allocated >= 2 * 1024 * 1024)
      throw new Error(`twenty refused fetches should allocate less than 2 MiB, got allocatedDuringRunBytes=${allocated}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner: Headers does not copy a large header value character by character...", async () => {
  // normalizeValue returns the string directly when there is no surrounding HTTP whitespace, and slices it otherwise.
  // Before #2847 it copied every character in a loop, allocating about 2.3 MiB of string views and buffers per
  // 64 KiB value (about 186 MiB for these 80 values; the whole run allocates about 1 MiB now). A record and a
  // sequence init are converted by different code before the shared fill, so both are measured. The padded value
  // is one flat string (JSON.parse), whose slice shares its characters: one built by concatenation is still copied
  // by the engine's substring (#2855), and 40 of those would not fit the bound.
  const tmp = makeNativeTmp();
  try {
    const script = join(tmp, "headers-no-char-copy.js");
    writeFileSync(
      script,
      [
        'const big = "v".repeat(64 * 1024);',
        'const padded = JSON.parse("\\"  " + big + "  \\"");',
        'for (const _ of Array.from({ length: 20 })) {',
        '  const a = new Headers({ "x-big": big });',
        '  const b = new Headers({ "x-pad": padded });',
        '  const c = new Headers([["x-big", big], ["x-pad", padded]]);',
        '  if (a.get("x-big").length !== big.length || b.get("x-pad").length !== big.length) throw new Error("mismatch");',
        '  if (c.get("x-big").length !== big.length || c.get("x-pad").length !== big.length) throw new Error("mismatch");',
        "}",
        "",
      ].join("\n"),
    );
    const allocated = allocatedDuringRun(script, "Headers normalization should succeed");
    if (allocated < 0 || allocated >= 2 * 1024 * 1024)
      throw new Error(`a run with eighty 64 KiB header values should allocate less than 2 MiB in all, got allocatedDuringRunBytes=${allocated}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner: refused fetches with a large plain header value end at the memory limit...", async () => {
  // A run ends at the eighth refusal in a row, of either kind, and a row starts again when a refusal, or a later
  // collection that ends within the limit, leaves less live than the last refusal did (ADR 0210). Before #2847
  // normalizeValue's per-character copy took the heap over the limit: the calls were refused at the next safe point,
  // and the collection after each, which freed that copy, left less and started the row again. Traced on that code,
  // this loop got 190 refusals and never two in a row, made all 300 calls and then waited on the accepted requests
  // until --timeout. A plain value is no longer copied: what is refused is the request's own reservation, the call
  // leaves nothing behind for a collection to free, and the eighth refusal ends the run. Which kind the eighth is
  // depends on the heap's accounting to the byte (ADR 0210): a refused reservation at this limit, a refusal at a
  // safe point at a few others (23,808 KiB on macOS arm64). Either uncatchable ending passes, a caught RangeError
  // alone does not.
  const silent = Bun.listen({ hostname: "127.0.0.1", port: 0, socket: { data() {} } });
  const tmp = makeNativeTmp();
  try {
    const url = `http://127.0.0.1:${silent.port}/`;
    const { out, exitCode } = await runFetchScript(
      tmp,
      "unretained-large-header.js",
      [
        'const big = "v".repeat(64 * 1024);',
        "for (const _ of Array.from({ length: 300 })) {",
        `  fetch(${JSON.stringify(url)}, { headers: { "x-big": big } }).catch(() => {});`,
        "  await Promise.resolve();",
        "}",
        'console.log("loop-done");',
      ],
      ["--max-memory=16MiB", "--timeout=20s"],
    );
    if (exitCode === 0 || !(REFUSED_RESERVATION.test(out) || LIVE_HEAP_OVER_LIMIT.test(out)))
      throw new Error(`the eighth refusal in a row should end the run at --max-memory (exit ${exitCode}):\n${out}`);
    if (containsLine(out, "loop-done"))
      throw new Error(`the eighth refusal should end the run before all 300 calls are made:\n${out}`);
  } finally {
    silent.stop(true);
    clean(tmp);
  }
});

await section("Runner: a virtual module's imports are held to the read policy, as the script's are...", async () => {
  // A config's virtual module runs under the script's capability set: an
  // import of a host file outside the project is refused for it, as for the
  // entry, statically and dynamically alike.
  const tmp = makeNativeTmp();
  try {
    const outside = join(tmp, "outside");
    const proj = join(tmp, "proj");
    mkdirSync(outside, { recursive: true });
    mkdirSync(proj, { recursive: true });
    const secret = join(outside, "secret.json").replace(/\\/g, "/");
    writeFileSync(join(outside, "secret.json"), '{"secret":42}');
    writeFileSync(
      join(proj, "goccia.json"),
      JSON.stringify({
        modules: {
          "virt:x": { content: `export const load = () => import(${JSON.stringify(secret)}, { with: { type: "json" } });` },
          "virt:y": { content: `import s from ${JSON.stringify(secret)} with { type: "json" }; export const s2 = s;` },
        },
      }),
    );
    writeFileSync(
      join(proj, "main.js"),
      [
        'try { await (await import("virt:x")).load(); console.log("dynamic read"); } catch (e) { console.log("dynamic", e.name); }',
        'try { await import("virt:y"); console.log("static read"); } catch (e) { console.log("static", e.name); }',
        "export {};",
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync([resolve(RUNNER), join(proj, "main.js")], { cwd: proj, stdout: "pipe", stderr: "pipe" });
    const lines = proc.stdout.toString().split(/\r?\n/).slice(0, 2);
    const expected = ["dynamic PermissionDenied", "static PermissionDenied"];
    if (JSON.stringify(lines) !== JSON.stringify(expected))
      throw new Error(
        `SECURITY: a virtual module read a host file outside the project: expected ${JSON.stringify(expected)}, got ${JSON.stringify(lines)} ${proc.stderr.toString()}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Runner JSON output: a module definition that cannot apply fails the file inside the envelope...", async () => {
  // A configuration error before the file runs is the file's error in the
  // report: nothing is printed ahead of the envelope, and ok is false.
  const tmp = makeNativeTmp();
  try {
    const entry = join(tmp, "ok.js");
    writeFileSync(entry, "console.log(1);\n");
    for (const flag of ["--module=x", `--modules=${join(tmp, "missing-manifest.json")}`]) {
      const proc = Bun.spawnSync([RUNNER, "--output=json", flag, entry], { stdout: "pipe", stderr: "pipe" });
      const out = proc.stdout.toString();
      if (!out.startsWith("{"))
        throw new Error(`${flag}: the JSON envelope should be the whole output, got: ${out}`);
      const report = JSON.parse(out);
      if (report.ok !== false || proc.exitCode !== 1 || !report.error || !report.error.message)
        throw new Error(`${flag}: the envelope should report the failure, got exit ${proc.exitCode} ${out}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner: importing a module again after its dependency failed to load rejects again, without a crash...", async () => {
  // A module whose dependency did not load stays in the module map with that
  // dependency missing. The next import must load its requests again (and
  // fail the same way, or succeed once the dependency is there), not link the
  // half-loaded record: that used to end the run with an access violation.
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "missing-dep.mjs"), 'import "./not-there.mjs";\nexport const x = 1;\n');
    writeFileSync(join(tmp, "bad.json"), "{ not json\n");
    writeFileSync(join(tmp, "bad-dep.mjs"), 'import data from "./bad.json" with { type: "json" };\nexport const x = data;\n');
    writeFileSync(
      join(tmp, "main.mjs"),
      [
        // Literal specifiers: a computed import needs a read grant.
        "const tryImport = async (spec, attempt, load) => {",
        "  try { await load(); console.log(spec, attempt, 'loaded'); } catch (e) { console.log(spec, attempt, e.name); }",
        "};",
        "for (const attempt of [1, 2]) await tryImport('./missing-dep.mjs', attempt, () => import('./missing-dep.mjs'));",
        "for (const attempt of [1, 2]) await tryImport('./bad-dep.mjs', attempt, () => import('./bad-dep.mjs'));",
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync([RUNNER, join(tmp, "main.mjs")], { stdout: "pipe", stderr: "pipe" });
    const lines = proc.stdout.toString().split(/\r?\n/).slice(0, 4);
    const expected = [
      "./missing-dep.mjs 1 Error",
      "./missing-dep.mjs 2 Error",
      "./bad-dep.mjs 1 SyntaxError",
      "./bad-dep.mjs 2 SyntaxError",
    ];
    if (proc.exitCode !== 0 || JSON.stringify(lines) !== JSON.stringify(expected))
      throw new Error(
        `Re-importing a module with a failed dependency should reject each time: expected ${JSON.stringify(expected)}, got exit ${proc.exitCode} ${JSON.stringify(lines)} ${proc.stderr.toString()}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: import.meta.url and import.meta.resolve name sandbox paths, with no host drive...", async () => {
  // A sandbox's paths are its own, rooted at /: on Windows a host path
  // expansion would put the current drive in front (file:///C:/main.js).
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/app/main.js",
        text: [
          "console.log(import.meta.url);",
          'console.log(import.meta.resolve("./lib/x.js"));',
          'console.log(import.meta.resolve("../../up.js"));',
          'console.log(import.meta.resolve("/abs/y.js"));',
          'console.log(import.meta.resolve("./dir/"));',
          'console.log(import.meta.resolve("./a\\\\b.js"));',
          'console.log(import.meta.resolve("./caf\\u00e9.js"));',
        ].join("\n"),
      },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/app/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const lines = proc.stdout.toString().split(/\r?\n/).slice(0, 7);
    const expected = [
      "file:///app/main.js",
      "file:///app/lib/x.js",
      "file:///up.js",
      "file:///abs/y.js",
      "file:///app/dir/",
      "file:///app/a/b.js",
      "file:///app/caf%C3%A9.js",
    ];
    if (proc.exitCode !== 0 || JSON.stringify(lines) !== JSON.stringify(expected))
      throw new Error(
        `Sandbox import.meta should name sandbox paths: expected ${JSON.stringify(expected)}, got exit ${proc.exitCode} ${JSON.stringify(lines)} ${proc.stderr.toString()}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a nested isolated child cannot read the parent's module source...", async () => {
  // Regression for the disclosure the source registry introduced: the parent
  // imports a module (registering its source), then runs an ISOLATED child
  // seeded with only its own file. The child forges a frame naming the parent's
  // module. Because a code frame is bound to engine-recorded provenance (never
  // the guest `.stack`) and each engine has its own source scope, the child gets
  // no frame and the parent module's source never crosses the boundary — even
  // though the child's own filesystem correctly cannot open that path either.
  const tmp = makeNativeTmp();
  try {
    // Appears ONLY as /parent_secret.js's source content; never in the child's
    // own code or the forged stack string, so any occurrence in output is a leak.
    const leakMarker = "LEAKED_PARENT_SOURCE_XZ";
    // The child names the parent module in a forged stack but never contains the
    // leak marker itself. It first proves it cannot read that path through its
    // own (isolated) filesystem, so the only channel under test is the code
    // frame.
    const childForge = [
      'import fs from "fs";',
      "let childCanRead = true;",
      "try { fs.readFileSync('/parent_secret.js'); } catch (e) { childCanRead = false; }",
      "console.log('childCanRead:' + childCanRead);",
      'const forged = { name: "Error", message: "child forged", stack: "Error: child forged\\n    at f (/parent_secret.js:1:1)" };',
      "throw forged;",
    ].join("\n");
    const tree = writeSandboxTree(tmp, [
      {
        path: "/parent_secret.js",
        text: `export const secret = 1; // ${leakMarker}`,
      },
      { path: "/child.js", text: childForge },
      {
        path: "/main.js",
        text: [
          'import { secret } from "/parent_secret.js";',
          'import { runScript } from "goccia";',
          "void secret;",
          // Isolated child given ONLY its own file; no /parent_secret.js.
          'const child = runScript("/child.js", { sandbox: true, copy: [{ path: "/child.js", text: ' +
            JSON.stringify(childForge) +
            " }] });",
          "console.log(child.stdout);",
          "console.log(child.stderr);",
          "console.log(child.error);",
        ].join("\n"),
      },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const combined = proc.stdout.toString() + proc.stderr.toString();
    if (combined.includes(leakMarker))
      throw new Error(
        `SECURITY: Sandbox mode nested child disclosed the parent module source: ${combined}`,
      );
    // The channel under test is the code frame, not the filesystem: confirm
    // the isolated child genuinely cannot read the parent module directly.
    if (!combined.includes("childCanRead:false"))
      throw new Error(
        `Sandbox mode: expected the isolated child to lack FS access to /parent_secret.js, got: ${combined}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a legitimate error in the child's own module still renders its code frame...", async () => {
  // Feature-survival counterpart to the disclosure test: a genuine throw inside
  // a module the child itself loaded must still produce that module's code frame
  // (the fix must not blanket-disable frames).
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/boom.js",
        text: [
          "// boom filler 1",
          "// boom filler 2",
          "export const boom = (() => { throw new Error('own module exploded'); })();",
        ].join("\n"),
      },
      {
        path: "/main.js",
        text: ['import { boom } from "/boom.js";', "void boom;"].join("\n"),
      },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const combined = proc.stdout.toString() + proc.stderr.toString();
    if (!combined.includes("own module exploded"))
      throw new Error(`Sandbox mode should report the module error, got: ${combined}`);
    if (!combined.includes("boom.js:3:") ||
        !combined.includes("throw new Error('own module exploded')"))
      throw new Error(
        `Sandbox mode should render the child's own module code frame, got: ${combined}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a nested child's genuine module source is withheld when the parent surfaces its error...", async () => {
  // Render-time principal enforcement. The child GENUINELY throws inside a
  // module it loaded itself, so the child engine captures a real code-frame
  // excerpt (guest-owned, stamped with the child's principal). The parent then
  // reads `child.error` — a string formatted while the PARENT scope is active.
  // Capture-time filtering alone cannot stop this (the excerpt is legitimate in
  // the child); the renderer must refuse an excerpt whose principal is not the
  // active one. The parent must see the fault's location but never the child's
  // source line. A sibling test above proves the SAME child, run at top level,
  // does render its frame — so this is enforcement, not a blanket disable.
  const tmp = makeNativeTmp();
  try {
    const childMarker = "NESTED_CHILD_MODULE_SOURCE_XZ";
    const tree = writeSandboxTree(tmp, [
      {
        path: "/lib.js",
        text: [
          `// ${childMarker}`,
          "export const boom = () => { const z = null; return z.x; };",
        ].join("\n"),
      },
      {
        path: "/child.js",
        text: ['import { boom } from "/lib.js";', "boom();"].join("\n"),
      },
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          'const c = runScript("/child.js", { sandbox: true, copy: ["/child.js", "/lib.js"] });',
          "console.log(c.error);",
        ].join("\n"),
      },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const combined = proc.stdout.toString() + proc.stderr.toString();
    if (combined.includes(childMarker))
      throw new Error(
        `SECURITY: Sandbox mode disclosed a nested child's module source when the parent surfaced its error: ${combined}`,
      );
    // The location must still be reported (only the source excerpt is gated).
    if (!combined.includes("/lib.js:"))
      throw new Error(
        `Sandbox mode should still locate the nested child's fault, got: ${combined}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: fs callback APIs and promises defer filesystem work...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs, { exists, readFile, writeFile } from "fs";',
          'writeFile("/callback.txt", "callback", (error) => {',
          '  if (error) { console.log("callback-error:" + error.code); return; }',
          '  readFile("/callback.txt", "utf8", (readError, text) => {',
          '    if (readError) { console.log("read-error:" + readError.code); return; }',
          '    console.log("callback:" + text);',
          '  });',
          '});',
          'Goccia.gc();',
          'console.log("callback-immediate:" + fs.existsSync("/callback.txt"));',
          'const promiseWrite = fs.promises.writeFile("/promise.txt", "promise");',
          'promiseWrite.then(() => exists("/promise.txt", (present) => {',
          '  console.log("exists:" + present);',
          '}));',
          'Goccia.gc();',
          'console.log("promise-immediate:" + fs.existsSync("/promise.txt"));',
        ].join("\n"),
      },
    ]);

    const expected = [
      "callback-immediate:false",
      "promise-immediate:false",
      "callback:callback",
      "exists:true",
    ].join("\n");
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString()).trim();
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode fs callback run should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (stdout !== expected)
      throw new Error(`Sandbox mode fs callback output should be ${JSON.stringify(expected)}, got: ${stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: fs callback overloads use Node-shaped results...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs, { appendFile, copyFile, exists, mkdir, readFile, readdir, rename, rm, stat } from "fs";',
          'const capture = (start) => new Promise((resolve) => start((...args) => resolve(args)));',
          'console.log("lengths:" + [fs.readFile.length, fs.writeFile.length, fs.appendFile.length, fs.mkdir.length, fs.readdir.length, fs.stat.length, fs.rm.length, fs.rename.length, fs.copyFile.length, fs.exists.length].join(","));',
          'console.log("promise-lengths:" + [fs.promises.readFile.length, fs.promises.writeFile.length, fs.promises.appendFile.length, fs.promises.mkdir.length, fs.promises.readdir.length, fs.promises.stat.length, fs.promises.rm.length, fs.promises.rename.length, fs.promises.copyFile.length].join(","));',
          'console.log("promises-exists:" + typeof fs.promises.exists);',
          'try { readFile("/source.txt", "utf8"); }',
          'catch (error) { console.log("missing-callback:" + error.name); }',
          'try { readFile("/source.txt", "latin1", () => {}); }',
          'catch (error) { console.log("unsupported-encoding:" + error.name); }',
          'try { mkdir("/bad-mkdir", true, () => {}); }',
          'catch (error) { console.log("mkdir-boolean-options:" + error.name); }',
          'try { rm("/source.txt", true, () => {}); }',
          'catch (error) { console.log("rm-boolean-options:" + error.name); }',
          'const invalidPathPromise = fs.promises.readFile(123);',
          'console.log("promise-validation-return:" + (invalidPathPromise instanceof Promise));',
          'try { await invalidPathPromise; }',
          'catch (error) { console.log("promise-validation-reject:" + error.name); }',
          'const invalidCopyPromise = fs.promises.copyFile("/source.txt", "/bad-copy.txt", 1);',
          'console.log("copy-mode-return:" + (invalidCopyPromise instanceof Promise));',
          'try { await invalidCopyPromise; }',
          'catch (error) { console.log("unsupported-copy-mode:" + error.name); }',
          'const invalidRmPromise = fs.promises.rm("/source.txt", true);',
          'console.log("promise-rm-boolean-return:" + (invalidRmPromise instanceof Promise));',
          'try { await invalidRmPromise; }',
          'catch (error) { console.log("promise-rm-boolean-reject:" + error.name); }',
          'const thrownReason = { source: "encoding-getter" };',
          'const getterPromise = fs.promises.readFile("/source.txt", { get encoding() { throw thrownReason; } });',
          'try { await getterPromise; }',
          'catch (error) { console.log("promise-getter-reason:" + (error === thrownReason)); }',
          'fs.mkdirSync("/existing");',
          'const appendArgs = await capture((callback) => appendFile("/source.txt", "!", callback));',
          'console.log("append-shape:" + (appendArgs.length === 1 && appendArgs[0] === null));',
          'const readOptions = { encoding: "utf8" };',
          'const readPromise = capture((callback) => readFile("/source.txt", readOptions, callback));',
          'readOptions.encoding = "latin1";',
          'const readArgs = await readPromise;',
          'console.log("read-shape:" + (readArgs.length === 2 && readArgs[0] === null && readArgs[1] === "source!"));',
          'const mkdirOptions = { recursive: true };',
          'const mkdirPromise = capture((callback) => mkdir("/existing/first/second", mkdirOptions, callback));',
          'mkdirOptions.recursive = false;',
          'const mkdirArgs = await mkdirPromise;',
          'console.log("mkdir-shape:" + (mkdirArgs.length === 2 && mkdirArgs[0] === null && mkdirArgs[1] === "/existing/first"));',
          'const readdirArgs = await capture((callback) => readdir("/existing/first", callback));',
          'console.log("readdir-shape:" + (readdirArgs.length === 2 && readdirArgs[0] === null && readdirArgs[1][0] === "second"));',
          'const statArgs = await capture((callback) => stat("/source.txt", callback));',
          'console.log("stat-shape:" + (statArgs.length === 2 && statArgs[0] === null && statArgs[1].isFile()));',
          'const copyArgs = await capture((callback) => copyFile("/source.txt", "/copy.txt", 0, callback));',
          'console.log("copy-shape:" + (copyArgs.length === 1 && copyArgs[0] === null));',
          'const renameArgs = await capture((callback) => rename("/copy.txt", "/renamed.txt", callback));',
          'console.log("rename-shape:" + (renameArgs.length === 1 && renameArgs[0] === null));',
          'const rmArgs = await capture((callback) => rm("/renamed.txt", callback));',
          'console.log("rm-shape:" + (rmArgs.length === 1 && rmArgs[0] === null));',
          'const errorArgs = await capture((callback) => readFile("/missing.txt", "utf8", callback));',
          'console.log("error-shape:" + (errorArgs.length === 1 && errorArgs[0] instanceof Error && errorArgs[0].code === "ENOENT"));',
          'const existsArgs = await capture((callback) => exists("/missing.txt", callback));',
          'console.log("exists-shape:" + (existsArgs.length === 1 && existsArgs[0] === false));',
          'const promiseMkdirPath = await fs.promises.mkdir("/promise/child", { recursive: true });',
          'console.log("promise-mkdir:" + promiseMkdirPath);',
        ].join("\n"),
      },
      { path: "/source.txt", text: "source" },
    ]);

    const expected = [
      "lengths:3,4,4,3,3,1,3,3,4,2",
      "promise-lengths:2,3,3,2,2,1,2,2,3",
      "promises-exists:undefined",
      "missing-callback:TypeError",
      "unsupported-encoding:TypeError",
      "mkdir-boolean-options:TypeError",
      "rm-boolean-options:TypeError",
      "promise-validation-return:true",
      "promise-validation-reject:TypeError",
      "copy-mode-return:true",
      "unsupported-copy-mode:TypeError",
      "promise-rm-boolean-return:true",
      "promise-rm-boolean-reject:TypeError",
      "promise-getter-reason:true",
      "append-shape:true",
      "read-shape:true",
      "mkdir-shape:true",
      "readdir-shape:true",
      "stat-shape:true",
      "copy-shape:true",
      "rename-shape:true",
      "rm-shape:true",
      "error-shape:true",
      "exists-shape:true",
      "promise-mkdir:/promise",
    ].join("\n");
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString()).trim();
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode fs callback shape run should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (stdout !== expected)
      throw new Error(`Sandbox mode fs callback shapes should be ${JSON.stringify(expected)}, got: ${stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: deterministic nested engines use stable distinct streams...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          "const parentRandom = Math.random();",
          'const child = runScript("/child.js");',
          'console.log([parentRandom, child.result].join("|"));',
        ].join("\n"),
      },
      { path: "/child.js", text: "Math.random();" },
    ]);

    const expected = "0.8833108082136426|0.6524484863740322";
    for (let run = 0; run < 2; run++) {
      const proc = Bun.spawnSync(
        [
          RUNNER,
          "--copy",
          `${tree}=/`,
          "--entry=/main.js",
          "--source-type=module",
          "--deterministic",
        ],
        { stdout: "pipe", stderr: "pipe" },
      );
      const output = proc.stdout.toString().trim();
      if (proc.exitCode !== 0 || output !== expected)
        throw new Error(
          `Sandbox mode deterministic run ${run + 1} expected ${expected}, got ${output}${proc.stderr.toString()}`,
        );
    }
  } finally {
    clean(tmp);
  }
});

// Ten unrelated uniform numbers all fall within 0.1 of each other with probability about 1e-8; ten engines created back
// to back from a time-based seed without mixing printed first values within 0.016 of each other (#2272).
await section("Runner sandbox mode: nested engines created back to back get unrelated Math.random streams...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          "const values = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10].map(() => {",
          '  const child = runScript("/child.js");',
          '  return child.ok && typeof child.result === "number" ? child.result : null;',
          "});",
          "console.log(JSON.stringify(values));",
        ].join("\n"),
      },
      { path: "/child.js", text: "Math.random();" },
    ]);

    // a config of the fixture's own, so a goccia.json the working directory has (deterministic: true would fork
    // seeded streams) cannot take the run off the default seeding this checks
    const configDir = join(tmp, "config");
    mkdirSync(configDir, { recursive: true });
    writeFileSync(join(configDir, "goccia.json"), JSON.stringify({ deterministic: false }));
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module", `--config=${configDir}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    const output = proc.stdout.toString().trim();
    let values: unknown[] = [];
    try {
      const parsed: unknown = JSON.parse(output);
      if (Array.isArray(parsed)) values = parsed;
    } catch {}
    if (proc.exitCode !== 0 || values.length !== 10 || values.some((v) => typeof v !== "number" || !(v >= 0 && v < 1)))
      throw new Error(`Sandbox mode nested Math.random: expected ten numbers, got ${output}${proc.stderr.toString()}`);
    const numbers = values as number[];
    const spread = Math.max(...numbers) - Math.min(...numbers);
    if (spread <= 0.1)
      throw new Error(`Sandbox mode nested Math.random: ten engines' first values span only ${spread}: ${output}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a runScript child's stderr carries no host-side suggestion...", async () => {
  const tmp = makeNativeTmp();
  try {
    // The child's uncaught PermissionDenied becomes the parent guest's
    // `stderr` string. Its suggestion names the CLI option that would grant
    // the host and is meant for the host alone.
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          'const child = runScript("/child.js");',
          "console.log(JSON.stringify(child.stderr));",
        ].join("\n"),
      },
      { path: "/child.js", text: 'fetch("http://example.com/");' },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString()).trim();
    if (proc.exitCode !== 0 || !stdout.includes("PermissionDenied: net: example.com"))
      throw new Error(`Sandbox mode child denial should reach the parent as stderr: ${stdout}${proc.stderr.toString()}`);
    if (stdout.includes("Suggestion") || stdout.includes("--allowed-host"))
      throw new Error(`Sandbox mode leaked a host-side suggestion to the parent guest: ${stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a nested run neither runs nor drops its caller's pending jobs...", async () => {
  const tmp = makeNativeTmp();
  try {
    // ES2026 §9.5: a job runs only once its own agent's execution context
    // stack is empty. A child engine is a separate agent executing inside its
    // caller's statement, so the caller's jobs wait for the caller, whether
    // the child succeeds or fails. runScript and the shell's `.run()` both
    // execute the child before they return.
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { $, runScript } from "goccia";',
          "const results = [];",
          "const check = async (tag, run) => {",
          "  const order = [];",
          '  Promise.resolve().then(() => { order.push("then"); console.log("parent then " + tag); });',
          '  queueMicrotask(() => { order.push("microtask"); console.log("parent microtask " + tag); });',
          '  const resumed = (async () => { await null; order.push("async"); console.log("parent async " + tag); })();',
          "  const started = run();",
          '  order.push("returned");',
          "  const child = await started;",
          "  await resumed;",
          "  results.push({ tag, ok: child.ok, stdout: child.stdout, order });",
          "};",
          'await check("shared", () => runScript("/child.js"));',
          'await check("shared-failing", () => runScript("/failing.js"));',
          'await check("isolated", () => runScript("/child.js", { sandbox: true, copy: ["/child.js"] }));',
          'await check("isolated-failing", () => runScript("/failing.js", { sandbox: true, copy: ["/failing.js"] }));',
          'await check("shell", () => $`goccia /child.js`.nothrow().run());',
          'await check("shell-failing", () => $`goccia /failing.js`.nothrow().run());',
          "console.log(JSON.stringify(results));",
        ].join("\n"),
      },
      {
        path: "/child.js",
        text: 'console.log("child: sync"); Promise.resolve().then(() => console.log("child: job"));',
      },
      {
        path: "/failing.js",
        text: 'Promise.resolve().then(() => console.log("child: never")); throw new Error("child failed");',
      },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
    );
    const lines = normalizeLineEndings(proc.stdout.toString()).trim().split("\n");
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode nested job run should exit 0, got ${proc.exitCode}: ${lines.join("\n")}${proc.stderr.toString()}`);
    let results: { tag: string; ok: boolean; stdout: string; order: string[] }[];
    try {
      results = JSON.parse(lines[lines.length - 1]);
    } catch {
      throw new Error(`Sandbox mode nested job run should end with its results, got: ${lines.join("\n")}${proc.stderr.toString()}`);
    }
    const tags = results.map((result) => result.tag).join(",");
    if (tags !== "shared,shared-failing,isolated,isolated-failing,shell,shell-failing")
      throw new Error(`Sandbox mode nested job run should report every child, got: ${tags}`);
    for (const result of results) {
      const failing = result.tag.endsWith("failing");
      if (result.order.join(",") !== "returned,then,microtask,async")
        throw new Error(`Sandbox mode ${result.tag} child should leave its caller's jobs to run once, in order, after it returns; got: ${result.order.join(",")}`);
      if (result.ok === failing)
        throw new Error(`Sandbox mode ${result.tag} child should report ok=${!failing}, got ${result.ok}`);
      // The child's stdout uses the platform's line ending.
      if (normalizeLineEndings(result.stdout) !== (failing ? "" : "child: sync\nchild: job\n"))
        throw new Error(`Sandbox mode ${result.tag} child's stdout should hold only its own output, got: ${JSON.stringify(result.stdout)}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: an unhandled promise rejection fails the run that left it...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          'const report = (child) => JSON.stringify({ ok: child.ok, failureKind: child.failureKind, stdout: child.stdout, stderr: child.stderr.split(/\\r?\\n/)[0] });',
          'console.log(report(runScript("/rejects.js")));',
          // Reading a child's result runs its getters after its run has ended;
          // what a getter leaves rejected ends with the child, not the caller.
          'console.log(report(runScript("/getter.js")));',
          // The caller's own rejection is still unhandled while a clean child
          // runs: it is the caller's failure, not the child's.
          'Promise.reject(new Error("caller rejection"));',
          'console.log(report(runScript("/clean.js")));',
        ].join("\n"),
      },
      { path: "/rejects.js", text: 'Promise.reject(new Error("child rejection")); console.log("child: ran");' },
      { path: "/clean.js", text: 'console.log("child: clean");' },
      { path: "/getter.js", text: 'console.log("child: getter"); ({ get value() { Promise.reject(new Error("from a result getter")); return 1; } });' },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
    );
    const lines = normalizeLineEndings(proc.stdout.toString()).trim().split("\n");
    const output = normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString());
    if (proc.exitCode !== 1 || !output.includes("Error: caller rejection"))
      throw new Error(`Sandbox mode should fail with the caller's own rejection, got exit ${proc.exitCode}: ${output}`);
    if (output.includes("from a result getter"))
      throw new Error(`Sandbox mode should not report a rejection a child's result getter left, got: ${output}`);
    const observed = lines.slice(0, 3).map((line) => {
      const child = JSON.parse(line);
      // The child's stdout uses the platform's line ending.
      return { ...child, stdout: normalizeLineEndings(child.stdout) };
    });
    const expected = [
      { ok: false, failureKind: "script-error", stdout: "child: ran\n", stderr: "Error: child rejection" },
      { ok: true, failureKind: "none", stdout: "child: getter\n", stderr: "" },
      { ok: true, failureKind: "none", stdout: "child: clean\n", stderr: "" },
    ];
    if (JSON.stringify(observed) !== JSON.stringify(expected))
      throw new Error(`Sandbox mode should fail only the child that left a rejection, got: ${lines.join("\n")}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a runScript result array is copied whole under a polluted Array.prototype...", async () => {
  const tmp = makeNativeTmp();
  try {
    // The copy in the caller's realm is a new array, so its elements are made
    // with CreateDataPropertyOrThrow (ES2026 §7.3.6), which never consults the
    // caller's Array.prototype.
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          "let calls = 0;",
          'const plain = runScript("/child.js").result;',
          'Object.defineProperty(Array.prototype, "0", { set() { calls++; }, configurable: true });',
          'Object.defineProperty(Array.prototype, "1", { value: "inherited", writable: false, configurable: true });',
          'const polluted = runScript("/child.js").result;',
          "delete Array.prototype[0]; delete Array.prototype[1];",
          "console.log(JSON.stringify({ calls, plain, polluted, own: [0, 1, 2].map((i) => Object.hasOwn(polluted, i)) }));",
        ].join("\n"),
      },
      { path: "/child.js", text: '["a", "b", ["c"]];' },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
    );
    const output = normalizeLineEndings(proc.stdout.toString()).trim();
    const expected = JSON.stringify({
      calls: 0,
      plain: ["a", "b", ["c"]],
      polluted: ["a", "b", ["c"]],
      own: [true, true, true],
    });
    if (proc.exitCode !== 0 || output !== expected)
      throw new Error(`A runScript result array should be copied whole, got exit ${proc.exitCode}: ${output}${proc.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a caller's cleanup and waitAsync jobs that come due during a nested run stay with the caller...", async () => {
  const tmp = makeNativeTmp();
  try {
    // Collection and the Atomics.waitAsync completion pump serve the whole
    // thread. The child runs past the caller's wait timeout and collects the
    // caller's registered target, so both jobs come due while the child is the
    // engine draining.
    const childBody = [
      "const until = Date.now() + 60;",
      "Array.from({ length: 3000 }).some(() => Array.from({ length: 1000 }).some(() => Date.now() >= until));",
      "Goccia.gc();",
      "await null;",
      "Goccia.gc();",
      "await null;",
    ];
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          "const results = [];",
          'for (const script of ["/child.js", "/failing.js"]) {',
          "  const order = [];",
          "  let cleaned;",
          "  const cleanedUp = new Promise((resolve) => { cleaned = resolve; });",
          '  const registry = new FinalizationRegistry((held) => { order.push("cleanup:" + held); console.log("parent cleanup"); cleaned(); });',
          // A target stays alive until the job that registered it ends.
          '  queueMicrotask(() => { registry.register({}, "token"); });',
          "  await null;",
          "  const view = new Int32Array(new SharedArrayBuffer(8));",
          '  const woken = Atomics.waitAsync(view, 0, 0, 20).value.then((outcome) => { order.push("waitAsync:" + outcome); console.log("parent waitAsync"); });',
          "  const child = runScript(script);",
          '  order.push("returned");',
          "  await woken;",
          "  await cleanedUp;",
          "  results.push({ script, ok: child.ok, stdout: child.stdout, order });",
          "}",
          "console.log(JSON.stringify(results));",
        ].join("\n"),
      },
      { path: "/child.js", text: [...childBody, 'console.log("child: done");'].join("\n") },
      { path: "/failing.js", text: [...childBody, 'throw new Error("child failed");'].join("\n") },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
    );
    const lines = normalizeLineEndings(proc.stdout.toString()).trim().split("\n");
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode nested cleanup run should exit 0, got ${proc.exitCode}: ${lines.join("\n")}${proc.stderr.toString()}`);
    let results: { script: string; ok: boolean; stdout: string; order: string[] }[];
    try {
      results = JSON.parse(lines[lines.length - 1]);
    } catch {
      throw new Error(`Sandbox mode nested cleanup run should end with its results, got: ${lines.join("\n")}${proc.stderr.toString()}`);
    }
    // The two caller jobs are unordered relative to each other.
    const observed = results.map((result) => ({
      script: result.script,
      ok: result.ok,
      stdout: normalizeLineEndings(result.stdout),
      first: result.order[0],
      rest: result.order.slice(1).sort(),
    }));
    const rest = ["cleanup:token", "waitAsync:timed-out"];
    const expected = [
      { script: "/child.js", ok: true, stdout: "child: done\n", first: "returned", rest },
      { script: "/failing.js", ok: false, stdout: "", first: "returned", rest },
    ];
    if (JSON.stringify(observed) !== JSON.stringify(expected))
      throw new Error(`Sandbox mode caller's cleanup and waitAsync jobs should run in the caller after each child returns, got: ${JSON.stringify(results)}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: copied inputs, fs, $, runScript, and diffs...", async () => {
  const tmp = makeNativeTmp();
  try {
    const diff = join(tmp, "diff.json");
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'import { $, runScript } from "goccia";',
          'await fs.promises.writeFile("/hello.txt", "hello");',
          'const shellOut = await $`cat /hello.txt`.text();',
          'const spaced = "hello world";',
          'const interpolated = await $`echo ${spaced}`.text();',
          'const quietText = await $`echo hidden`.quiet().text();',
          'const quietRun = await $`echo hidden`.quiet().run();',
          'const child = runScript("/child.js");',
          'const objectChild = runScript("/object-child.js");',
          'const shellChild = await $`goccia /child.js`.text();',
          'const stat = fs.statSync("/hello.txt");',
          'console.log(shellOut.trim());',
          'console.log(interpolated.trim());',
          'console.log("quiet-text:" + (quietText === ""));',
          'console.log("quiet-run:" + (quietRun.stdout === "" && quietRun.stderr === "" && quietRun.ok));',
          'console.log(child.stdout.trim());',
          'console.log(objectChild.result.value);',
          'console.log(objectChild.result.items[1]);',
          'console.log(objectChild.result.nested.ok);',
          'console.log("mtime-ms:" + (stat.mtimeMs > 1000000000000));',
          'console.log(shellChild.trim());',
          'console.log(fs.readFileSync("/child.out", "utf8"));',
          '"sandbox-ok";',
        ].join("\n"),
      },
      {
        path: "/child.js",
        text: [
          'import fs from "fs";',
          'fs.writeFileSync("/child.out", "child-write");',
          'console.log("child");',
          '"child-result";',
        ].join("\n"),
      },
      {
        path: "/object-child.js",
        text: '({ value: 42, items: ["zero", "one"], nested: { ok: true } });',
      },
    ]);

    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module", `--diff-file=${diff}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString());
    const stderr = proc.stderr.toString();
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode run should exit 0, got ${proc.exitCode}: ${stderr}`);
    for (const expected of [
      "hello",
      "hello world",
      "quiet-text:true",
      "quiet-run:true",
      "child",
      "42",
      "one",
      "true",
      "mtime-ms:true",
      "child\nchild",
      "child-write",
    ]) {
      if (!stdout.includes(expected))
        throw new Error(`Sandbox mode stdout should include ${JSON.stringify(expected)}, got: ${stdout}`);
    }
    const defaultDiff = JSON.parse(readFileSync(diff, "utf-8"));
    const changes = defaultDiff.changes;
    // A JSON diff always carries the metadata changes (ADR 0122).
    if (!Array.isArray(defaultDiff.metadataChanges))
      throw new Error(`Sandbox mode JSON diff should include metadataChanges, got ${JSON.stringify(defaultDiff)}`);
    if (!changes.some((c: any) => c.kind === "create" && c.path === "/hello.txt"))
      throw new Error(`Sandbox mode diff should include /hello.txt create, got ${JSON.stringify(changes)}`);
    if (!changes.some((c: any) => c.kind === "create" && c.path === "/child.out"))
      throw new Error(`Sandbox mode diff should include /child.out create, got ${JSON.stringify(changes)}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: $ supports pipes, chaining, globs, redirections, coreutils, .cwd(), .env(), and limits...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'import { $ } from "goccia";',
          'fs.mkdirSync("/work/sub", { recursive: true });',
          'fs.writeFileSync("/work/sub/data.txt", "alpha 10\\nbeta 2\\nalpha 30\\n");',
          'fs.writeFileSync("/work/sub/a.ts", "export const greeting = \'hello\';\\n");',
          'fs.writeFileSync("/work/sub/b.ts", "export const count = 2;\\n");',
          'fs.writeFileSync("/work/sub/child.js", "console.log(\'from-child\');");',
          'await $`cd /work`.run();',
          'const scoped = await $`pwd && echo $GREET && cd / && export LEAK=yes`.cwd("/work/sub").env({ GREET: "hi-scoped" }).text();',
          'const afterCwd = await $`pwd`.text();',
          'const afterEnv = await $`echo "[$GREET][$LEAK]"`.text();',
          'const piped = await $`grep -E "^alpha ([0-9]+)" /work/sub/data.txt | sed "s/alpha ([0-9]+)/val=\\\\1/" | sort -t= -k2 -n`.text();',
          'const globbed = await $`echo /work/sub/*.ts`.text();',
          'const found = await $`find /work -type f -name "*.ts" | sort | xargs grep -h greeting`.text();',
          'const childPiped = await $`goccia /work/sub/child.js | tr a-z A-Z`.text();',
          'const bad = await $`if false\\nthen\\ntouch /should-not-exist\\nfi`.nothrow().run();',
          'let cwdErr = ""; try { $`pwd`.cwd(123); } catch (e) { cwdErr = e.name; }',
          'let envErr = ""; try { $`pwd`.env({ A: 1 }); } catch (e) { envErr = e.name; }',
          'console.log(JSON.stringify({ scoped, afterCwd, afterEnv, piped, globbed, found, childPiped, badCode: bad.exitCode, badExists: fs.existsSync("/should-not-exist"), cwdErr, envErr }));',
        ].join("\n"),
      },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox shell test should exit 0, got ${proc.exitCode}: ${proc.stdout.toString()}${proc.stderr.toString()}`);
    const parsed = JSON.parse(normalizeLineEndings(proc.stdout.toString()).trim());
    if (parsed.scoped !== "/work/sub\nhi-scoped\n")
      throw new Error(`Expected scoped cwd/env output, got ${JSON.stringify(parsed.scoped)}`);
    if (parsed.afterCwd !== "/work\n" || parsed.afterEnv !== "[][]\n")
      throw new Error(`Scoped .cwd()/.env() leaked state: ${JSON.stringify(parsed)}`);
    if (parsed.piped !== "val=10\nval=30\n")
      throw new Error(`Expected grep|sed|sort output, got ${JSON.stringify(parsed.piped)}`);
    if (parsed.globbed !== "/work/sub/a.ts /work/sub/b.ts\n")
      throw new Error(`Expected deterministic glob output, got ${JSON.stringify(parsed.globbed)}`);
    if (parsed.found !== "export const greeting = 'hello';\n")
      throw new Error(`Expected find|xargs grep output, got ${JSON.stringify(parsed.found)}`);
    if (normalizeLineEndings(parsed.childPiped) !== "FROM-CHILD\n")
      throw new Error(`Expected goccia|tr output, got ${JSON.stringify(parsed.childPiped)}`);
    if (parsed.badCode !== 2 || parsed.badExists !== false)
      throw new Error(`Expected control flow refused before execution, got ${JSON.stringify(parsed)}`);
    if (parsed.cwdErr !== "TypeError" || parsed.envErr !== "TypeError")
      throw new Error(`Expected TypeError on invalid .cwd()/.env() args, got ${JSON.stringify(parsed)}`);

    // Verify instruction and memory limits stop shell commands cleanly as guest-reachable limits.
    const instrFiles: { path: string; text: string }[] = [
      {
        path: "/work.js",
        text: [
          'import { $ } from "goccia";',
          'console.log("ENTERED_SHELL");',
          'await $`find /files -type f | sort | xargs grep -n hello`.text();',
        ].join("\n"),
      },
    ];
    for (let i = 0; i < 60; i++) {
      instrFiles.push({ path: `/files/f${i}.txt`, text: "hello world\n".repeat(40) });
    }
    const instrTree = writeSandboxTree(tmp, instrFiles, "shell-instr-tree");
    const instrLimit = Bun.spawnSync(
      [RUNNER, "--copy", `${instrTree}=/`, "--entry=/work.js", "--source-type=module", "--max-instructions=2500"],
      { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
    );
    const instrOut = normalizeLineEndings(instrLimit.stdout.toString());
    const instrErr = normalizeLineEndings(instrLimit.stderr.toString());
    if (instrLimit.exitCode === 0 || !instrOut.includes("ENTERED_SHELL") ||
        !instrErr.toLowerCase().includes("instruction"))
      throw new Error(`Expected --max-instructions to stop inside shell, got exit ${instrLimit.exitCode}\nstdout: ${instrOut}\nstderr: ${instrErr}`);

    const memTree = writeSandboxTree(tmp, [
      {
        path: "/mem.js",
        text: [
          'import { $ } from "goccia";',
          'const big = "a".repeat(32768);',
          'const args = Array(150).fill("$V").join(" ");',
          'console.log("ENTERED_MEM_SHELL");',
          'try {',
          '  await $(`V=${big}; true ${args}`).run();',
          '  console.log("UNEXPECTED_OK");',
          '} catch (e) {',
          '  console.log("MEM_CAUGHT:" + e.name + ":" + e.message);',
          '}',
          'const heavyPattern = "[acegikmoq]".repeat(600);',
          'try {',
          '  await $(`echo x | grep -E "${heavyPattern}"`).run();',
          '  console.log("UNEXPECTED_REGEX_OK");',
          '} catch (e) {',
          '  console.log("REGEX_CAUGHT:" + e.name + ":" + e.message);',
          '}',
        ].join("\n"),
      },
    ], "shell-mem-tree");
    const memLimit = Bun.spawnSync(
      [RUNNER, "--copy", `${memTree}=/`, "--entry=/mem.js", "--source-type=module", "--max-memory=8MiB"],
      { stdout: "pipe", stderr: "pipe", timeout: 20_000 },
    );
    const memOut = normalizeLineEndings(memLimit.stdout.toString());
    const memErr = normalizeLineEndings(memLimit.stderr.toString());
    if (!memOut.includes("ENTERED_MEM_SHELL") ||
        memOut.includes("UNEXPECTED_OK") ||
        memOut.includes("UNEXPECTED_REGEX_OK") ||
        !memOut.includes("MEM_CAUGHT:RangeError:") ||
        !memOut.includes("REGEX_CAUGHT:RangeError:"))
      throw new Error(`Expected --max-memory to refuse large shell args and regex compile with RangeError, got exit ${memLimit.exitCode}\nstdout: ${memOut}\nstderr: ${memErr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: fs writes the bytes a view holds after its buffer was resized...", async () => {
  // A length-tracking Uint8Array over a grown buffer writes the bytes the
  // buffer holds now, zeros past its old end, not bytes past the end of the
  // buffer's previous data block; a shrunk one its new length; a view past the
  // end of its shrunk buffer and a view of a detached buffer write nothing.
  // Each line matches Node.
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'const show = (label, path) => console.log(label + ":" + fs.readFileSync(path).join(","));',
          'const showGrown = (label, path) => {',
          '  const bytes = fs.readFileSync(path);',
          '  console.log(label + ":" + bytes.length + ":" + bytes.slice(0, 4).join(",") + ":" + bytes.slice(4).every((b) => b === 0));',
          '};',
          'const grown = () => {',
          '  const rab = new ArrayBuffer(4, { maxByteLength: 4096 });',
          '  const view = new Uint8Array(rab);',
          '  view.fill(7);',
          '  rab.resize(4096);',
          '  return view;',
          '};',
          'fs.writeFileSync("/grown.bin", grown());',
          'showGrown("grown", "/grown.bin");',
          'fs.writeFileSync("/append.bin", "");',
          'fs.appendFileSync("/append.bin", grown());',
          'showGrown("append", "/append.bin");',
          'await fs.promises.writeFile("/promise.bin", grown());',
          'showGrown("promise", "/promise.bin");',
          'const shrinking = new ArrayBuffer(8, { maxByteLength: 8 });',
          'const tracking = new Uint8Array(shrinking);',
          'const fixed = new Uint8Array(shrinking, 0, 8);',
          'tracking.fill(9);',
          'shrinking.resize(2);',
          'fs.writeFileSync("/shrunk.bin", tracking);',
          'show("shrunk", "/shrunk.bin");',
          'fs.writeFileSync("/out-of-bounds.bin", fixed);',
          'show("out-of-bounds", "/out-of-bounds.bin");',
          'const detachable = new ArrayBuffer(8, { maxByteLength: 8 });',
          'const detached = new Uint8Array(detachable);',
          'detachable.transfer();',
          'fs.writeFileSync("/detached.bin", detached);',
          'show("detached", "/detached.bin");',
        ].join("\n"),
      },
    ]);

    const expected = [
      "grown:4096:7,7,7,7:true",
      "append:4096:7,7,7,7:true",
      "promise:4096:7,7,7,7:true",
      "shrunk:9,9",
      "out-of-bounds:",
      "detached:",
    ];
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString()).trim();
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode resized-view write run should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const actual = stdout.split("\n");
    if (JSON.stringify(actual) !== JSON.stringify(expected))
      throw new Error(`Sandbox mode fs should write the bytes a resized view holds, got: ${stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: fs Stats expose realm-owned lazy Date metadata...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'const intrinsicStat = fs.statSync("/tracked.txt");',
          'globalThis.Date = class ReplacementDate { constructor() { this.replacement = true; } };',
          'const intrinsicMtime = intrinsicStat.mtime;',
          'const intrinsicDateValid = typeof intrinsicMtime.getTime === "function" && !Object.hasOwn(intrinsicMtime, "replacement");',
          'globalThis.Date = Object.getPrototypeOf(intrinsicMtime).constructor;',
          'const syncStat = fs.statSync("/tracked.txt");',
          'const promiseStat = await fs.promises.stat("/tracked.txt");',
          'const checks = (stat) => {',
          'const firstAtime = stat.atime;',
          'const secondAtime = stat.atime;',
          'return [',
          '  stat.atime instanceof Date,',
          '  stat.mtime instanceof Date,',
          '  stat.ctime instanceof Date,',
          '  stat.birthtime instanceof Date,',
          '  stat.atime.getTime() === Math.trunc(stat.atimeMs + 0.5),',
          '  stat.mtime.getTime() === Math.trunc(stat.mtimeMs + 0.5),',
          '  stat.ctime.getTime() === Math.trunc(stat.ctimeMs + 0.5),',
          '  stat.birthtime.getTime() === Math.trunc(stat.birthtimeMs + 0.5),',
          '  typeof stat.atimeMs === "number",',
          '  typeof stat.mtimeMs === "number",',
          '  typeof stat.ctimeMs === "number",',
          '  typeof stat.birthtimeMs === "number",',
          '  stat.isFile(),',
          '  !stat.isDirectory(),',
          '  !stat.isSymbolicLink(),',
          '  firstAtime !== secondAtime,',
          '  !Object.hasOwn(stat, "atime"),',
          '  !Object.hasOwn(stat, "isFile"),',
          '];',
          '};',
          'const valid = (stat) => checks(stat).every(Boolean);',
          'if (!valid(syncStat)) console.log("sync-checks:" + checks(syncStat).join(","));',
          'if (!valid(promiseStat)) console.log("promise-checks:" + checks(promiseStat).join(","));',
          'console.log("sync-stats:" + valid(syncStat));',
          'console.log("promise-stats:" + valid(promiseStat));',
          'console.log("shared-stats-prototype:" + (Object.getPrototypeOf(syncStat) === Object.getPrototypeOf(promiseStat)));',
          'console.log("intrinsic-stats-date:" + intrinsicDateValid);',
        ].join("\n"),
      },
      { path: "/tracked.txt", text: "tracked" },
    ]);

    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString());
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode Stats run should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    for (const expected of [
      "sync-stats:true",
      "promise-stats:true",
      "shared-stats-prototype:true",
      "intrinsic-stats-date:true",
    ]) {
      if (!containsLine(stdout, expected))
        throw new Error(`Sandbox mode Stats stdout should include ${expected}, got: ${stdout}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: JSON diffs always carry metadata, unified diffs never do...", async () => {
  const tmp = makeNativeTmp();
  try {
    const diff = join(tmp, "diff.json");
    const unifiedDiff = join(tmp, "diff.diff");
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'for (const i of Array.from({ length: 10000 }, (_, index) => index)) { Math.sqrt(i); }',
          'const text = fs.readFileSync("/tracked.txt", "utf8");',
          'fs.writeFileSync("/tracked.txt", text);',
          'fs.mkdirSync("/created");',
        ].join("\n"),
      },
      { path: "/tracked.txt", text: "unchanged" },
    ]);

    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module", `--diff-file=${diff}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode metadata diff should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const parsed = JSON.parse(readFileSync(diff, "utf-8"));
    if (parsed.metadataChanges.some((change: any) => change.path === "/"))
      throw new Error(`Metadata diff must not expose the implicit root, got ${JSON.stringify(parsed.metadataChanges)}`);
    if (parsed.changes.some((change: any) => change.path === "/tracked.txt"))
      throw new Error(`Timestamp-only writes must not become content modifications, got ${JSON.stringify(parsed.changes)}`);
    const tracked = parsed.metadataChanges.find((change: any) => change.path === "/tracked.txt");
    if (!tracked)
      throw new Error(`Metadata diff should include /tracked.txt, got ${JSON.stringify(parsed.metadataChanges)}`);
    const fields = Object.keys(tracked.changes).sort();
    if (JSON.stringify(fields) !== JSON.stringify(["atimeMs", "ctimeMs", "mtimeMs"]))
      throw new Error(`Metadata diff should contain only changed timestamp fields, got ${JSON.stringify(tracked)}`);
    if ("size" in tracked.changes || "type" in tracked.changes || "birthtimeMs" in tracked.changes)
      throw new Error(`Metadata diff should not duplicate size/type or change birthtime, got ${JSON.stringify(tracked)}`);

    const unifiedProc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module", `--diff-file=${unifiedDiff}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (unifiedProc.exitCode !== 0)
      throw new Error(`Sandbox mode unified diff should exit 0, got ${unifiedProc.exitCode}: ${unifiedProc.stderr.toString()}`);
    // A unified diff is content only: the timestamp-only rewrite of
    // /tracked.txt leaves no trace in it.
    const unified = readFileSync(unifiedDiff, "utf-8");
    if (unified.includes("sandbox metadata changed") || unified.includes("/tracked.txt"))
      throw new Error(`Unified diff should carry no metadata changes, got: ${unified}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --deterministic stamps every file at the epoch, as Date.now() reads it...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'import { runScript } from "goccia";',
          "const times = (path) => {",
          "  const stat = fs.statSync(path);",
          '  return [stat.atimeMs, stat.mtimeMs, stat.ctimeMs, stat.birthtimeMs, stat.mtime.getTime()].join(",");',
          "};",
          'console.log("input:" + times("/in.txt"));',
          'fs.writeFileSync("/written.txt", "w");',
          'console.log("written:" + times("/written.txt"));',
          'fs.writeFileSync("/in.txt", "changed");',
          'console.log("rewritten:" + times("/in.txt"));',
          'const child = runScript("/child.js", { sandbox: true, copy: ["/child.js"] });',
          'console.log("child:" + child.result);',
          'console.log("now:" + Date.now());',
        ].join("\n"),
      },
      {
        path: "/child.js",
        text: [
          'import fs from "fs";',
          'fs.writeFileSync("/c.txt", "c");',
          'fs.statSync("/c.txt").mtimeMs;',
        ].join("\n"),
      },
      { path: "/in.txt", text: "input" },
      {
        path: "/reload.js",
        text: [
          'import fs from "fs";',
          'fs.writeFileSync("/m.js", "export const v = 1;");',
          'const first = (await import("/m.js")).v;',
          'fs.writeFileSync("/m.js", "export const v = 2;");',
          'const second = (await import("/m.js")).v;',
          'fs.writeFileSync("/bad.js", "throw new Error(\'bad\');");',
          'let failed = "ok";',
          "try { await import(\"/bad.js\"); } catch (error) { failed = error.message; }",
          'fs.writeFileSync("/bad.js", "export const fixed = true;");',
          'let retried = "ok";',
          "try { retried = String((await import(\"/bad.js\")).fixed); } catch (error) { retried = error.message; }",
          'console.log([first, second, failed, retried].join("|"));',
        ].join("\n"),
      },
    ]);

    const runSandbox = (extra: string[], diff: string) => {
      const proc = Bun.spawnSync(
        [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module", `--diff-file=${diff}`, ...extra],
        { stdout: "pipe", stderr: "pipe" },
      );
      if (proc.exitCode !== 0)
        throw new Error(`Sandbox mode timestamp run should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
      return {
        stdout: normalizeLineEndings(proc.stdout.toString()).trim(),
        diff: readFileSync(diff, "utf-8"),
      };
    };

    // Inputs copied in, files the run writes, and an isolated child's files
    // all carry the deterministic profile's epoch, so two runs agree.
    const first = runSandbox(["--deterministic"], join(tmp, "first.json"));
    const second = runSandbox(["--deterministic"], join(tmp, "second.json"));
    const expected = [
      "input:0,0,0,0,0",
      "written:0,0,0,0,0",
      "rewritten:0,0,0,0,0",
      "child:0",
      "now:0",
    ].join("\n");
    if (first.stdout !== expected)
      throw new Error(`--deterministic sandbox timestamps should all be 0, got: ${first.stdout}`);
    if (second.stdout !== first.stdout || second.diff !== first.diff)
      throw new Error(`Two --deterministic sandbox runs should print and diff the same, got:\n${first.stdout}\n${first.diff}\n---\n${second.stdout}\n${second.diff}`);

    // Every timestamp is the epoch before and after the run, so the metadata
    // dimension is empty, while content changes are still reported.
    const parsed = JSON.parse(first.diff);
    if (!parsed.changes.some((c: any) => c.kind === "modify" && c.path === "/in.txt"))
      throw new Error(`--deterministic diff should report /in.txt modified, got ${first.diff}`);
    if (!parsed.changes.some((c: any) => c.kind === "create" && c.path === "/written.txt"))
      throw new Error(`--deterministic diff should report /written.txt created, got ${first.diff}`);
    if (!Array.isArray(parsed.metadataChanges) || parsed.metadataChanges.length !== 0)
      throw new Error(`--deterministic diff should carry an empty metadataChanges, got ${first.diff}`);

    // The loader reloads a module, or retries a failed import, only when its
    // file is newer than what it cached; under a frozen clock none ever is.
    const reload = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/reload.js", "--source-type=module", "--deterministic"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const reloadOut = normalizeLineEndings(reload.stdout.toString()).trim();
    if (reload.exitCode !== 0 || reloadOut !== "1|1|bad|bad")
      throw new Error(`--deterministic sandbox should neither reload a rewritten module nor retry a failed import, got exit ${reload.exitCode}: ${reloadOut}${reload.stderr.toString()}`);

    // Without the flag the filesystem keeps the wall clock.
    const live = runSandbox([], join(tmp, "live.json"));
    const inputLine = live.stdout.split("\n").find((line) => line.startsWith("input:"));
    const inputMtime = Number(inputLine?.slice("input:".length).split(",")[1]);
    if (!(inputMtime > 1_000_000_000_000))
      throw new Error(`Sandbox timestamps without --deterministic should be the wall clock, got: ${live.stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: fs errors are Node-shaped...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'const printError = (label, error) => console.log([',
          '  label,',
          '  error instanceof Error,',
          '  Error.isError(error),',
          '  error.name,',
          '  error.code,',
          '  typeof error.errno === "number" && error.errno < 0,',
          '  error.syscall,',
          '  error.path,',
          '  typeof error.dest,',
          '  error.message,',
          '].join("|"));',
          'try { fs.readFileSync("/missing.txt", "utf8"); }',
          'catch (error) { printError("sync", error); }',
          'try { await fs.promises.readFile("/missing.txt", "utf8"); }',
          'catch (error) { printError("promise", error); }',
          'try { fs.renameSync("/missing.txt", "/destination.txt"); }',
          'catch (error) { printError("rename", error); }',
        ].join("\n"),
      },
    ]);

    const expected = [
      "sync|true|true|Error|ENOENT|true|readFile|/missing.txt|undefined|ENOENT: no such file or directory, readFile '/missing.txt'",
      "promise|true|true|Error|ENOENT|true|readFile|/missing.txt|undefined|ENOENT: no such file or directory, readFile '/missing.txt'",
      "rename|true|true|Error|ENOENT|true|rename|/missing.txt|string|ENOENT: no such file or directory, rename '/missing.txt' -> '/destination.txt'",
    ];
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString()).trim();
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode fs error run should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const actual = stdout.split("\n");
    if (JSON.stringify(actual) !== JSON.stringify(expected))
      throw new Error(`Sandbox mode fs errors should be Node-shaped, got: ${stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: fs writes a view's bytes, not one byte per element...", async () => {
  // Node writes a TypedArray or DataView as the bytes it views: byteLength
  // bytes from byteOffset. Each line prints the bytes written back. A plain
  // ArrayBuffer and an out-of-bounds DataView throw a TypeError, as in Node,
  // but write nothing (Node opens, so creates, the file first).
  const tmp = makeNativeTmp();
  try {
    const kinds = [
      ["Int8Array", 1], ["Uint8Array", 1], ["Uint8ClampedArray", 1],
      ["Int16Array", 2], ["Uint16Array", 2], ["Float16Array", 2],
      ["Int32Array", 4], ["Uint32Array", 4], ["Float32Array", 4],
      ["Float64Array", 8], ["BigInt64Array", 8], ["BigUint64Array", 8],
    ] as const;
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'const show = (label, path) => console.log(label + ":" + fs.readFileSync(path).join(","));',
          'const pattern = new ArrayBuffer(64);',
          'const all = new Uint8Array(pattern);',
          'for (const i of all.keys()) all[i] = i;',
          `for (const Kind of [${kinds.map(([name]) => name).join(", ")}]) {`,
          '  fs.writeFileSync("/kind.bin", new Kind(pattern, 8, 2));',
          '  show(Kind.name, "/kind.bin");',
          '}',
          'fs.writeFileSync("/zeros.bin", new Uint16Array(3));',
          'show("zeros", "/zeros.bin");',
          'fs.writeFileSync("/dataview.bin", new DataView(pattern, 2, 5));',
          'show("dataview", "/dataview.bin");',
          'fs.writeFileSync("/dataview-tail.bin", new DataView(pattern, 60));',
          'show("dataview-tail", "/dataview-tail.bin");',
          'fs.writeFileSync("/append.bin", new Uint16Array(pattern, 0, 1));',
          'fs.appendFileSync("/append.bin", new Uint32Array(pattern, 4, 1));',
          'show("append", "/append.bin");',
          'await fs.promises.writeFile("/promise.bin", new Int16Array(pattern, 10, 2));',
          'await fs.promises.appendFile("/promise.bin", new DataView(pattern, 20, 3));',
          'show("promise", "/promise.bin");',
          'const growable = new ArrayBuffer(2, { maxByteLength: 8 });',
          'const tracking = new Uint16Array(growable);',
          'const trackingView = new DataView(growable, 2);',
          'tracking[0] = 0x0101;',
          'growable.resize(8);',
          'fs.writeFileSync("/grown.bin", tracking);',
          'show("grown", "/grown.bin");',
          'fs.writeFileSync("/grown-dataview.bin", trackingView);',
          'show("grown-dataview", "/grown-dataview.bin");',
          'const shrinking = new ArrayBuffer(16, { maxByteLength: 16 });',
          'const fixed = new Uint32Array(shrinking, 4, 2);',
          'const fixedView = new DataView(shrinking, 4, 8);',
          'shrinking.resize(8);',
          'fs.writeFileSync("/out-of-bounds.bin", fixed);',
          'show("out-of-bounds", "/out-of-bounds.bin");',
          'try { fs.writeFileSync("/out-of-bounds-dataview.bin", fixedView); console.log("out-of-bounds-dataview:written"); }',
          'catch (error) { console.log("out-of-bounds-dataview:" + error.name + ":" + fs.existsSync("/out-of-bounds-dataview.bin")); }',
          'const detachable = new ArrayBuffer(8);',
          'const detached = new Float64Array(detachable);',
          'const detachedView = new DataView(detachable);',
          'detachable.transfer();',
          'fs.writeFileSync("/detached.bin", detached);',
          'show("detached", "/detached.bin");',
          'try { fs.writeFileSync("/detached-dataview.bin", detachedView); console.log("detached-dataview:written"); }',
          'catch (error) { console.log("detached-dataview:" + error.name + ":" + fs.existsSync("/detached-dataview.bin")); }',
          'try { fs.writeFileSync("/buffer.bin", pattern); console.log("buffer:written"); }',
          'catch (error) { console.log("buffer:" + error.name + ":" + fs.existsSync("/buffer.bin")); }',
        ].join("\n"),
      },
    ]);

    const range = (start: number, count: number) =>
      Array.from({ length: count }, (_, index) => start + index).join(",");
    const expected = [
      ...kinds.map(([name, size]) => `${name}:${range(8, 2 * size)}`),
      "zeros:0,0,0,0,0,0",
      `dataview:${range(2, 5)}`,
      `dataview-tail:${range(60, 4)}`,
      `append:${range(0, 2)},${range(4, 4)}`,
      `promise:${range(10, 4)},${range(20, 3)}`,
      "grown:1,1,0,0,0,0,0,0",
      "grown-dataview:0,0,0,0,0,0",
      "out-of-bounds:",
      "out-of-bounds-dataview:TypeError:false",
      "detached:",
      "detached-dataview:TypeError:false",
      "buffer:TypeError:false",
    ];
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString()).trim();
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode view write run should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const actual = stdout.split("\n");
    if (JSON.stringify(actual) !== JSON.stringify(expected))
      throw new Error(`Sandbox mode should write each view's bytes, expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: fs writes a string's unpaired surrogates as U+FFFD...", async () => {
  // writeFileSync, appendFileSync, the callback writeFile and fs.promises.writeFile store TextEncoder's bytes, as Node's
  // and Bun's fs do (the shared check also runs standalone: bun run scripts/test-cli-output-encoding.ts)
  verifySandboxFileEncoding(RUNNER);
});

await section("Runner sandbox mode: binary reads, writes, diffs and write-back keep every byte...", async () => {
  // readFileSync hands the file's own bytes to its Uint8Array, writeFileSync
  // copies a view's range at once, and the diff and write-back compare files
  // in place a word at a time; sizes either side of a word reach the tail.
  const tmp = makeNativeTmp();
  try {
    const bytesOf = (size: number, seed: number) =>
      Buffer.from(Array.from({ length: size }, (_, index) => (index * 131 + seed * 17 + 7) & 0xff));
    const sizes = [0, 1, 7, 8, 9, 16, 4099];
    const files: Record<string, Buffer> = {
      "last.bin": bytesOf(9, 1),
      "word.bin": bytesOf(16, 2),
      "same.bin": bytesOf(4099, 3),
      "empty.bin": bytesOf(0, 4),
      "short.bin": bytesOf(9, 5),
    };
    for (const size of sizes) files[`source-${size}.bin`] = bytesOf(size, size);
    const tree = writeSandboxTree(
      tmp,
      Object.entries(files).map(([name, bytes]) => ({ path: `/${name}`, base64: bytes.toString("base64") })),
    );
    const script = join(tmp, "main.js");
    writeFileSync(script, [
      'import fs from "fs";',
      `for (const size of [${sizes.join(", ")}]) {`,
      '  const bytes = fs.readFileSync(`/data/source-${size}.bin`);',
      '  fs.writeFileSync(`/data/copy-${size}.bin`, bytes);',
      '}',
      'const last = fs.readFileSync("/data/last.bin");',
      'last[last.length - 1] ^= 1;',
      'fs.writeFileSync("/data/last.bin", last);',
      'const word = fs.readFileSync("/data/word.bin");',
      'word[3] ^= 0x80;',
      'fs.writeFileSync("/data/word.bin", word);',
      'fs.writeFileSync("/data/same.bin", fs.readFileSync("/data/same.bin"));',
      'fs.writeFileSync("/data/empty.bin", fs.readFileSync("/data/empty.bin"));',
      'const short = fs.readFileSync("/data/short.bin");',
      'fs.writeFileSync("/data/short.bin", short.subarray(0, short.length - 1));',
      'console.log("done");',
    ].join("\n"));

    const diff = join(tmp, "diff.json");
    const proc = Bun.spawnSync(
      [RUNNER, script, "--copy-rw", `${tree}=/data`, "--source-type=module", `--diff-file=${diff}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stderr = normalizeLineEndings(proc.stderr.toString());
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode binary round trip should exit 0, got ${proc.exitCode}: ${stderr}`);
    for (const size of sizes) {
      const copied = readFileSync(join(tree, `copy-${size}.bin`));
      if (!copied.equals(files[`source-${size}.bin`]))
        throw new Error(`Sandbox mode should copy every byte of a ${size}-byte file, got ${copied.toString("hex")}`);
    }
    const expectedLast = Buffer.from(files["last.bin"]);
    expectedLast[8] ^= 1;
    const expectedWord = Buffer.from(files["word.bin"]);
    expectedWord[3] ^= 0x80;
    const expectedHost: [string, Buffer][] = [
      ["last.bin", expectedLast],
      ["word.bin", expectedWord],
      ["same.bin", files["same.bin"]],
      ["empty.bin", files["empty.bin"]],
      ["short.bin", files["short.bin"].subarray(0, 8)],
    ];
    for (const [name, bytes] of expectedHost)
      if (!readFileSync(join(tree, name)).equals(bytes))
        throw new Error(`Sandbox mode write-back left ${name} as ${readFileSync(join(tree, name)).toString("hex")}`);

    const written = stderr.split("\n")
      .filter((line) => line.startsWith("write-back: ") && !line.includes("file(s) written"))
      .map((line) => line.replace(/\\/g, "/").replace(/^.*\//, ""))
      .sort();
    const expectedWritten = [...sizes.map((size) => `copy-${size}.bin`), "last.bin", "short.bin", "word.bin"].sort();
    if (JSON.stringify(written) !== JSON.stringify(expectedWritten))
      throw new Error(`Sandbox mode should write back only changed files, expected ${JSON.stringify(expectedWritten)}, got ${JSON.stringify(written)}`);

    const changes = JSON.parse(readFileSync(diff, "utf-8")).changes
      .map((change: any) => `${change.kind} ${change.path} ${change.oldBytes} ${change.newBytes}`)
      .sort();
    const expectedChanges = [
      ...sizes.map((size) => `create /data/copy-${size}.bin 0 ${size}`),
      "modify /data/last.bin 9 9",
      "modify /data/short.bin 9 8",
      "modify /data/word.bin 16 16",
    ].sort();
    if (JSON.stringify(changes) !== JSON.stringify(expectedChanges))
      throw new Error(`Sandbox mode JSON diff should list each changed file once, expected ${JSON.stringify(expectedChanges)}, got ${JSON.stringify(changes)}`);

    const unifiedDiff = join(tmp, "diff.diff");
    const unifiedProc = Bun.spawnSync(
      [RUNNER, script, "--copy", `${tree}=/data`, "--source-type=module", `--diff-file=${unifiedDiff}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (unifiedProc.exitCode !== 0)
      throw new Error(`Sandbox mode unified diff run should exit 0, got ${unifiedProc.exitCode}: ${unifiedProc.stderr.toString()}`);
    const headers = normalizeLineEndings(readFileSync(unifiedDiff, "latin1"))
      .split("\n")
      .filter((line) => line.startsWith("+++ /data/"))
      .map((line) => line.slice(4))
      .sort();
    // The first run wrote its changes back, so this run's baseline already
    // holds the copies: rewriting them, same.bin and empty.bin with the same
    // bytes changes nothing, while last.bin, word.bin and short.bin change
    // again.
    const expectedHeaders = ["/data/last.bin", "/data/short.bin", "/data/word.bin"];
    if (JSON.stringify(headers) !== JSON.stringify(expectedHeaders))
      throw new Error(`Sandbox mode unified diff should list each changed file once, expected ${JSON.stringify(expectedHeaders)}, got ${JSON.stringify(headers)}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: readFileSync is refused at the memory limit with a RangeError...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      { path: "/big.bin", base64: Buffer.alloc(4 * 1024 * 1024, 7).toString("base64") },
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'try { fs.readFileSync("/big.bin"); console.log("read"); }',
          'catch (error) { console.log(error.name); }',
          'console.log(fs.readFileSync("/main.js", "utf8").length > 0);',
        ].join("\n"),
      },
    ]);
    for (const [limit, expected] of [["2MiB", "RangeError\ntrue"], ["64MiB", "read\ntrue"]]) {
      const proc = Bun.spawnSync(
        [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module", `--max-memory=${limit}`],
        { stdout: "pipe", stderr: "pipe" },
      );
      const stdout = normalizeLineEndings(proc.stdout.toString()).trim();
      if (proc.exitCode !== 0 || stdout !== expected)
        throw new Error(`Sandbox mode readFileSync under --max-memory=${limit} should print ${JSON.stringify(expected)} and exit 0, got ${proc.exitCode}: ${stdout} ${proc.stderr.toString()}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: aliases and import maps resolve sandbox module paths...", async () => {
  const tmp = makeNativeTmp();
  try {
    const importMap = join(tmp, "import-map.json");
    writeFileSync(importMap, JSON.stringify({ imports: { "#lib/": "/lib/", "#rel/": "./lib/" } }));
    const tree = writeSandboxTree(tmp, [
      {
        path: "/alias-main.js",
        text: [
          'import { label } from "@lib/alias.js";',
          'console.log(label);',
        ].join("\n"),
      },
      {
        path: "/map-main.js",
        text: [
          'import { label } from "#lib/map.js";',
          'import { relativeLabel } from "#rel/relative.js";',
          'console.log(label);',
          'console.log(relativeLabel);',
        ].join("\n"),
      },
      { path: "/lib/alias.js", text: 'export const label = "alias-ok";' },
      { path: "/lib/map.js", text: 'export const label = "map-ok";' },
      { path: "/lib/relative.js", text: 'export const relativeLabel = "relative-ok";' },
    ]);

    const aliasProc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/alias-main.js", "--source-type=module", "--alias", "@lib/=/lib/"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const aliasStdout = normalizeLineEndings(aliasProc.stdout.toString());
    if (aliasProc.exitCode !== 0)
      throw new Error(`Sandbox mode alias import should exit 0, got ${aliasProc.exitCode}: ${aliasProc.stderr.toString()}`);
    if (!containsLine(aliasStdout, "alias-ok"))
      throw new Error(`Sandbox mode alias import should print alias-ok, got: ${aliasStdout}`);

    const importMapProc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/map-main.js", "--source-type=module", `--import-map=${importMap}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    const importMapStdout = normalizeLineEndings(importMapProc.stdout.toString());
    if (importMapProc.exitCode !== 0)
      throw new Error(`Sandbox mode import map should exit 0, got ${importMapProc.exitCode}: ${importMapProc.stderr.toString()}`);
    if (!containsLine(importMapStdout, "map-ok"))
      throw new Error(`Sandbox mode import map should print map-ok, got: ${importMapStdout}`);
    if (!containsLine(importMapStdout, "relative-ok"))
      throw new Error(`Sandbox mode import map should print relative-ok, got: ${importMapStdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: Windows-style sandbox paths normalize to virtual paths...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: String.raw`\main.js`,
        text: [
          'import fs from "fs";',
          'import { $, runScript } from "goccia";',
          'fs.writeFileSync("\\\\hello.txt", "hello");',
          'console.log(fs.readFileSync("/hello.txt", "utf8"));',
          'console.log((await $("cat \'\\\\hello.txt\'").text()).trim());',
          'const child = runScript("\\\\child.js", {',
          '  sandbox: true,',
          '  copy: ["\\\\child.js", { from: "\\\\hello.txt", to: "\\\\copied\\\\" }],',
          '  diff: true,',
          '});',
          'console.log(child.stdout.trim());',
          'const shellChild = await $("goccia \'\\\\child.js\'").text();',
          'console.log(shellChild.trim());',
        ].join("\n"),
      },
      {
        path: String.raw`\child.js`,
        text: [
          'import fs from "fs";',
          'if (fs.existsSync("\\\\copied\\\\hello.txt")) console.log(fs.readFileSync("\\\\copied\\\\hello.txt", "utf8"));',
          'else console.log("child-shared");',
        ].join("\n"),
      },
    ]);

    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, String.raw`--entry=\main.js`, "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString());
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode Windows-style paths should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    for (const expected of ["hello", "child-shared"]) {
      if (!containsLine(stdout, expected))
        throw new Error(`Sandbox mode Windows-style paths should include ${JSON.stringify(expected)}, got: ${stdout}`);
    }
    const helloCount = stdout.split("\n").filter((line) => line === "hello").length;
    if (helloCount !== 3)
      throw new Error(`Sandbox mode Windows-style paths should print hello three times, got ${helloCount} in: ${stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: the sandbox section rejects non-string entries...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    for (const [label, sandbox, needle] of [
      ["null copy entry", { copy: [null] }, '"sandbox.copy" must be an array of strings'],
      ["numeric copy-rw entry", { "copy-rw": [42] }, '"sandbox.copy-rw" must be an array of strings'],
      ["a single string for copy", { copy: "src" }, '"sandbox.copy" must be an array of strings'],
      ["an empty target", { "copy-rw": ["out="] }, '"sandbox.copy-rw" entry "out=" names no sandbox path after "="'],
      ["a relative entry", { entry: "main.js" }, '"sandbox.entry": "main.js" is not an absolute sandbox path; start it with /'],
      ["object entry", { entry: { path: "/main.js" } }, '"sandbox.entry" must be a string'],
      ["non-object section", true, '"sandbox" must be an object'],
    ] as const) {
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ sandbox }));
      const proc = Bun.spawnSync(
        [RUNNER, join(tmp, "main.js"), "-P"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode !== 2)
        throw new Error(`Sandbox mode ${label} should exit 2, got ${proc.exitCode}: ${output}`);
      if (!output.includes(needle))
        throw new Error(`Sandbox mode ${label} should report ${JSON.stringify(needle)}, got: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: unified diff includes deleted copied files...", async () => {
  const tmp = makeNativeTmp();
  try {
    const diff = join(tmp, "diff.diff");
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'fs.rmSync("/remove.txt");',
        ].join("\n"),
      },
      { path: "/remove.txt", text: "gone" },
    ]);

    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module", `--diff-file=${diff}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode unified delete diff should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const diffText = readFileSync(diff, "utf-8");
    if (!diffText.includes("--- /remove.txt") || !diffText.includes("@@ sandbox file deleted @@") || !diffText.includes("-gone"))
      throw new Error(`Sandbox mode unified delete diff should include deleted file content, got: ${diffText}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a sandbox write does not reach the host without --copy-rw...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = join(tmp, "tree");
    mkdirSync(tree, { recursive: true });
    writeFileSync(join(tree, "kept.txt"), "before");
    const entry = join(tmp, "main.js");
    writeFileSync(entry, [
      'import fs from "fs";',
      'fs.writeFileSync("/src/kept.txt", "after");',
      'fs.writeFileSync("/main.js", "overwritten");',
    ].join("\n"));

    const proc = Bun.spawnSync(
      [RUNNER, entry, "--copy", `${tree}=/src`, "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode write without --copy-rw should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (readFileSync(join(tree, "kept.txt"), "utf-8") !== "before")
      throw new Error("SECURITY: Sandbox mode wrote to a copied host file without --copy-rw");
    if (!readFileSync(entry, "utf-8").includes("fs.writeFileSync"))
      throw new Error("SECURITY: Sandbox mode wrote to the host entry file");
    // Write-back runs only when an input was copied with --copy-rw, so a
    // run without one has nothing to report.
    if (proc.stderr.toString().includes("write-back:"))
      throw new Error(`Sandbox mode without --copy-rw should print no write-back report, got: ${proc.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --copy-rw writes back only read-write inputs, reporting on stderr...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = join(tmp, "tree");
    mkdirSync(join(tree, "nested"), { recursive: true });
    writeFileSync(join(tree, "kept.txt"), "before");
    writeFileSync(join(tree, "gone.txt"), "still here");
    const readOnly = join(tmp, "ro");
    mkdirSync(readOnly, { recursive: true });
    writeFileSync(join(readOnly, "ro.txt"), "read-only before");
    const entry = join(tmp, "main.js");
    writeFileSync(entry, [
      'import fs from "fs";',
      'fs.writeFileSync("/src/kept.txt", "after");',
      'fs.writeFileSync("/src/nested/added.txt", "new");',
      'fs.writeFileSync("/loose.txt", "nowhere to go");',
      'fs.writeFileSync("/ro/ro.txt", "read-only after");',
      'fs.rmSync("/src/gone.txt");',
      'console.log("guest-output");',
    ].join("\n"));

    const proc = Bun.spawnSync(
      [RUNNER, entry, "--copy-rw", `${tree}=/src`, "--copy", `${readOnly}=/ro`, "--source-type=module", "--diff"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString());
    const stderr = normalizeLineEndings(proc.stderr.toString());
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode --copy-rw should exit 0, got ${proc.exitCode}: ${stderr}`);
    if (readFileSync(join(tree, "kept.txt"), "utf-8") !== "after")
      throw new Error("Sandbox mode --copy-rw should update a changed file");
    if (readFileSync(join(tree, "nested", "added.txt"), "utf-8") !== "new")
      throw new Error("Sandbox mode --copy-rw should create a file added under a read-write directory");
    if (!existsSync(join(tree, "gone.txt")))
      throw new Error("Sandbox mode --copy-rw should not delete a host file the sandbox removed");
    if (readFileSync(join(readOnly, "ro.txt"), "utf-8") !== "read-only before")
      throw new Error("SECURITY: Sandbox mode wrote back an input copied with --copy");
    if (existsSync(join(tmp, "loose.txt")))
      throw new Error("SECURITY: Sandbox mode wrote back a path nothing was copied to");

    for (const expected of [
      `write-back: ${join(tree, "kept.txt")}`,
      `write-back: ${join(tree, "nested", "added.txt")}`,
      "write-back: /loose.txt was not copied from the host, skipped",
      "write-back: /ro/ro.txt was copied without write-back, skipped (use --copy-rw to write it back)",
      "write-back: 2 file(s) written, 2 skipped",
    ]) {
      if (!containsLine(stderr, expected))
        throw new Error(`Sandbox mode --copy-rw report should include ${JSON.stringify(expected)} on stderr, got: ${stderr}`);
    }
    // stdout is the guest's output and then the diff, nothing else.
    if (stdout.includes("write-back:"))
      throw new Error(`Sandbox mode write-back report leaked into stdout: ${stdout}`);
    const newline = stdout.indexOf("\n");
    if (stdout.slice(0, newline) !== "guest-output")
      throw new Error(`Sandbox mode stdout should start with the guest's output, got: ${stdout}`);
    const diff = JSON.parse(stdout.slice(newline + 1));
    if (!diff.changes.some((c: any) => c.kind === "create" && c.path === "/src/nested/added.txt"))
      throw new Error(`Sandbox mode diff should include the created file, got: ${JSON.stringify(diff.changes)}`);
  } finally {
    clean(tmp);
  }
});

/**
 * The environment of a run with no locale variable but those in `assignments`
 * (LANG, LC_ALL or LC_CTYPE), so the process code page follows only them.
 */
const localeEnv = (assignments: Record<string, string>): Record<string, string | undefined> => {
  const env: Record<string, string | undefined> = { ...process.env };
  delete env.LANG;
  delete env.LC_ALL;
  delete env.LC_CTYPE;
  return { ...env, ...assignments };
};

// Every name a guest prints goes through this escape, so the output is ASCII whatever the locale makes of a name.
const SANDBOX_NAME_ESCAPE =
  'const esc = (s) => s.replace(/[^\\x20-\\x7e]/g, (c) => "\\\\u" + c.charCodeAt(0).toString(16).padStart(4, "0"));';

await section("Runner sandbox mode: a file's name is the script's string under every locale (#2871)...", async () => {
  // Each row of the issue's tables is its own check; every failing row is reported, not only the first.
  const failures: string[] = [];
  const check = (row: string, ok: boolean, detail: string): void => {
    if (!ok) failures.push(`${row}: ${detail}`);
  };
  // A JSON diff's changes. Text that does not parse, or a file that is not there, gives none, so its row fails on its own.
  const diffChanges = (text: string): any[] => {
    try {
      const changes = JSON.parse(text).changes;
      return Array.isArray(changes) ? changes : [];
    } catch {
      return [];
    }
  };
  const diffFileChanges = (path: string): any[] => (existsSync(path) ? diffChanges(readFileSync(path, "utf-8")) : []);
  // Windows makes UTF-8 the process code page whatever a locale variable says, so only the default locale runs there.
  const localeDecidesCodePage = process.platform !== "win32";
  const asciiLocales: [string, Record<string, string>][] = [["no locale variable", {}]];
  if (localeDecidesCodePage) asciiLocales.push(["LC_ALL=C", ASCII_LOCALE]);
  const tmp = makeNativeTmp();
  try {
    // inside.js: two names that differ only in a non-ASCII character are two files, listed as written.
    const inside = join(tmp, "inside");
    mkdirSync(inside, { recursive: true });
    writeFileSync(join(inside, "inside.js"), [
      'import { writeFileSync, readFileSync, readdirSync, existsSync } from "fs";',
      SANDBOX_NAME_ESCAPE,
      'writeFileSync("/\\u00e9.txt", "a");',
      'writeFileSync("/\\u00fc.txt", "bb");',
      'console.log(JSON.stringify([readFileSync("/\\u00e9.txt", "utf8"), existsSync("/?.txt"), readdirSync("/").map(esc)]));',
      "",
    ].join("\n"));
    for (const [label, assignments] of asciiLocales) {
      const proc = Bun.spawnSync([resolve(RUNNER), "inside.js", "--sandbox"], {
        cwd: inside, env: localeEnv(assignments), stdout: "pipe", stderr: "pipe",
      });
      const stdout = proc.stdout.toString().trim();
      let out: [string, boolean, string[]] = ["", true, []];
      try {
        out = JSON.parse(stdout);
      } catch {
        failures.push(`inside.js with ${label}: exit=${proc.exitCode} stdout=${stdout} stderr=${proc.stderr.toString()}`);
        continue;
      }
      check(`inside.js with ${label}, content of /é.txt`, out[0] === "a", `expected a, got ${out[0]}`);
      check(`inside.js with ${label}, existsSync("/?.txt")`, out[1] === false, `expected false, got ${out[1]}`);
      check(
        `inside.js with ${label}, readdirSync("/")`,
        JSON.stringify(out[2]) === '["inside.js","\\\\u00e9.txt","\\\\u00fc.txt"]',
        `expected inside.js, \\u00e9.txt, \\u00fc.txt, got ${JSON.stringify(out[2])}`,
      );
    }

    // rw.js under --copy-rw: the diff names each file once under its own name, and the write-back writes a name the
    // locale's encoding spells and skips, reports and fails on one it cannot.
    const rwScript = [
      'import { writeFileSync } from "fs";',
      'writeFileSync("/tree/\\u00e9.txt", "a");',
      'writeFileSync("/tree/\\u00fc.txt", "bb");',
      'writeFileSync("/tree/plain.txt", "ccc");',
      "",
    ].join("\n");
    const hostFiles = (tree: string): string =>
      JSON.stringify(readdirSync(tree).sort().map((name) => [name, readFileSync(join(tree, name), "utf-8")]));
    for (const [label, assignments] of asciiLocales) {
      const env = localeEnv(assignments);
      const work = join(tmp, `rw-${Object.keys(assignments).length}`);
      mkdirSync(join(work, "tree"), { recursive: true });
      writeFileSync(join(work, "rw.js"), rwScript);
      // the diff in a file is UTF-8 whatever the locale, so it shows the names exactly
      const proc = Bun.spawnSync(
        [resolve(RUNNER), "rw.js", "--copy-rw", "tree", "--diff=json", "--diff-file=diff.json"],
        { cwd: work, env, stdout: "pipe", stderr: "pipe" },
      );
      const stderr = normalizeLineEndings(proc.stderr.toString());
      const creates = diffFileChanges(join(work, "diff.json"))
        .filter((c: any) => c.kind === "create")
        .map((c: any) => [c.path, c.newBytes]);
      const expectedCreates = [["/tree/plain.txt", 3], ["/tree/é.txt", 1], ["/tree/ü.txt", 2]];
      check(
        `rw.js --copy-rw with ${label}, create entries`,
        JSON.stringify(creates) === JSON.stringify(expectedCreates),
        `expected ${JSON.stringify(expectedCreates)}, got ${JSON.stringify(creates)}`,
      );
      // the printed diff has the same entries, each once, whatever a locale does to the name's spelling
      mkdirSync(join(work, "empty"));
      const printedProc = Bun.spawnSync([resolve(RUNNER), "rw.js", "--sandbox", "--copy", "empty=/tree", "--diff=json"], {
        cwd: work, env, stdout: "pipe", stderr: "pipe",
      });
      const printed = diffChanges(printedProc.stdout.toString()).filter((c: any) => c.kind === "create");
      check(
        `rw.js --diff=json on stdout with ${label}, create entries`,
        printedProc.exitCode === 0 && JSON.stringify(printed.map((c: any) => c.newBytes)) === "[3,1,2]",
        `expected sizes 3, 1, 2, got ${printedProc.stdout.toString()}`,
      );
      if (label === "LC_ALL=C") {
        const skipped =
          " has a character in its name that this locale's encoding cannot spell, skipped (run under a UTF-8 locale to write it back)";
        check(
          `rw.js --copy-rw with ${label}, files on the host`,
          hostFiles(join(work, "tree")) === JSON.stringify([["plain.txt", "ccc"]]),
          `expected only plain.txt, got ${hostFiles(join(work, "tree"))}`,
        );
        check(
          `rw.js --copy-rw with ${label}, report and exit status`,
          proc.exitCode === 1 &&
            stderr.split("\n").filter((line) => line.startsWith("write-back: ") && line.endsWith(skipped)).length === 2 &&
            containsLine(stderr, `write-back: ${join(work, "tree", "plain.txt")}`) &&
            containsLine(stderr, "write-back: 1 file(s) written, 2 skipped"),
          `expected the two names skipped and reported and exit 1, got exit=${proc.exitCode} stderr=${stderr}`,
        );
      } else {
        const expectedHost = JSON.stringify([["plain.txt", "ccc"], ["é.txt", "a"], ["ü.txt", "bb"]]);
        check(
          `rw.js --copy-rw with ${label}, files on the host`,
          hostFiles(join(work, "tree")) === expectedHost,
          `expected ${expectedHost}, got ${hostFiles(join(work, "tree"))}`,
        );
        check(
          `rw.js --copy-rw with ${label}, report and exit status`,
          proc.exitCode === 0 && containsLine(stderr, "write-back: 3 file(s) written, 0 skipped"),
          `expected 3 written and exit 0, got exit=${proc.exitCode} stderr=${stderr}`,
        );
      }
    }

    // Pairs that one locale or another merged: two files in each, in code point order, under every locale here.
    // The engine takes its code page from the locale's name alone, so these rows need no installed locale.
    const pairs = join(tmp, "pairs");
    mkdirSync(pairs, { recursive: true });
    writeFileSync(join(pairs, "pairs.js"), [
      'import { writeFileSync, readFileSync, readdirSync, mkdirSync } from "fs";',
      SANDBOX_NAME_ESCAPE,
      'const pairs = [["\\u00e9", "\\u00fc"], ["\\u20ac", "\\u0142"], ["\\u{1F600}", "\\u{1F601}"], ["\\uD800", "\\uD801"], ["a", "A"]];',
      "const out = pairs.map(([first, second], i) => {",
      "  try {",
      '    mkdirSync("/p" + i);',
      '    writeFileSync("/p" + i + "/" + first + ".txt", "first");',
      '    writeFileSync("/p" + i + "/" + second + ".txt", "second");',
      '    return [readFileSync("/p" + i + "/" + first + ".txt", "utf8"), readdirSync("/p" + i).map(esc)];',
      "  } catch (e) {",
      "    return [String(e.message), []];",
      "  }",
      "});",
      "console.log(JSON.stringify(out));",
      "",
    ].join("\n"));
    const pairNames = ["é and ü", "€ and ł", "U+1F600 and U+1F601", "unpaired U+D800 and U+D801", "a and A"];
    const expectedPairs = [
      ["first", ["\\u00e9.txt", "\\u00fc.txt"]],
      ["first", ["\\u0142.txt", "\\u20ac.txt"]],
      ["first", ["\\ud83d\\ude00.txt", "\\ud83d\\ude01.txt"]],
      ["first", ["\\ud800.txt", "\\ud801.txt"]],
      ["first", ["A.txt", "a.txt"]],
    ];
    const pairLocales: [string, Record<string, string>][] = [...asciiLocales];
    if (localeDecidesCodePage) {
      pairLocales.push(
        ["LANG=de_DE.ISO-8859-1", { LANG: "de_DE.ISO-8859-1" }],
        ["LANG=de_DE.ISO-8859-15", { LANG: "de_DE.ISO-8859-15" }],
      );
    }
    for (const [label, assignments] of pairLocales) {
      const proc = Bun.spawnSync([resolve(RUNNER), "pairs.js", "--sandbox"], {
        cwd: pairs, env: localeEnv(assignments), stdout: "pipe", stderr: "pipe",
      });
      let out: unknown[] = [];
      try {
        out = JSON.parse(proc.stdout.toString());
      } catch {
        failures.push(`pairs.js with ${label}: exit=${proc.exitCode} stdout=${proc.stdout.toString()} stderr=${proc.stderr.toString()}`);
        continue;
      }
      expectedPairs.forEach((expected, i) =>
        check(
          `names that differ only in ${pairNames[i]}, with ${label}`,
          JSON.stringify(out[i]) === JSON.stringify(expected),
          `expected two files ${JSON.stringify(expected)}, got ${JSON.stringify(out[i])}`,
        ),
      );
    }

    // A module's own address spells each name as its UTF-8 bytes under every locale: a module reads a file beside it
    // through import.meta.url, import.meta.resolve names the file an import would load, and two modules whose names
    // differ only in a non-ASCII character have two addresses.
    const modules = join(tmp, "modules");
    mkdirSync(modules, { recursive: true });
    const besideSource = [
      'import { readFileSync } from "fs";',
      'export const beside = readFileSync(decodeURIComponent(new URL("./data.txt", import.meta.url).pathname), "utf8");',
      'export const resolved = import.meta.resolve("./\\u00fc.js");',
      "",
    ].join("\n");
    writeFileSync(join(modules, "modules.js"), [
      'import { writeFileSync, mkdirSync } from "fs";',
      'mkdirSync("/d\\u00e9");',
      'writeFileSync("/d\\u00e9/data.txt", "beside");',
      'writeFileSync("/d\\u00e9/\\u00e9.js", "export const url = import.meta.url;");',
      'writeFileSync("/d\\u00e9/\\u00fc.js", "export const url = import.meta.url;");',
      `writeFileSync("/d\\u00e9/beside.js", ${JSON.stringify(besideSource)});`,
      "const out = [];",
      "try {",
      '  const beside = await import("/d\\u00e9/beside.js");',
      "  out.push(beside.beside, beside.resolved);",
      "} catch (e) {",
      "  out.push(String(e.message), \"\");",
      "}",
      'out.push((await import("/d\\u00e9/\\u00e9.js")).url, (await import("/d\\u00e9/\\u00fc.js")).url);',
      "console.log(JSON.stringify(out));",
      "",
    ].join("\n"));
    const expectedModules = ["beside", "file:///d%C3%A9/%C3%BC.js", "file:///d%C3%A9/%C3%A9.js", "file:///d%C3%A9/%C3%BC.js"];
    const moduleRows = [
      "a file read through import.meta.url",
      "import.meta.resolve of a module beside it",
      "import.meta.url of é.js",
      "import.meta.url of ü.js",
    ];
    for (const [label, assignments] of pairLocales) {
      const proc = Bun.spawnSync([resolve(RUNNER), "modules.js", "--sandbox"], {
        cwd: modules, env: localeEnv(assignments), stdout: "pipe", stderr: "pipe",
      });
      let out: unknown[] = [];
      try {
        out = JSON.parse(proc.stdout.toString());
      } catch {
        failures.push(`modules.js with ${label}: exit=${proc.exitCode} stdout=${proc.stdout.toString()} stderr=${proc.stderr.toString()}`);
        continue;
      }
      expectedModules.forEach((expected, i) =>
        check(`${moduleRows[i]}, with ${label}`, out[i] === expected, `expected ${expected}, got ${JSON.stringify(out[i])}`),
      );
    }

    // An unpaired surrogate has no host name in any locale: skipped and reported, while the JSON diff keeps it as \u.
    const lone = join(tmp, "lone");
    mkdirSync(join(lone, "tree"), { recursive: true });
    writeFileSync(join(lone, "lone.js"), [
      'import { writeFileSync } from "fs";',
      'writeFileSync("/tree/\\uD800.txt", "a");',
      'writeFileSync("/tree/\\uD801.txt", "bb");',
      'writeFileSync("/tree/plain.txt", "ccc");',
      "",
    ].join("\n"));
    const loneProc = Bun.spawnSync([resolve(RUNNER), "lone.js", "--copy-rw", "tree", "--diff-file=diff.json"], {
      cwd: lone, env: localeEnv({}), stdout: "pipe", stderr: "pipe",
    });
    const loneStderr = normalizeLineEndings(loneProc.stderr.toString());
    const loneSkip = " has an unpaired surrogate in its name, which no host file name spells, skipped";
    check(
      "unpaired-surrogate names under --copy-rw, report and exit status",
      loneProc.exitCode === 1 &&
        loneStderr.split("\n").filter((line) => line.endsWith(loneSkip)).length === 2 &&
        containsLine(loneStderr, "write-back: 1 file(s) written, 2 skipped"),
      `expected both skipped and reported and exit 1, got exit=${loneProc.exitCode} stderr=${loneStderr}`,
    );
    check(
      "unpaired-surrogate names under --copy-rw, files on the host",
      JSON.stringify(readdirSync(join(lone, "tree"))) === '["plain.txt"]',
      `expected only plain.txt, got ${JSON.stringify(readdirSync(join(lone, "tree")))}`,
    );
    const loneDiff = existsSync(join(lone, "diff.json")) ? readFileSync(join(lone, "diff.json"), "utf-8") : "";
    check(
      "unpaired-surrogate names under --copy-rw, the JSON diff",
      loneDiff.includes('"/tree/\\ud800.txt"') && loneDiff.includes('"/tree/\\ud801.txt"') &&
        JSON.stringify(diffChanges(loneDiff).map((c: any) => c.path)) ===
          JSON.stringify(["/tree/plain.txt", "/tree/\uD800.txt", "/tree/\uD801.txt"]),
      `expected each name once as a \\u escape, got ${loneDiff}`,
    );

    // The unified format has no escape: a --diff-file spells the surrogate as U+FFFD.
    mkdirSync(join(lone, "empty"));
    const loneUnified = Bun.spawnSync(
      [resolve(RUNNER), "lone.js", "--sandbox", "--copy", "empty=/tree", "--diff-file=diff.diff"],
      { cwd: lone, env: localeEnv({}), stdout: "pipe", stderr: "pipe" },
    );
    const unifiedText = existsSync(join(lone, "diff.diff")) ? readFileSync(join(lone, "diff.diff"), "utf-8") : "";
    check(
      "unpaired-surrogate names in a unified --diff-file",
      loneUnified.exitCode === 0 && containsLine(unifiedText, "--- /tree/\uFFFD.txt") &&
        containsLine(unifiedText, "+++ /tree/\uFFFD.txt"),
      `expected U+FFFD in the name and exit 0, got exit=${loneUnified.exitCode} stderr=${loneUnified.stderr.toString()} file=${unifiedText}`,
    );

    // Guard: under a UTF-8 locale the listings keep their order, readdirSync and the diff in code point order, the
    // shell's ls in UTF-16 code unit order (JavaScript's default sort). The diff orders whole paths, so d.txt comes
    // before what the directory d holds: "." sorts before "/", where a walk of the tree would list d's files first.
    const order = join(tmp, "order");
    mkdirSync(join(order, "tree"), { recursive: true });
    writeFileSync(join(order, "order.js"), [
      'import { writeFileSync, readdirSync, mkdirSync } from "fs";',
      'import { $ } from "goccia";',
      SANDBOX_NAME_ESCAPE,
      'const names = ["z", "B", "a", "\\u00e9", "\\u00c9", "\\u4e2d", "\\ue000", "\\ufffd", "\\uffff", "\\u{10000}", "\\u{1F600}"];',
      'mkdirSync("/tree/d", { recursive: true });',
      'for (const n of [...names].reverse()) writeFileSync("/tree/d/" + n, n);',
      'writeFileSync("/tree/d.txt", "beside");',
      'const ls = (await $`ls /tree/d`.text()).trim().split("\\n");',
      'console.log(JSON.stringify([readdirSync("/tree/d").map(esc), ls.map(esc)]));',
      "",
    ].join("\n"));
    const orderProc = Bun.spawnSync([resolve(RUNNER), "order.js", "--copy", "tree=/tree", "--diff-file=diff.json"], {
      cwd: order, env: localeEnv({}), stdout: "pipe", stderr: "pipe",
    });
    const codePointOrder = ["B", "a", "z", "\\u00c9", "\\u00e9", "\\u4e2d", "\\ue000", "\\ufffd", "\\uffff", "\\ud800\\udc00", "\\ud83d\\ude00"];
    const codeUnitOrder = ["B", "a", "z", "\\u00c9", "\\u00e9", "\\u4e2d", "\\ud800\\udc00", "\\ud83d\\ude00", "\\ue000", "\\ufffd", "\\uffff"];
    const expectedOrder = JSON.stringify([codePointOrder, codeUnitOrder]);
    check(
      "listing order under UTF-8 (readdirSync, ls)",
      orderProc.exitCode === 0 && orderProc.stdout.toString().trim() === expectedOrder,
      `expected ${expectedOrder}, got exit=${orderProc.exitCode} stdout=${orderProc.stdout.toString()}`,
    );
    const diffOrder = diffFileChanges(join(order, "diff.json")).map((c: any) => c.path);
    const expectedDiffOrder = [
      "/tree/d",
      "/tree/d.txt",
      ...["B", "a", "z", "É", "é", "中", "", "�", "￿", "\u{10000}", "\u{1F600}"].map((n) => "/tree/d/" + n),
    ];
    check(
      "listing order under UTF-8 (the diff)",
      JSON.stringify(diffOrder) === JSON.stringify(expectedDiffOrder),
      `expected code point order, got ${JSON.stringify(diffOrder)}`,
    );
  } finally {
    clean(tmp);
  }
  if (failures.length > 0) throw new Error(`${failures.length} row(s) failed:\n    ${failures.join("\n    ")}`);
});

await section("goccia:ast expression-style example: fixes quotes, trailing commas (specifier lists included) and long lines, keeping them only under --copy-rw...", async () => {
  const tmp = makeNativeTmp();
  try {
    const example = join(dirname(fileURLToPath(import.meta.url)), "..", "examples", "_experimental", "expression-style.mjs");
    const tree = join(tmp, "tree");
    mkdirSync(tree, { recursive: true });
    const original = [
      'import { join } from "./paths.js";',
      'const quoted = "it\'s";',
      'const list = [',
      '  "one",',
      '  2',
      '];',
      'const sum = (',
      '  first,',
      '  second',
      ') => first + second;',
      'const spread = (',
      '  head,',
      '  ...tail',
      ') => head;',
      'report("a message long enough to push this line past eighty columns", first, second);',
      'keep(firstArgumentValue, /* a comment stays put */ secondArgumentValue, thirdArgument);',
      'import {',
      '  alpha,',
      '  beta',
      '} from "./letters.js";',
      'export {',
      '  alpha',
      '};',
      '',
    ].join("\n");
    const expected = [
      "import { join } from './paths.js';",
      'const quoted = "it\'s";',
      'const list = [',
      "  'one',",
      '  2,',
      '];',
      'const sum = (',
      '  first,',
      '  second,',
      ') => first + second;',
      'const spread = (',
      '  head,',
      '  ...tail',
      ') => head;',
      'report(',
      "  'a message long enough to push this line past eighty columns',",
      '  first,',
      '  second,',
      ');',
      'keep(firstArgumentValue, /* a comment stays put */ secondArgumentValue, thirdArgument);',
      'import {',
      '  alpha,',
      '  beta,',
      "} from './letters.js';",
      'export {',
      '  alpha,',
      '};',
      '',
    ].join("\n");
    writeFileSync(join(tree, "sample.js"), original);
    // Offsets index parse()'s LF-normalized text, so a CRLF file is fixed in
    // the same places and keeps its line endings.
    const crlfOriginal = ['import {', '  gamma', '} from "./letters.js";', ''].join("\r\n");
    const crlfExpected = ['import {', '  gamma,', "} from './letters.js';", ''].join("\r\n");
    writeFileSync(join(tree, "windows.js"), crlfOriginal);
    // Parameter lists of exported functions, function and constructor types
    // and method, call and construct signatures, tuple types and type
    // parameter lists and destructuring patterns take the comma; a type
    // argument list, a setter signature's parameter, a rest element and an
    // array pattern's trailing hole do not.
    const typesOriginal = [
      'export function exported(',
      '  first: string,',
      '  second: number',
      '): void {}',
      'type Callback = (',
      '  value: string,',
      '  done: boolean',
      ') => void;',
      'type Pair = [',
      '  string,',
      '  number',
      '];',
      'function generic<',
      '  First,',
      '  Second',
      '>(first: First, second: Second): void {}',
      'const table: Map<',
      '  string,',
      '  number',
      '> = new Map();',
      'type Factory = new (',
      '  seed: number',
      ') => object;',
      'interface Shape {',
      '  scale(',
      '    factor: number',
      '  ): void;',
      '  (',
      '    input: string',
      '  ): boolean;',
      '  new (',
      '    shape: number',
      '  ): Shape;',
      '  set size(',
      '    value: number',
      '  );',
      '  set/* a comment */weight(',
      '    value: number',
      '  );',
      '}',
      'type Box = {',
      '  set label(',
      '    value: string',
      '  );',
      '};',
      'const {',
      '  alpha,',
      '  gamma: delta',
      '} = source;',
      'const [',
      '  one,',
      '  ...others',
      '] = list;',
      'const [',
      '  head,',
      '  ,',
      '] = list;',
      'const [',
      '  first,',
      '  second',
      '] = pair;',
      'function render({',
      '  title,',
      '  body',
      '}: Props) {}',
      '',
    ].join("\n");
    const typesExpected = typesOriginal
      .replace("  second: number\n", "  second: number,\n")
      .replace("  done: boolean\n", "  done: boolean,\n")
      .replace("  number\n];", "  number,\n];")
      .replace("  Second\n>", "  Second,\n>")
      .replace("  seed: number\n", "  seed: number,\n")
      .replace("    factor: number\n", "    factor: number,\n")
      .replace("    input: string\n", "    input: string,\n")
      .replace("    shape: number\n", "    shape: number,\n")
      .replace("  gamma: delta\n", "  gamma: delta,\n")
      .replace("  second\n]", "  second,\n]")
      .replace("  body\n}", "  body,\n}");
    writeFileSync(join(tree, "types.ts"), typesOriginal);
    // A line over 80 columns is broken the way Biome breaks it; the expected
    // text is Biome's own output for this sample.
    const layoutOriginal = [
      "const parked = backlog.entries.find((entry) => entry.ticket.familyKey !== 'nightly-sweep:queued');",
      "const kept = parcels.filter((candidate) => candidate.routeKey === 'harbor' && candidate.version === '2.4.0');",
      "ledger.withIndex('by_garden_and_orchard_and_season', (q) => q.eq('gardenId', gardenId).eq('orchardId', orchardId));",
      "expect(chooseLanternMode({ lanternCount: 2, windowFacing: false }).decision).toBe('dim');",
      "const copy = { body: 'This sentence is long enough that it runs well past the eighty column limit.' };",
      "const urls = { mirrorUrls: ['https://lanterns.example/shelves/other?shelf=Quillmoor&page=2'] };",
      "const rows = archive.query('voyageLogs').withIndex('by_harbor', (q) => q.eq('harborId', id)).collect();",
      "const ok = ready && (survey.status === 'complete' || survey.sections.length > 0 || survey.pending);",
      "const hidden = cards.filter((card) => card.badge.present && !(card.badge.hasGoldTrim || card.badge.hasRibbon));",
      "const links = archive",
      "  .query('voyages')",
      "  .withIndex('by_chart', (q) =>",
      "    q.eq('chartId', fields.chartId).eq('chartRevision', fields.chartRevision).eq('chartOwner', owner),",
      "  );",
      "const borders = optional.flatMap(([border, applies]) => (applies ? [border] : []));",
      "function normalizeKeyForShelf<",
      "  ShelfName extends 'lanternLogs' | 'tideCharts' | 'pages' | 'letters' | 'beacons' | 'maps',",
      ">(id: string) {}",
      "export async function getHarborClient(): Promise<AuthenticatedHarborClient | null> {}",
      "console.warn(\"half (\", firstArgumentValueHere, secondArgumentValueHere, thirdArgumentValue);",
      "let phase: 'idle' | 'loading' | 'succeeded' | 'failed' | 'cancelled' | 'retrying' | 'paused';",
      "const render = (",
      "  { alpha: renamedAlpha, beta, gamma: renamedGamma, ...others }: { alpha: string; beta: string; gamma: string },",
      "  extra: number,",
      ") => beta;",
      "",
    ].join("\n");
    const layoutExpected = [
      "const parked = backlog.entries.find(",
      "  (entry) => entry.ticket.familyKey !== 'nightly-sweep:queued',",
      ");",
      "const kept = parcels.filter(",
      "  (candidate) =>",
      "    candidate.routeKey === 'harbor' && candidate.version === '2.4.0',",
      ");",
      "ledger.withIndex('by_garden_and_orchard_and_season', (q) =>",
      "  q.eq('gardenId', gardenId).eq('orchardId', orchardId),",
      ");",
      "expect(",
      "  chooseLanternMode({ lanternCount: 2, windowFacing: false }).decision,",
      ").toBe('dim');",
      "const copy = {",
      "  body: 'This sentence is long enough that it runs well past the eighty column limit.',",
      "};",
      "const urls = {",
      "  mirrorUrls: ['https://lanterns.example/shelves/other?shelf=Quillmoor&page=2'],",
      "};",
      "const rows = archive",
      "  .query('voyageLogs')",
      "  .withIndex('by_harbor', (q) => q.eq('harborId', id))",
      "  .collect();",
      "const ok =",
      "  ready &&",
      "  (survey.status === 'complete' ||",
      "    survey.sections.length > 0 ||",
      "    survey.pending);",
      "const hidden = cards.filter(",
      "  (card) =>",
      "    card.badge.present && !(card.badge.hasGoldTrim || card.badge.hasRibbon),",
      ");",
      "const links = archive",
      "  .query('voyages')",
      "  .withIndex('by_chart', (q) =>",
      "    q",
      "      .eq('chartId', fields.chartId)",
      "      .eq('chartRevision', fields.chartRevision)",
      "      .eq('chartOwner', owner),",
      "  );",
      "const borders = optional.flatMap(([border, applies]) =>",
      "  applies ? [border] : [],",
      ");",
      "function normalizeKeyForShelf<",
      "  ShelfName extends",
      "    | 'lanternLogs'",
      "    | 'tideCharts'",
      "    | 'pages'",
      "    | 'letters'",
      "    | 'beacons'",
      "    | 'maps',",
      ">(id: string) {}",
      "export async function getHarborClient(): Promise<AuthenticatedHarborClient | null> {}",
      "console.warn(",
      "  'half (',",
      "  firstArgumentValueHere,",
      "  secondArgumentValueHere,",
      "  thirdArgumentValue,",
      ");",
      "let phase:",
      "  | 'idle'",
      "  | 'loading'",
      "  | 'succeeded'",
      "  | 'failed'",
      "  | 'cancelled'",
      "  | 'retrying'",
      "  | 'paused';",
      "const render = (",
      "  {",
      "    alpha: renamedAlpha,",
      "    beta,",
      "    gamma: renamedGamma,",
      "    ...others",
      "  }: { alpha: string; beta: string; gamma: string },",
      "  extra: number,",
      ") => beta;",
      "",
    ].join("\n");
    writeFileSync(join(tree, "layout.ts"), layoutOriginal);
    // Overload signatures, a `this` parameter, `declare module` names and
    // import and re-export `with` clauses, one with a line break between its
    // key and value, as Biome formats them.
    const signaturesOriginal = [
      "import lanterns from \"./lanterns.json\" with {",
      "  type:",
      "    \"json\"",
      "};",
      "import tideChartForTheNorthernHarbour from \"../../fixtures/tides/northern-harbour.json\" with {",
      "  type: \"json\"",
      "};",
      "declare module \"*.svg\" {",
      "  const url: string;",
      "  export default url;",
      "}",
      "declare module \"*.css\";",
      "export { lanternIndex } from \"./lanterns.json\" with {",
      "  type: \"json\"",
      "};",
      "export { default as tideTable } from \"../../fixtures/tides/northern-harbour-table.json\" with {",
      "  type: \"json\"",
      "};",
      "function shelve(",
      "  label: string,",
      "  kind: \"jar\",",
      "  count: number",
      "): Record<\"jar\", number>;",
      "export function shelve(",
      "  label: string,",
      "  kind: \"crate\",",
      "  count: number",
      "): Record<\"crate\", number>;",
      "export function shelve(label: string, kind: string, count: number) {",
      "  return { [kind]: count };",
      "}",
      "BellTowerElement.prototype.ringAllTheBells = function ringAllTheBells(",
      "  this: BellTowerElement",
      ") {",
      "  return this.chime;",
      "};",
      "",
    ].join("\n");
    const signaturesExpected = [
      "import lanterns from './lanterns.json' with { type: 'json' };",
      "import tideChartForTheNorthernHarbour from '../../fixtures/tides/northern-harbour.json' with {",
      "  type: 'json',",
      "};",
      "declare module '*.svg' {",
      "  const url: string;",
      "  export default url;",
      "}",
      "declare module '*.css';",
      "export { lanternIndex } from './lanterns.json' with { type: 'json' };",
      "export { default as tideTable } from '../../fixtures/tides/northern-harbour-table.json' with {",
      "  type: 'json',",
      "};",
      "function shelve(",
      "  label: string,",
      "  kind: 'jar',",
      "  count: number,",
      "): Record<'jar', number>;",
      "export function shelve(",
      "  label: string,",
      "  kind: 'crate',",
      "  count: number,",
      "): Record<'crate', number>;",
      "export function shelve(label: string, kind: string, count: number) {",
      "  return { [kind]: count };",
      "}",
      "BellTowerElement.prototype.ringAllTheBells = function ringAllTheBells(",
      "  this: BellTowerElement,",
      ") {",
      "  return this.chime;",
      "};",
      "",
    ].join("\n");
    writeFileSync(join(tree, "signatures.ts"), signaturesOriginal);

    const readOnly = Bun.spawnSync(
      [RUNNER, example, "--experimental-ast", "--compat-function", "--copy", `${tree}=/src`],
      { stdout: "pipe", stderr: "pipe" },
    );
    const report = normalizeLineEndings(readOnly.stdout.toString());
    if (readOnly.exitCode !== 0)
      throw new Error(`expression-style under --copy should exit 0, got ${readOnly.exitCode}: ${readOnly.stderr.toString()}`);
    for (const line of [
      "/src/sample.js:1:22  a string literal should use single quotes",
      "/src/sample.js:4:3  a string literal should use single quotes",
      "/src/sample.js:5:3  a multi-line list should end with a trailing comma",
      "/src/sample.js:9:3  a multi-line list should end with a trailing comma",
      "/src/sample.js:15:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/sample.js:15:8  a string literal should use single quotes",
      "/src/sample.js:19:3  a multi-line list should end with a trailing comma",
      "/src/sample.js:20:8  a string literal should use single quotes",
      "/src/sample.js:22:3  a multi-line list should end with a trailing comma",
      "/src/windows.js:2:3  a multi-line list should end with a trailing comma",
      "/src/windows.js:3:8  a string literal should use single quotes",
      "/src/types.ts:3:3  a multi-line list should end with a trailing comma",
      "/src/types.ts:7:3  a multi-line list should end with a trailing comma",
      "/src/types.ts:11:3  a multi-line list should end with a trailing comma",
      "/src/types.ts:15:3  a multi-line list should end with a trailing comma",
      "/src/types.ts:22:3  a multi-line list should end with a trailing comma",
      "/src/types.ts:26:5  a multi-line list should end with a trailing comma",
      "/src/types.ts:29:5  a multi-line list should end with a trailing comma",
      "/src/types.ts:32:5  a multi-line list should end with a trailing comma",
      "/src/types.ts:48:10  a multi-line list should end with a trailing comma",
      "/src/types.ts:60:3  a multi-line list should end with a trailing comma",
      "/src/types.ts:64:3  a multi-line list should end with a trailing comma",
      "/src/layout.ts:1:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:2:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:3:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:4:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:5:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:6:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:7:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:8:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:9:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:13:5  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:15:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:17:3  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:20:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:20:14  a string literal should use single quotes",
      "/src/layout.ts:21:1  a line over 80 columns should be broken the way Biome breaks it",
      "/src/layout.ts:23:3  a line over 80 columns should be broken the way Biome breaks it",
      "/src/signatures.ts:1:22  a string literal should use single quotes",
      "/src/signatures.ts:2:3  a `with` clause that fits in 80 columns should be on one line",
      "/src/signatures.ts:3:5  a string literal should use single quotes",
      "/src/signatures.ts:5:44  a string literal should use single quotes",
      "/src/signatures.ts:6:3  a multi-line list should end with a trailing comma",
      "/src/signatures.ts:6:9  a string literal should use single quotes",
      "/src/signatures.ts:8:16  a string literal should use single quotes",
      "/src/signatures.ts:12:16  a string literal should use single quotes",
      "/src/signatures.ts:13:30  a string literal should use single quotes",
      "/src/signatures.ts:14:3  a `with` clause that fits in 80 columns should be on one line",
      "/src/signatures.ts:14:9  a string literal should use single quotes",
      "/src/signatures.ts:16:38  a string literal should use single quotes",
      "/src/signatures.ts:17:3  a multi-line list should end with a trailing comma",
      "/src/signatures.ts:17:9  a string literal should use single quotes",
      "/src/signatures.ts:21:9  a string literal should use single quotes",
      "/src/signatures.ts:22:3  a multi-line list should end with a trailing comma",
      "/src/signatures.ts:23:11  a string literal should use single quotes",
      "/src/signatures.ts:26:9  a string literal should use single quotes",
      "/src/signatures.ts:27:3  a multi-line list should end with a trailing comma",
      "/src/signatures.ts:28:11  a string literal should use single quotes",
      "/src/signatures.ts:33:3  a multi-line list should end with a trailing comma",
      "59 finding(s) in 5 file(s), 5 rewritten",
    ]) {
      if (!report.includes(line))
        throw new Error(`expression-style should report "${line}", got:\n${report}`);
    }
    if (report.includes("FAILURE"))
      throw new Error(`expression-style under --copy should parse every file, got:\n${report}`);
    if (readFileSync(join(tree, "sample.js"), "utf-8") !== original)
      throw new Error("expression-style under --copy changed the host file");
    if (readFileSync(join(tree, "windows.js"), "utf-8") !== crlfOriginal)
      throw new Error("expression-style under --copy changed the host CRLF file");

    const readWrite = Bun.spawnSync(
      [RUNNER, example, "--experimental-ast", "--compat-function", "--copy-rw", `${tree}=/src`],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (readWrite.exitCode !== 0)
      throw new Error(`expression-style under --copy-rw should exit 0, got ${readWrite.exitCode}: ${readWrite.stderr.toString()}`);
    const fixed = normalizeLineEndings(readFileSync(join(tree, "sample.js"), "utf-8"));
    if (fixed !== expected)
      throw new Error(`expression-style under --copy-rw should write the fixed file, got:\n${fixed}`);
    const typesFixed = normalizeLineEndings(readFileSync(join(tree, "types.ts"), "utf-8"));
    const layoutFixed = normalizeLineEndings(readFileSync(join(tree, "layout.ts"), "utf-8"));
    if (layoutFixed !== layoutExpected)
      throw new Error(`expression-style under --copy-rw should lay out long lines as Biome does, got:\n${layoutFixed}`);
    const signaturesFixed = normalizeLineEndings(readFileSync(join(tree, "signatures.ts"), "utf-8"));
    if (signaturesFixed !== signaturesExpected)
      throw new Error(`expression-style under --copy-rw should format signatures and with clauses as Biome does, got:\n${signaturesFixed}`);
    if (typesFixed !== typesExpected)
      throw new Error(`expression-style under --copy-rw should fix the TypeScript lists, got:\n${typesFixed}`);
    const crlfFixed = readFileSync(join(tree, "windows.js"), "utf-8");
    if (crlfFixed !== crlfExpected)
      throw new Error(`expression-style under --copy-rw should fix the CRLF file and keep CRLF, got:\n${JSON.stringify(crlfFixed)}`);

    const again = Bun.spawnSync(
      [RUNNER, example, "--experimental-ast", "--compat-function", "--copy", `${tree}=/src`],
      { stdout: "pipe", stderr: "pipe" },
    );
    const againReport = normalizeLineEndings(again.stdout.toString());
    if (again.exitCode !== 0)
      throw new Error(`expression-style rerun should exit 0, got ${again.exitCode}: ${again.stderr.toString()}`);
    if (againReport.includes("FAILURE") || !againReport.includes("0 finding(s) in 5 file(s), 0 rewritten"))
      throw new Error(`expression-style should find nothing in a file it fixed, got:\n${againReport}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --copy-rw keeps nothing from a run that failed...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = join(tmp, "tree");
    mkdirSync(tree, { recursive: true });
    writeFileSync(join(tree, "kept.txt"), "before");
    const entry = join(tmp, "main.js");
    writeFileSync(entry, [
      'import fs from "fs";',
      'fs.writeFileSync("/src/kept.txt", "after");',
      'fs.writeFileSync("/src/added.txt", "new");',
      'throw new Error("halfway");',
    ].join("\n"));

    const proc = Bun.spawnSync(
      [RUNNER, entry, "--copy-rw", `${tree}=/src`, "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode === 0)
      throw new Error("Sandbox mode --copy-rw test expected the guest run to fail");
    if (readFileSync(join(tree, "kept.txt"), "utf-8") !== "before")
      throw new Error("Sandbox mode --copy-rw should keep nothing from a failed run");
    if (existsSync(join(tree, "added.txt")))
      throw new Error("Sandbox mode --copy-rw should create nothing after a failed run");
    if (!proc.stderr.toString().includes("write-back: skipped, the run did not succeed."))
      throw new Error(`Sandbox mode --copy-rw should say why it kept nothing, got: ${proc.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --copy-rw refuses a symlink at its temporary name...", async () => {
  const tmp = makeNativeTmp();
  try {
    if (process.platform !== "win32") {
      // A file copy does not scan its directory, so a link planted beside the
      // copied file reaches write-back. The temporary must not follow it.
      const tree = join(tmp, "tree");
      mkdirSync(tree, { recursive: true });
      const target = join(tree, "kept.txt");
      writeFileSync(target, "before");
      writeFileSync(join(tmp, "outside.txt"), "outside-secret");
      symlinkSync("../outside.txt", `${target}.goccia-write-back`);
      const entry = join(tmp, "main.js");
      writeFileSync(entry, [
        'import fs from "fs";',
        'fs.writeFileSync("/kept.txt", "after");',
      ].join("\n"));

      const proc = Bun.spawnSync(
        [RUNNER, entry, "--copy-rw", target, "--source-type=module"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const stderr = normalizeLineEndings(proc.stderr.toString());
      // A write-back that could not be carried out fails the invocation.
      if (proc.exitCode !== 1)
        throw new Error(`Sandbox mode --copy-rw should exit 1, got ${proc.exitCode}: ${stderr}`);
      if (readFileSync(join(tmp, "outside.txt"), "utf-8") !== "outside-secret")
        throw new Error("SECURITY: Sandbox mode --copy-rw wrote through a symlink at its temporary name");
      if (readFileSync(target, "utf-8") !== "before")
        throw new Error("Sandbox mode --copy-rw should leave the target unchanged when it cannot write safely");
      if (!stderr.includes(`${target}.goccia-write-back is a symlink`))
        throw new Error(`Sandbox mode --copy-rw should report the refused temporary, got: ${stderr}`);
      if (!stderr.includes("write-back: 0 file(s) written, 1 skipped"))
        throw new Error(`Sandbox mode --copy-rw should count the refused file as skipped, got: ${stderr}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --copy-rw replaces a leftover temporary...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = join(tmp, "tree");
    mkdirSync(tree, { recursive: true });
    writeFileSync(join(tree, "kept.txt"), "before");
    writeFileSync(join(tree, "kept.txt.goccia-write-back"), "left by an interrupted run");
    const entry = join(tmp, "main.js");
    writeFileSync(entry, [
      'import fs from "fs";',
      'fs.writeFileSync("/kept.txt", "after");',
    ].join("\n"));

    const proc = Bun.spawnSync(
      [RUNNER, entry, "--copy-rw", `${join(tree, "kept.txt")}=/kept.txt`, "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode --copy-rw should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (readFileSync(join(tree, "kept.txt"), "utf-8") !== "after")
      throw new Error("Sandbox mode --copy-rw should write past a leftover temporary");
    if (existsSync(join(tree, "kept.txt.goccia-write-back")))
      throw new Error("Sandbox mode --copy-rw should not leave its temporary behind");
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: runtime modules and a nested child's diff stay isolated...", async () => {
  const tmp = makeNativeTmp();
  try {
    const diff = join(tmp, "diff.json");
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'import { $, runScript } from "goccia";',
          'await fs.promises.writeFile("/byte.txt", "bytecode");',
          'console.log((await $`cat /byte.txt`.text()).trim());',
          'const child = runScript("/byte-child.js", { sandbox: true, copy: ["/byte-child.js"], diff: true });',
          'console.log(child.stdout.trim());',
          'console.log(child.diff.includes(\'"path": "/byte-child.txt"\'));',
          'console.log(fs.existsSync("/byte-child.txt"));',
        ].join("\n"),
      },
      {
        path: "/byte-child.js",
        text: [
          'import fs from "fs";',
          'fs.writeFileSync("/byte-child.txt", "child-bytecode");',
          'console.log("byte-child");',
        ].join("\n"),
      },
    ]);

    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module", `--diff-file=${diff}`],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString());
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode runtime-module run should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (!containsLine(stdout, "bytecode"))
      throw new Error(`Sandbox mode runtime-module stdout should include bytecode, got: ${stdout}`);
    if (!containsLine(stdout, "byte-child"))
      throw new Error(`Sandbox mode nested stdout should include byte-child, got: ${stdout}`);
    if (!containsLine(stdout, "true") || !containsLine(stdout, "false"))
      throw new Error(`Sandbox mode nested diff/isolation booleans missing, got: ${stdout}`);
    const changes = JSON.parse(readFileSync(diff, "utf-8")).changes;
    if (!changes.some((c: any) => c.kind === "create" && c.path === "/byte.txt"))
      throw new Error(`Sandbox mode diff should include /byte.txt create, got ${JSON.stringify(changes)}`);
    if (changes.some((c: any) => c.path === "/byte-child.txt"))
      throw new Error(`Sandbox mode parent diff should not include nested child writes, got ${JSON.stringify(changes)}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: nested sandbox execution copies from the parent VFS without leaking writes...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'import { $, runScript } from "goccia";',
          'const child = runScript("/child.js", {',
          '  sandbox: true,',
          '  copy: [',
          '    "/child.js",',
          '    "/parent.txt",',
          '    { from: "/parent.txt", to: "/out/" },',
          '    { path: "/inline.txt", text: "inline-child" },',
          '    { path: "/bin.dat", base64: "BAUG" },',
          '  ],',
          '  diff: true,',
          '});',
          'const noWrite = runScript("/readonly.js", { sandbox: true, copy: ["/readonly.js"], diff: "unified" });',
          // JSON diffs always carry metadata, so a timestamp-only rewrite shows.
          'const metadataOnly = runScript("/metadata.js", { sandbox: true, copy: ["/metadata.js", "/metadata.txt"], diff: true });',
          'console.log(child.stdout.trim());',
          'console.log(child.diff.includes(\'"path": "/child-only.txt"\'));',
          'console.log(noWrite.diff === "");',
          'console.log(JSON.parse(metadataOnly.diff).changes.length === 0);',
          'console.log(JSON.parse(metadataOnly.diff).metadataChanges.some((change) => change.path === "/metadata.txt" && "ctimeMs" in change.changes && "mtimeMs" in change.changes));',
          'console.log(fs.existsSync("/child-only.txt"));',
          'console.log(fs.readFileSync("/parent.txt", "utf8"));',
          'const shellChild = await $`goccia --sandbox --copy /child.js --copy /parent.txt --copy /parent.txt=/shell-out/ --diff /child.js`.text();',
          'console.log(shellChild.includes("parent-text"));',
          'console.log(shellChild.includes("shell-out:parent-text"));',
          'console.log(shellChild.includes(\'"path": "/child-only.txt"\'));',
          'console.log(shellChild.includes(\'"metadataChanges"\'));',
          'console.log(fs.existsSync("/child-only.txt"));',
        ].join("\n"),
      },
      {
        path: "/child.js",
        text: [
          'import fs from "fs";',
          'console.log(fs.readFileSync("/parent.txt", "utf8"));',
          'if (fs.existsSync("/inline.txt")) console.log(fs.readFileSync("/inline.txt", "utf8"));',
          'if (fs.existsSync("/bin.dat")) console.log(fs.readFileSync("/bin.dat").length);',
          'if (fs.existsSync("/out/parent.txt")) console.log("out:" + fs.readFileSync("/out/parent.txt", "utf8"));',
          'if (fs.existsSync("/shell-out/parent.txt")) console.log("shell-out:" + fs.readFileSync("/shell-out/parent.txt", "utf8"));',
          'fs.writeFileSync("/parent.txt", "child-mutated");',
          'fs.writeFileSync("/child-only.txt", "secret");',
        ].join("\n"),
      },
      { path: "/readonly.js", text: "1;" },
      {
        path: "/metadata.js",
        text: [
          'import fs from "fs";',
          'for (const i of Array.from({ length: 10000 }, (_, index) => index)) { Math.sqrt(i); }',
          'const text = fs.readFileSync("/metadata.txt", "utf8");',
          'fs.writeFileSync("/metadata.txt", text);',
        ].join("\n"),
      },
      { path: "/metadata.txt", text: "metadata" },
      { path: "/parent.txt", text: "parent-text" },
    ]);

    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString());
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode nested sandbox should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    for (const expected of [
      "parent-text",
      "inline-child",
      "out:parent-text",
      "3",
      "true",
      "false",
    ]) {
      if (!containsLine(stdout, expected))
        throw new Error(`Sandbox mode nested sandbox stdout should include line ${JSON.stringify(expected)}, got: ${stdout}`);
    }
    if (!stdout.includes("parent-text\ninline-child\n3\nout:parent-text"))
      throw new Error(`runScript child stdout should include inline copied files, got: ${stdout}`);
    const falseCount = stdout.split("\n").filter((line) => line === "false").length;
    if (falseCount !== 2)
      throw new Error(`child writes should stay out of parent VFS twice, got ${falseCount} false lines in: ${stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a diff keeps paths that differ only in case, in byte order...", async () => {
  const tmp = makeNativeTmp();
  try {
    // The case twins are inline copies into a child sandbox, so the host's
    // file system never has to hold two names that differ only in case.
    const twins = [
      'import fs from "fs";',
      'fs.writeFileSync("/changed.txt", "new!");',
      'fs.rmSync("/removed.txt");',
      'fs.writeFileSync("/New.txt", "N");',
      'fs.writeFileSync("/new.txt", "nn");',
    ].join("\n");
    // Byte order puts upper case before lower case and "-" before "." before
    // "_"; a locale's collation or a case fold orders these otherwise.
    const names = ["/windmill.png", "/a_b.txt", "/b.txt", "/Z.txt", "/windmill-sheet.png", "/a.txt", "/B.txt", "/a-b.txt"];
    const order = ['import fs from "fs";', ...names.map((name) => `fs.writeFileSync(${JSON.stringify(name)}, "x");`)].join("\n");
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          `const twinsSource = ${JSON.stringify(twins)};`,
          `const orderSource = ${JSON.stringify(order)};`,
          "const copies = [",
          '  { path: "/twins.js", text: twinsSource },',
          '  { path: "/Changed.txt", text: "same" },',
          '  { path: "/changed.txt", text: "old" },',
          '  { path: "/Removed.txt", text: "keep" },',
          '  { path: "/removed.txt", text: "gone" },',
          "];",
          'const run = (entry, copy, diff) => runScript(entry, { sandbox: true, copy, diff }).diff;',
          'const jsonChanges = (diff) => JSON.parse(diff).changes.map((change) => change.kind + " " + change.path);',
          'const unifiedPaths = (diff) => diff.split(/\\r?\\n/).filter((line) => line.startsWith("--- ")).map((line) => line.slice(4));',
          'console.log(JSON.stringify(jsonChanges(run("/twins.js", copies, "json"))));',
          'console.log(JSON.stringify(unifiedPaths(run("/twins.js", copies, "unified"))));',
          'const orderCopies = [{ path: "/order.js", text: orderSource }];',
          'console.log(JSON.stringify(jsonChanges(run("/order.js", orderCopies, "json"))));',
          'console.log(JSON.stringify(unifiedPaths(run("/order.js", orderCopies, "unified"))));',
        ].join("\n"),
      },
    ]);

    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode case-twin diff should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const sorted = ["/B.txt", "/Z.txt", "/a-b.txt", "/a.txt", "/a_b.txt", "/b.txt", "/windmill-sheet.png", "/windmill.png"];
    const expected = [
      JSON.stringify(["create /New.txt", "modify /changed.txt", "create /new.txt", "delete /removed.txt"]),
      JSON.stringify(["/New.txt", "/changed.txt", "/new.txt", "/removed.txt"]),
      JSON.stringify(sorted.map((name) => `create ${name}`)),
      JSON.stringify(sorted),
    ];
    const lines = normalizeLineEndings(proc.stdout.toString()).trim().split("\n");
    if (JSON.stringify(lines) !== JSON.stringify(expected))
      throw new Error(`The diffs should list every case twin once, in byte order, got:\n${lines.join("\n")}\nexpected:\n${expected.join("\n")}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: sandbox section paths are relative to the config file...", async () => {
  const tmp = makeNativeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(join(project, "data"), { recursive: true });
    mkdirSync(join(project, "existing-dir"), { recursive: true });
    writeFileSync(join(project, "data", "data.txt"), "from-host");
    writeFileSync(join(project, "existing-dir", ".keep"), "");
    writeFileSync(join(project, "target-file.txt"), "from-file-target");
    writeFileSync(join(project, "existing-dir-file.txt"), "from-existing-dir");
    writeFileSync(join(project, "bin.dat"), Buffer.from([1, 2, 3]));
    writeFileSync(join(project, "main.js"), [
      'import fs from "fs";',
      'console.log(fs.readFileSync("/data.txt", "utf8"));',
      'console.log(fs.readFileSync("/target-dir/target-file.txt", "utf8"));',
      'console.log(fs.readFileSync("/existing-dir/existing-dir-file.txt", "utf8"));',
      'console.log(fs.readFileSync("/bin.dat").length);',
      'fs.writeFileSync("/made.txt", "made");',
    ].join("\n"));
    writeFileSync(join(project, "goccia.json"), JSON.stringify({
      sandbox: {
        copy: [
          // A directory's contents merged into the root.
          "./data=/",
          // A file into a directory named by a trailing slash.
          "./target-file.txt=/target-dir/",
          // A directory at its default /<basename>, then a file into it.
          "./existing-dir",
          "./existing-dir-file.txt=/existing-dir",
          "bin.dat",
        ],
        "diff-file": "changes.json",
      },
    }));

    // The working directory is elsewhere: every path above resolves against
    // the config file.
    const proc = Bun.spawnSync(
      [resolve(RUNNER), join(project, "main.js"), "-P", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe", cwd: tmp },
    );
    const stdout = normalizeLineEndings(proc.stdout.toString());
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode config section should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    for (const [expected, what] of [
      ["from-host", "a directory merged into the root"],
      ["from-file-target", "a file copied under a trailing-slash target"],
      ["from-existing-dir", "a file copied into an existing directory"],
      ["3", "a copied binary file's length"],
    ]) {
      if (!containsLine(stdout, expected))
        throw new Error(`Sandbox mode config section stdout should include ${what} (${expected}), got: ${stdout}`);
    }
    const diffPath = join(project, "changes.json");
    if (!existsSync(diffPath))
      throw new Error(`Sandbox mode config diff-file should be written next to the config, got stdout: ${stdout}`);
    const diff = JSON.parse(readFileSync(diffPath, "utf-8"));
    if (!diff.changes.some((c: any) => c.kind === "create" && c.path === "/made.txt"))
      throw new Error(`Sandbox mode config diff should include /made.txt, got: ${JSON.stringify(diff)}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --audit-log reports root escapes without changing clamped access...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import fs from "fs";',
          'console.log(fs.readFileSync("../../secret.txt", "utf8"));',
        ].join("\n"),
      },
      { path: "/secret.txt", text: "inside-jail" },
    ]);

    const audit = join(tmp, "sandbox-audit.jsonl");
    const proc = Bun.spawnSync(
      [
        RUNNER,
        "--copy",
        `${tree}=/`,
        "--entry=/main.js",
        "--source-type=module",
        `--audit-log=${audit}`,
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox audit exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (!containsLine(proc.stdout.toString(), "inside-jail"))
      throw new Error(`Sandbox audit changed clamped access: ${proc.stdout.toString()}`);
    const { events } = readCapabilityEvents(audit);
    if (events.length !== 1 ||
        events[0].kind !== "sandbox.fs.path" ||
        events[0].decision !== "deny" ||
        events[0].subject !== "../../secret.txt" ||
        events[0].source?.file !== "/main.js" ||
        events[0].source?.line !== 2)
      throw new Error(`Sandbox audit mismatch: ${JSON.stringify(events)}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a copied directory rejects a nested host symlink (no leak)...", async () => {
  const tmp = makeNativeTmp();
  try {
    if (process.platform !== "win32") {
      const seedDir = join(tmp, "seedDir");
      mkdirSync(seedDir, { recursive: true });
      writeFileSync(join(tmp, "outside.txt"), "outside-secret");
      symlinkSync("../outside.txt", join(seedDir, "leak.txt"));
      const mainJs = join(tmp, "main.js");
      writeFileSync(mainJs, [
        'import fs from "fs";',
        'console.log(fs.readFileSync("/leak.txt", "utf8"));',
      ].join("\n"));

      const proc = Bun.spawnSync(
        [RUNNER, mainJs, "--copy", `${seedDir}=/`, "--source-type=module"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode === 0)
        throw new Error(`Sandbox mode nested symlink copy should fail, exited 0: ${output}`);
      if (!output.includes("is a symlink (not supported)"))
        throw new Error(`Sandbox mode nested symlink copy should report the symlink rejection, got: ${output}`);
      if (output.includes("outside-secret"))
        throw new Error(`Sandbox mode nested symlink copy leaked host contents, got: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --copy rejects a host symlink (no leak)...", async () => {
  const tmp = makeNativeTmp();
  try {
    if (process.platform !== "win32") {
      writeFileSync(join(tmp, "outside.txt"), "outside-secret");
      const link = join(tmp, "link.txt");
      symlinkSync("outside.txt", link);
      const mainJs = join(tmp, "main.js");
      writeFileSync(mainJs, [
        'import fs from "fs";',
        'console.log(fs.readFileSync("/leak.txt", "utf8"));',
      ].join("\n"));

      const proc = Bun.spawnSync(
        [RUNNER, mainJs, "--copy", `${link}=/leak.txt`, "--source-type=module"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode === 0)
        throw new Error(`Sandbox mode direct symlink copy should fail, exited 0: ${output}`);
      if (!output.includes("is a symlink (not supported)"))
        throw new Error(`Sandbox mode direct symlink copy should report the symlink rejection, got: ${output}`);
      if (output.includes("outside-secret"))
        throw new Error(`Sandbox mode direct symlink copy leaked host contents, got: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --copy refuses a FIFO at once, inside a directory or as the input...", async () => {
  const tmp = makeNativeTmp();
  try {
    if (process.platform !== "win32") {
      const seedDir = join(tmp, "seedDir");
      mkdirSync(seedDir, { recursive: true });
      writeFileSync(join(seedDir, "a.txt"), "a");
      const nested = join(seedDir, "pipe");
      const top = join(tmp, "top");
      for (const fifo of [nested, top]) {
        const made = Bun.spawnSync(["mkfifo", fifo], { stdout: "pipe", stderr: "pipe" });
        if (made.exitCode !== 0)
          throw new Error(`mkfifo ${fifo} failed: ${made.stderr.toString()}`);
      }
      const mainJs = join(tmp, "main.js");
      writeFileSync(mainJs, "1;\n");

      // Nothing writes to either FIFO: a copy that opened one to read it
      // would wait until the timeout kills it.
      for (const [spec, fifo] of [[`${seedDir}=/seed`, nested], [`${top}=/top`, top]]) {
        const proc = Bun.spawnSync([RUNNER, mainJs, "--copy", spec], {
          stdout: "pipe", stderr: "pipe", timeout: 10_000,
        });
        const stdout = proc.stdout.toString();
        const stderr = proc.stderr.toString();
        if (proc.exitedDueToTimeout)
          throw new Error(`Sandbox mode --copy ${spec} waited on the FIFO until the timeout: ${stdout}${stderr}`);
        if (proc.exitCode !== 1)
          throw new Error(`Sandbox mode --copy ${spec} should exit 1, got ${proc.exitCode}: ${stdout}${stderr}`);
        if (!stderr.includes(`Copy path is not a regular file (not supported): ${fifo}`))
          throw new Error(`Sandbox mode --copy ${spec} should name the FIFO it refused on stderr, got stderr: ${stderr} stdout: ${stdout}`);
      }
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a FIFO named goccia.json beside a copied entry is refused, not read as its config...", async () => {
  const tmp = makeNativeTmp();
  try {
    if (process.platform !== "win32") {
      const src = join(tmp, "src");
      mkdirSync(src, { recursive: true });
      writeFileSync(join(src, "main.js"), "1;\n");
      const fifo = join(src, "goccia.json");
      const made = Bun.spawnSync(["mkfifo", fifo], { stdout: "pipe", stderr: "pipe" });
      if (made.exitCode !== 0)
        throw new Error(`mkfifo ${fifo} failed: ${made.stderr.toString()}`);

      // Config discovery starts beside the entry: reading the FIFO there
      // would wait until the timeout kills the run.
      const proc = Bun.spawnSync([resolve(RUNNER), join(src, "main.js"), "--copy", src], {
        stdout: "pipe", stderr: "pipe", timeout: 10_000, cwd: tmp,
      });
      const stdout = proc.stdout.toString();
      const stderr = proc.stderr.toString();
      if (proc.exitedDueToTimeout)
        throw new Error(`Sandbox mode with a FIFO goccia.json waited on it until the timeout: ${stdout}${stderr}`);
      if (proc.exitCode !== 1)
        throw new Error(`Sandbox mode with a FIFO goccia.json should exit 1, got ${proc.exitCode}: ${stdout}${stderr}`);
      if (!stderr.includes(`Copy path is not a regular file (not supported): ${fifo}`))
        throw new Error(`Sandbox mode with a FIFO goccia.json should refuse it on stderr, got stderr: ${stderr} stdout: ${stdout}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a sandbox-section directory rejects a nested host symlink (no leak)...", async () => {
  const tmp = makeNativeTmp();
  try {
    if (process.platform !== "win32") {
      const seedDir = join(tmp, "seedDir");
      mkdirSync(seedDir, { recursive: true });
      writeFileSync(join(tmp, "outside.txt"), "outside-secret");
      symlinkSync("../outside.txt", join(seedDir, "leak.txt"));
      const mainJs = join(tmp, "main.js");
      writeFileSync(mainJs, [
        'import fs from "fs";',
        'console.log(fs.readFileSync("/leak.txt", "utf8"));',
      ].join("\n"));
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ sandbox: { copy: ["./seedDir=/"] } }));

      const proc = Bun.spawnSync(
        [RUNNER, mainJs, "-P", "--source-type=module"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode === 0)
        throw new Error(`Sandbox mode sandbox-section symlink should fail, exited 0: ${output}`);
      if (!output.includes("is a symlink (not supported)"))
        throw new Error(`Sandbox mode sandbox-section symlink should report the symlink rejection, got: ${output}`);
      if (output.includes("outside-secret"))
        throw new Error(`Sandbox mode sandbox-section symlink leaked host contents, got: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: trailing slash on a symlinked-directory copy is still rejected (no leak)...", async () => {
  const tmp = makeNativeTmp();
  try {
    if (process.platform !== "win32") {
      const outsideDir = join(tmp, "outsideDir");
      mkdirSync(outsideDir, { recursive: true });
      writeFileSync(join(outsideDir, "secret.txt"), "outside-secret");
      const linkDir = join(tmp, "linkDir");
      symlinkSync("./outsideDir", linkDir);
      const mainJs = join(tmp, "main.js");
      writeFileSync(mainJs, [
        'import fs from "fs";',
        'console.log(fs.readFileSync("/secret.txt", "utf8"));',
      ].join("\n"));

      // A trailing slash must not let POSIX lstat() follow the symlinked leaf.
      const proc = Bun.spawnSync(
        [RUNNER, mainJs, "--copy", `${linkDir}/=/`, "--source-type=module"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode === 0)
        throw new Error(`Sandbox mode trailing-slash symlink copy should fail, exited 0: ${output}`);
      if (!output.includes("is a symlink (not supported)"))
        throw new Error(`Sandbox mode trailing-slash symlink copy should report the symlink rejection, got: ${output}`);
      if (output.includes("outside-secret"))
        throw new Error(`Sandbox mode trailing-slash symlink copy leaked host contents, got: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a Windows directory junction copy is rejected (no leak)...", async () => {
  const tmp = makeNativeTmp();
  try {
    // Windows-only: file symlinks need elevation on CI runners, but a directory
    // junction is a reparse point that needs none, so it exercises the Windows
    // branch of the guard (FileGetAttr + faSymLink) that the win32-skipped tests
    // above cannot.
    if (process.platform === "win32") {
      const outsideDir = join(tmp, "outsideDir");
      mkdirSync(outsideDir, { recursive: true });
      writeFileSync(join(outsideDir, "secret.txt"), "outside-secret");
      const junction = join(tmp, "junction");
      symlinkSync(outsideDir, junction, "junction");
      const mainJs = join(tmp, "main.js");
      writeFileSync(mainJs, [
        'import fs from "fs";',
        'console.log(fs.readFileSync("/secret.txt", "utf8"));',
      ].join("\n"));

      const proc = Bun.spawnSync(
        [RUNNER, mainJs, "--copy", `${junction}=/`, "--source-type=module"],
        { stdout: "pipe", stderr: "pipe" },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode === 0)
        throw new Error(`Sandbox mode junction copy should fail, exited 0: ${output}`);
      if (!output.includes("is a symlink (not supported)"))
        throw new Error(`Sandbox mode junction copy should report the symlink rejection, got: ${output}`);
      if (output.includes("outside-secret"))
        throw new Error(`Sandbox mode junction copy leaked host contents, got: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

// ── GocciaRunner sandbox mode: the CLI surface (ADR 0122) ──────────────
//
// Sandbox mode is part of GocciaRunner: --sandbox, --copy, --copy-rw, or a
// trusted `sandbox` section switches it on. These pin the surface itself —
// where inputs land, which entry runs, what is refused and why, and which
// stream each report goes to.

/** A walk of the sandbox filesystem, printed as one line of sorted paths. */
const SANDBOX_WALK_SCRIPT = [
  'import fs from "fs";',
  "const walk = (dir) => fs.readdirSync(dir).flatMap((name) => {",
  '  const path = (dir === "/" ? "" : dir) + "/" + name;',
  '  return fs.statSync(path).isDirectory() ? [path + "/", ...walk(path)] : [path];',
  "});",
  'console.log(walk("/").sort().join(" "));',
].join("\n");

type SandboxRun = { exitCode: number | null; stdout: string; stderr: string };

const runSandboxCli = (
  args: string[],
  options: { cwd?: string; stdin?: string } = {},
): SandboxRun => {
  const proc = Bun.spawnSync([resolve(RUNNER), ...args], {
    cwd: options.cwd,
    stdin: options.stdin === undefined ? undefined : new TextEncoder().encode(options.stdin),
    stdout: "pipe",
    stderr: "pipe",
  });
  return {
    exitCode: proc.exitCode,
    stdout: normalizeLineEndings(proc.stdout.toString()),
    stderr: normalizeLineEndings(proc.stderr.toString()),
  };
};

const expectSandboxUsageError = (label: string, run: SandboxRun, needle: string): void => {
  if (run.exitCode !== 2 || !run.stderr.includes(`Error: ${needle}`))
    throw new Error(`${label} should exit 2 with ${JSON.stringify(needle)} on stderr, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
};

await section("Runner: host mode provides neither fs nor goccia...", async () => {
  const tmp = makeNativeTmp();
  try {
    for (const specifier of ["fs", "goccia"]) {
      const file = join(tmp, `${specifier}.mjs`);
      writeFileSync(file, `import * as m from "${specifier}";\nconsole.log(typeof m);\n`);
      const run = runSandboxCli([file]);
      const output = run.stdout + run.stderr;
      if (run.exitCode === 0 || !output.includes(`Cannot resolve bare module specifier "${specifier}"`))
        throw new Error(`Host mode should not resolve "${specifier}", got (exit ${run.exitCode}):\n${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --copy lands inputs at /<basename> or the named path...", async () => {
  const tmp = makeNativeTmp();
  try {
    mkdirSync(join(tmp, "dir", "sub"), { recursive: true });
    writeFileSync(join(tmp, "dir", "a.txt"), "a");
    writeFileSync(join(tmp, "dir", "sub", "b.txt"), "b");
    writeFileSync(join(tmp, "file.txt"), "f");
    writeFileSync(join(tmp, "walk.js"), SANDBOX_WALK_SCRIPT);
    for (const [label, copies, expected] of [
      ["default targets", ["--copy", "dir", "--copy", "file.txt"],
        "/dir/ /dir/a.txt /dir/sub/ /dir/sub/b.txt /file.txt /walk.js"],
      ["explicit targets", ["--copy", "dir=/x", "--copy", "file.txt=/y/z.txt"],
        "/walk.js /x/ /x/a.txt /x/sub/ /x/sub/b.txt /y/ /y/z.txt"],
      ["a directory merged into the root", ["--copy", "dir=/"],
        "/a.txt /sub/ /sub/b.txt /walk.js"],
      ["a file into a trailing-slash target", ["--copy", "file.txt=/t/"],
        "/t/ /t/file.txt /walk.js"],
      ["a file into an existing directory", ["--copy", "dir", "--copy", "file.txt=/dir"],
        "/dir/ /dir/a.txt /dir/file.txt /dir/sub/ /dir/sub/b.txt /walk.js"],
      ["--copy-rw targets", ["--copy-rw", "dir"],
        "/dir/ /dir/a.txt /dir/sub/ /dir/sub/b.txt /walk.js"],
    ] as const) {
      const run = runSandboxCli(["walk.js", ...copies, "--source-type=module"], { cwd: tmp });
      if (run.exitCode !== 0 || run.stdout.trim() !== expected)
        throw new Error(`Sandbox mode ${label} should lay out ${JSON.stringify(expected)}, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    }
    // A host path with no name needs an explicit sandbox path.
    expectSandboxUsageError(
      "Sandbox mode --copy of a filesystem root",
      runSandboxCli(["walk.js", "--copy", "/"], { cwd: tmp }),
      "--copy /: the host path has no name to use as its sandbox path; give one with /=<sandbox>",
    );
    const missing = runSandboxCli(["walk.js", "--copy", "nope"], { cwd: tmp });
    if (missing.exitCode === 0 || !(missing.stdout + missing.stderr).includes("--copy nope: copy path does not exist"))
      throw new Error(`Sandbox mode should refuse a missing --copy path, got (exit ${missing.exitCode}):\n${missing.stdout}${missing.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --sandbox copies only the entry...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "walk.js"), SANDBOX_WALK_SCRIPT);
    writeFileSync(join(tmp, "beside.txt"), "not copied");
    const run = runSandboxCli([join(tmp, "walk.js"), "--sandbox", "--source-type=module"]);
    if (run.exitCode !== 0 || run.stdout.trim() !== "/walk.js")
      throw new Error(`Sandbox mode with --sandbox should hold only /walk.js, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    // A clean stdout: no timing banner in sandbox mode.
    if (run.stdout.includes("Running script") || run.stdout.includes("Lex:"))
      throw new Error(`Sandbox mode should print no timing banner, got:\n${run.stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: an entry inside a copied input runs from there...", async () => {
  const tmp = makeNativeTmp();
  try {
    mkdirSync(join(tmp, "src"), { recursive: true });
    writeFileSync(join(tmp, "src", "main.js"), SANDBOX_WALK_SCRIPT);
    writeFileSync(join(tmp, "walk.js"), SANDBOX_WALK_SCRIPT);

    // Not copied again: the entry is /src/main.js, and / holds only /src.
    const inside = runSandboxCli(["src/main.js", "--copy", "src", "--source-type=module"], { cwd: tmp });
    if (inside.exitCode !== 0 || inside.stdout !== "/src/ /src/main.js\n")
      throw new Error(`Sandbox mode should run an entry from the input that holds it, got (exit ${inside.exitCode}):\n${inside.stdout}${inside.stderr}`);

    // Mapped through an explicit target too.
    const mapped = runSandboxCli(["src/main.js", "--copy", "src=/app", "--source-type=module"], { cwd: tmp });
    if (mapped.exitCode !== 0 || mapped.stdout !== "/app/ /app/main.js\n")
      throw new Error(`Sandbox mode should map an entry through its input's target, got (exit ${mapped.exitCode}):\n${mapped.stdout}${mapped.stderr}`);

    // An entry outside every input lands at /<basename>; if an input
    // already fills that path, it is a usage error that suggests --entry.
    writeFileSync(join(tmp, "src", "walk.js"), "console.log('the input copy');");
    const collision = runSandboxCli(["walk.js", "--copy", "src=/", "--source-type=module"], { cwd: tmp });
    expectSandboxUsageError(
      "Sandbox mode entry collision",
      collision,
      "the entry walk.js would be copied to /walk.js, which a copied input already fills; name the entry with --entry=/walk.js",
    );
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --entry names a copied file and needs no stdin...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, { "/main.js": 'console.log("from-entry");' });
    // Closed stdin (Bun's null device), piped stdin, and no stdin option at
    // all: --entry is the program, so stdin is never read.
    const closed = runSandboxCli(["--copy", `${tree}=/`, "--entry=/main.js"]);
    if (closed.exitCode !== 0 || closed.stdout.trim() !== "from-entry")
      throw new Error(`Sandbox mode --entry with closed stdin should run the entry, got (exit ${closed.exitCode}):\n${closed.stdout}${closed.stderr}`);
    const piped = runSandboxCli(["--copy", `${tree}=/`, "--entry", "/main.js"], { stdin: 'console.log("from-stdin");' });
    if (piped.exitCode !== 0 || piped.stdout.trim() !== "from-entry")
      throw new Error(`Sandbox mode --entry should ignore piped stdin, got (exit ${piped.exitCode}):\n${piped.stdout}${piped.stderr}`);

    writeFileSync(join(tmp, "host.js"), "1;");
    expectSandboxUsageError(
      "Sandbox mode --entry with a positional",
      runSandboxCli(["host.js", "--copy", `${tree}=/`, "--entry=/main.js"], { cwd: tmp }),
      "--entry names the sandbox entry, so a host file cannot be given too; drop host.js or --entry",
    );
    expectSandboxUsageError(
      "--entry without sandbox mode",
      runSandboxCli(["--entry=/main.js"], { cwd: tmp }),
      "--entry only applies in sandbox mode; enable sandbox mode with --sandbox or --copy <host>[=<sandbox>]",
    );
    const missing = runSandboxCli(["--sandbox", "--entry=/absent.js"]);
    if (missing.exitCode !== 1 || !missing.stderr.includes("sandbox entry file not found: /absent.js"))
      throw new Error(`Sandbox mode --entry naming nothing should fail, got (exit ${missing.exitCode}):\n${missing.stdout}${missing.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: rejects inputs and options it cannot run...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    writeFileSync(join(tmp, "other.js"), "2;");
    writeFileSync(join(tmp, "main.gbc"), "not bytecode");
    mkdirSync(join(tmp, "dir"), { recursive: true });
    const cases: [string, string[], string, string?][] = [
      ["stdin as -", ["-", "--sandbox"],
        "sandbox mode does not read stdin; pass a host file, or --entry <sandbox-path> for a copied one", "1;"],
      ["no entry", ["--sandbox"],
        "sandbox mode needs an entry: pass a host file, or --entry <sandbox-path> for a copied one (sandbox mode does not read stdin)"],
      ["no entry with piped stdin", ["--copy", "dir"],
        "sandbox mode needs an entry", "console.log(1);"],
      ["a directory", ["dir", "--sandbox"],
        "sandbox mode runs one entry file, not a directory: dir (copy it with --copy dir and name the entry with --entry)"],
      ["several positionals", ["main.js", "other.js", "--sandbox"], "sandbox mode runs one entry file; got 2 inputs"],
      ["a .gbc entry", ["main.gbc", "--sandbox"], "sandbox mode runs source files, not bytecode: main.gbc"],
    ];
    for (const option of [
      "--output=json", "--multifile", "--coverage", "--coverage-format=lcov", "--coverage-output=c.json",
      "--profile=functions", "--profile-output=p.json", "--profile-format=flamegraph", "--source-map",
      "--host-environment=env.js", "--global=a=1", "--globals=g.json",
    ]) {
      const name = option.split("=")[0];
      cases.push([option, ["main.js", "--sandbox", option], `${name} cannot be used in sandbox mode (enabled by --sandbox)`]);
    }
    for (const [label, args, needle, stdin] of cases)
      expectSandboxUsageError(`Sandbox mode ${label}`, runSandboxCli(args, { cwd: tmp, stdin }), needle);

    // A host-side failure (here a missing input) reports on stderr, keeping
    // stdout for the guest's output and the diff.
    const missing = runSandboxCli(["main.js", "--copy", "nope"], { cwd: tmp });
    if (missing.exitCode !== 1 || missing.stdout !== "" ||
        !missing.stderr.includes("Error: --copy nope: copy path does not exist: "))
      throw new Error(`A missing --copy input should fail on stderr, got (exit ${missing.exitCode}):\n${missing.stdout}${missing.stderr}`);
    const badDiffFile = runSandboxCli(["main.js", "--sandbox", "--diff-file=o.txt"], { cwd: tmp });
    if (badDiffFile.exitCode !== 1 || badDiffFile.stdout !== "" ||
        !badDiffFile.stderr.includes('Error: Cannot tell the diff format from "o.txt"'))
      throw new Error(`An unknown --diff-file extension should fail on stderr, got (exit ${badDiffFile.exitCode}):\n${badDiffFile.stdout}${badDiffFile.stderr}`);

    // --jobs is accepted and does nothing.
    const jobs = runSandboxCli(["main.js", "--sandbox", "--jobs=4", "--print"], { cwd: tmp });
    if (jobs.exitCode !== 0 || jobs.stdout.trim() !== "1")
      throw new Error(`Sandbox mode should accept --jobs, got (exit ${jobs.exitCode}):\n${jobs.stdout}${jobs.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: write-back and the diff file refuse a directory swapped for a link during the run...", async () => {
  if (process.platform === "win32") return;
  // Named on the command line, and by a trusted config's sandbox section.
  for (const fromConfig of [false, true]) {
    const tmp = makeNativeTmp();
    try {
      mkdirSync(join(tmp, "out"));
      mkdirSync(join(tmp, "dd"));
      mkdirSync(join(tmp, "target"));
      writeFileSync(join(tmp, "out", "a.txt"), "orig");
      writeFileSync(join(tmp, "w.js"), [
        'import fs from "fs";',
        'const start = Date.now(); while (Date.now() - start < 1500) {}',
        'fs.writeFileSync("/out/a.txt", "PWNED");',
        'fs.writeFileSync("/out/b.txt", "PWNED2");',
      ].join("\n"));
      if (fromConfig)
        writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ sandbox: { "copy-rw": ["out"], "diff-file": "dd/diff.json" } }));
      const proc = Bun.spawn(
        [resolve(RUNNER), "w.js", "--compat-while-loops", "--source-type=module",
          // A command-line --diff-file is the user's choice and follows
          // links; only the config's is pinned.
          ...(fromConfig ? ["-P"] : ["--copy-rw", "out"])],
        { cwd: tmp, stdout: "pipe", stderr: "pipe" },
      );
      // While the guest runs: the copied directory and the diff file's
      // directory both become links to a directory outside.
      await Bun.sleep(500);
      renameSync(join(tmp, "out"), join(tmp, "out.real"));
      symlinkSync(join(tmp, "target"), join(tmp, "out"));
      if (fromConfig) {
        renameSync(join(tmp, "dd"), join(tmp, "dd.real"));
        symlinkSync(join(tmp, "target"), join(tmp, "dd"));
      }
      const exitCode = await proc.exited;
      const stdout = await new Response(proc.stdout).text();
      const stderr = await new Response(proc.stderr).text();
      const written = readdirSync(join(tmp, "target"));
      if (written.length !== 0)
        throw new Error(`SECURITY (fromConfig=${fromConfig}): write-back or the diff followed a swapped directory into ${written.join(", ")}:\n${stdout}${stderr}`);
      if (readFileSync(join(tmp, "out.real", "a.txt"), "utf-8") !== "orig")
        throw new Error(`(fromConfig=${fromConfig}) the moved-away input must be left alone`);
      if (exitCode !== 1 ||
          !stderr.includes(`write-back: ${join(tmp, "out")} was replaced during the run; nothing written`) ||
          (fromConfig && !stderr.includes(`Error: diff file ${join(tmp, "dd", "diff.json")}: dd is a symbolic link or not a directory`)))
        throw new Error(`(fromConfig=${fromConfig}) a swapped directory should be refused on stderr with exit 1, got (exit ${exitCode}):\n${stdout}${stderr}`);
    } finally {
      clean(tmp);
    }
  }
});

await section("Runner sandbox mode: a config's modules, globals, and host-environment are not applied...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "secret.txt"), "HOST-SECRET");
    writeFileSync(join(tmp, "manifest.json"), JSON.stringify({ leak: { content: "export default 'FROM-MANIFEST';" } }));
    writeFileSync(join(tmp, "globals.json"), JSON.stringify({ injected: 1 }));
    writeFileSync(join(tmp, "goccia.json"), JSON.stringify({
      modules: "./manifest.json",
      globals: ["./globals.json"],
      "host-environment": "./env.js",
    }));
    writeFileSync(join(tmp, "main.js"), [
      'let leaked = "none";',
      'try { leaked = (await import("leak")).default; } catch (e) { leaked = "refused"; }',
      'console.log(leaked, typeof injected);',
    ].join("\n"));
    const run = runSandboxCli(["main.js", "--sandbox", "--source-type=module"], { cwd: tmp });
    if (run.exitCode !== 0 || run.stdout.trim() !== "refused undefined")
      throw new Error(`Sandbox mode must not apply the config's modules or globals, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    for (const key of ["modules", "globals", "host-environment"])
      if (!run.stderr.includes(`Warning: ${join(tmp, "goccia.json")} sets "${key}", which GocciaRunner sandbox mode does not apply; ignoring it`))
        throw new Error(`Sandbox mode should warn that it ignores the config's ${key}, got:\n${run.stderr}`);

    // The entry's sandbox path does not make a host directory the project:
    // /tmp here would otherwise have exempted host reads under /tmp.
    writeFileSync(join(tmp, "goccia.json"), "{}");
    writeFileSync(join(tmp, "lk.js"), 'import s from "/secret.txt" with { type: "text" }; console.log(s);');
    const probe = runSandboxCli(["--copy", `lk.js=${tmp}/lk.js`, `--entry=${tmp}/lk.js`, "--source-type=module"], { cwd: tmp });
    if ((probe.stdout + probe.stderr).includes("HOST-SECRET"))
      throw new Error(`SECURITY: a sandbox entry path granted a host read:\n${probe.stdout}${probe.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: invalid values report on stderr, before any option is parsed...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    for (const args of [
      ["--sandbox", "--max-fs-bytes=abc"],
      ["--sandbox", "--max-fs-nodes=-1"],
      ["--copy=main.js", "--timeout=abc"],
      ["--copy-rw", "main.js", "--allow-net="],
      ["--sandbox", "--max-memory=zz"],
    ]) {
      const run = runSandboxCli(["main.js", ...args], { cwd: tmp });
      if (run.exitCode === 0 || run.stdout !== "" || !run.stderr.includes("Error:"))
        throw new Error(`${args.join(" ")} should fail on stderr only, got (exit ${run.exitCode}):\nstdout: ${run.stdout}\nstderr: ${run.stderr}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a config-enabled sandbox rejects host-mode options with the sandbox error...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ sandbox: {} }));
    for (const option of ["--profile-output=p.json", "--profile-format=flamegraph", "--output=json", "--allow-read"]) {
      const run = runSandboxCli(["main.js", "-P", option], { cwd: tmp });
      const name = option.split("=")[0];
      if (run.exitCode !== 2 || run.stdout !== "" ||
          !run.stderr.includes(`Error: ${name} cannot be used in sandbox mode (enabled by the "sandbox" section of ${join(tmp, "goccia.json")})`))
        throw new Error(`${option} with a config sandbox should give the sandbox-mode error, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: copy targets and entries are absolute, distinct, and inside the sandbox...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    mkdirSync(join(tmp, "b"));
    mkdirSync(join(tmp, "x"));
    writeFileSync(join(tmp, "a.txt"), "a");
    writeFileSync(join(tmp, "b", "a.txt"), "b");
    for (const [args, needle] of [
      [["main.js", "--copy", "a.txt", "--copy", "b/a.txt"], "--copy a.txt and --copy b/a.txt both copy to /a.txt; give one of them an explicit =<sandbox> path"],
      [["main.js", "--copy", "x", "--copy-rw", "x"], "--copy x and --copy-rw x both copy to /x"],
      [["main.js", "--copy", "x="], "--copy x=: the sandbox path is empty"],
      [["main.js", "--copy", "x=rel"], '--copy x=rel: "rel" is not an absolute sandbox path; start it with /'],
      [["main.js", "--copy", "x=/../../etc"], '--copy x=/../../etc: "/../../etc" climbs above the sandbox root'],
      [["--sandbox", "--entry=main.js"], '--entry: "main.js" is not an absolute sandbox path; start it with /'],
    ] as const)
      expectSandboxUsageError(`Sandbox mode ${args.join(" ")}`, runSandboxCli([...args], { cwd: tmp }), needle);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a positional entry wins over the section's entry, with a note...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "console.log('positional');");
    writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ sandbox: { entry: "/other.js" } }));
    const run = runSandboxCli(["main.js", "-P"], { cwd: tmp });
    if (run.exitCode !== 0 || run.stdout.trim() !== "positional" ||
        !run.stderr.includes(`Note: ${join(tmp, "goccia.json")}: "sandbox.entry" /other.js is not used; the command line names the entry (main.js)`))
      throw new Error(`The positional entry should win with a note, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: runScript and the goccia builtin refuse options they do not take...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, {
      "child.js": "console.log('child');",
      "main.js": [
        'import { runScript, $ } from "goccia";',
        'for (const option of ["allowNet", "permissions", "capabilities"]) {',
        '  try { runScript("/child.js", { [option]: true }); console.log("accepted", option); }',
        '  catch (e) { console.log(e.name, e.message); }',
        '}',
        'const shell = await $`goccia --allow-net=example.com /child.js`.nothrow().run();',
        'console.log("shell", shell.exitCode, shell.stderr.trim());',
      ].join("\n"),
    });
    const run = runSandboxCli(["--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"], { cwd: tmp });
    const out = run.stdout;
    for (const option of ["allowNet", "permissions", "capabilities"])
      if (!out.includes(`TypeError runScript does not accept option "${option}"`))
        throw new Error(`runScript should refuse ${option} by name, got (exit ${run.exitCode}):\n${out}${run.stderr}`);
    if (!out.includes("shell 2 goccia: --allow-net=example.com: the nested goccia shell takes no capability flags; a child inherits its parent's capabilities"))
      throw new Error(`goccia should refuse capability flags clearly, got:\n${out}${run.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner: an invalid config max-fs-* is ignored in host mode and rejected in sandbox mode...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "console.log('ran');");
    writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ "max-fs-bytes": "lots", "max-fs-nodes": -3 }));
    const host = runSandboxCli(["main.js"], { cwd: tmp });
    if (host.exitCode !== 0 || !host.stdout.includes("ran"))
      throw new Error(`Host mode should ignore config max-fs-* without validating it, got (exit ${host.exitCode}):\n${host.stdout}${host.stderr}`);
    const sandbox = runSandboxCli(["main.js", "--sandbox"], { cwd: tmp });
    if (sandbox.exitCode !== 1 || sandbox.stdout !== "" ||
        !sandbox.stderr.includes(`Error: Invalid value for "max-fs-bytes" in ${join(tmp, "goccia.json")}: lots`))
      throw new Error(`Sandbox mode should reject an invalid config max-fs-bytes, got (exit ${sandbox.exitCode}):\n${sandbox.stdout}${sandbox.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: the entry's own config's sandbox section is reported as unread...", async () => {
  const tmp = makeNativeTmp();
  try {
    mkdirSync(join(tmp, "proj"));
    mkdirSync(join(tmp, "other"));
    writeFileSync(join(tmp, "proj", "main.js"), "console.log('ran');");
    writeFileSync(join(tmp, "proj", "goccia.json"), JSON.stringify({ sandbox: { copy: ["."] } }));
    writeFileSync(join(tmp, "other", "goccia.json"), "{}");
    const run = runSandboxCli([join("proj", "main.js"), "--sandbox", `--config=${join(tmp, "other")}`], { cwd: tmp });
    if (run.exitCode !== 0 || run.stdout.trim() !== "ran" ||
        !run.stderr.includes(`Warning: ${join(tmp, "proj", "goccia.json")} declares a "sandbox" section, which GocciaRunner reads only from the root config; ignoring it`))
      throw new Error(`Sandbox mode should warn about the entry config's unread section, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a config-enabled sandbox reports value errors on stderr...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    for (const [config, args] of [
      [{ sandbox: {} }, ["--timeout=abc"]],
      [{ sandbox: {} }, ["--max-fs-bytes=abc"]],
      [{ sandbox: {}, timeout: "abc" }, []],
    ] as const) {
      writeFileSync(join(tmp, "goccia.json"), JSON.stringify(config));
      const run = runSandboxCli(["main.js", "-P", ...args], { cwd: tmp });
      if (run.exitCode === 0 || run.stdout !== "" || !run.stderr.includes("Error:"))
        throw new Error(`${JSON.stringify(config)} ${args.join(" ")} should fail on stderr only, got (exit ${run.exitCode}):\nstdout: ${run.stdout}\nstderr: ${run.stderr}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a command-line --diff-file is written as the user named it...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    const devNull = runSandboxCli(["main.js", "--sandbox", "--diff=json", "--diff-file=/dev/null"], { cwd: tmp });
    if (process.platform !== "win32" && devNull.exitCode !== 0)
      throw new Error(`--diff-file=/dev/null should work, got (exit ${devNull.exitCode}):\n${devNull.stdout}${devNull.stderr}`);
    if (process.platform !== "win32") {
      mkdirSync(join(tmp, "elsewhere"));
      writeFileSync(join(tmp, "elsewhere", "d.json"), "old");
      symlinkSync(join(tmp, "elsewhere", "d.json"), join(tmp, "link.json"));
      const linked = runSandboxCli(["main.js", "--sandbox", "--diff-file=link.json"], { cwd: tmp });
      if (linked.exitCode !== 0 || !readFileSync(join(tmp, "elsewhere", "d.json"), "utf-8").includes('"changes"'))
        throw new Error(`A symlinked --diff-file the user chose should be written through, got (exit ${linked.exitCode}):\n${linked.stdout}${linked.stderr}`);
    }
    // A regular file is replaced.
    writeFileSync(join(tmp, "d.json"), "old");
    const regular = runSandboxCli(["main.js", "--sandbox", "--diff-file=d.json"], { cwd: tmp });
    if (regular.exitCode !== 0 || !readFileSync(join(tmp, "d.json"), "utf-8").includes('"changes"'))
      throw new Error(`--diff-file should replace a regular file, got (exit ${regular.exitCode}):\n${regular.stdout}${regular.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: two config inputs with one target are refused...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    mkdirSync(join(tmp, "b"));
    writeFileSync(join(tmp, "a.txt"), "a");
    writeFileSync(join(tmp, "b", "a.txt"), "b");
    const configPath = join(tmp, "goccia.json");
    writeFileSync(configPath, JSON.stringify({ sandbox: { copy: ["a.txt"], "copy-rw": ["b/a.txt"] } }));
    expectSandboxUsageError("Duplicate config targets", runSandboxCli(["main.js", "-P"], { cwd: tmp }),
      `${configPath}: "sandbox.copy" entry "a.txt" and "sandbox.copy-rw" entry "b/a.txt" both copy to /a.txt; give one of them an explicit =<sandbox> path`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a command-line --diff-file may be a FIFO...", async () => {
  if (process.platform === "win32") return;
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), 'import fs from "fs"; fs.writeFileSync("/made.txt", "m");');
    const fifo = join(tmp, "diff.fifo");
    if (Bun.spawnSync(["mkfifo", fifo]).exitCode !== 0) throw new Error("mkfifo failed");
    const reader = Bun.spawn(["cat", fifo], { stdout: "pipe" });
    const proc = Bun.spawn([resolve(RUNNER), "main.js", "--sandbox", "--source-type=module", "--diff=unified", `--diff-file=${fifo}`],
      { cwd: tmp, stdout: "pipe", stderr: "pipe" });
    const timer = setTimeout(() => { proc.kill(); reader.kill(); }, 10000);
    const exitCode = await proc.exited;
    const received = await new Response(reader.stdout).text();
    clearTimeout(timer);
    if (exitCode !== 0 || !received.includes("+++ /made.txt"))
      throw new Error(`A FIFO --diff-file should receive the diff without hanging, got (exit ${exitCode}):\n${received}${await new Response(proc.stderr).text()}`);
    // Nobody reading: an error at once, not a hang.
    const lonely = join(tmp, "lonely.fifo");
    if (Bun.spawnSync(["mkfifo", lonely]).exitCode !== 0) throw new Error("mkfifo failed");
    const alone = Bun.spawnSync([resolve(RUNNER), "main.js", "--sandbox", "--source-type=module", "--diff=unified", `--diff-file=${lonely}`],
      { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 10000 });
    if (alone.exitCode !== 1 || !alone.stderr.toString().includes("no process is reading this FIFO"))
      throw new Error(`A FIFO nobody reads should fail at once, got (exit ${alone.exitCode}):\n${alone.stdout.toString()}${alone.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a link or replaced input met at write-back fails the run...", async () => {
  if (process.platform === "win32") return;
  // The script asks this server to swap the input and waits for its answer,
  // so each swap lands after copy-in and before write-back, however slowly
  // the runner starts. A fixed sleep before the swap raced a slow start.
  let swap: (() => void) | null = null;
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    fetch() {
      const run = swap;
      swap = null;
      if (!run) return new Response("no swap is due", { status: 500 });
      run();
      return new Response("swapped");
    },
  });
  try {
    for (const fromConfig of [false, true]) {
      const tmp = makeNativeTmp();
      try {
        mkdirSync(join(tmp, "out", "sub"), { recursive: true });
        mkdirSync(join(tmp, "elsewhere"));
        writeFileSync(join(tmp, "out", "keep.txt"), "orig");
        writeFileSync(join(tmp, "out", "sub", "s.txt"), "orig");
        writeFileSync(join(tmp, "w.js"), [
          'import fs from "fs";',
          `const answer = await fetch("http://127.0.0.1:${server.port}/swap");`,
          'if (!answer.ok) throw new Error("swap failed: " + await answer.text());',
          'fs.writeFileSync("/out/keep.txt", "NEW");',
          'fs.writeFileSync("/out/sub/s.txt", "PWNED");',
        ].join("\n"));
        if (fromConfig)
          writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ sandbox: { "copy-rw": ["out"] } }));
        const args = ["w.js", "--source-type=module", "--allow-net=127.0.0.1", ...(fromConfig ? ["-P"] : ["--copy-rw", "out"])];
        const run = async (swapInput: () => void) => {
          swap = swapInput;
          const proc = Bun.spawn([resolve(RUNNER), ...args], { cwd: tmp, stdout: "pipe", stderr: "pipe" });
          const timer = setTimeout(() => proc.kill(), 20000);
          const exitCode = await proc.exited;
          clearTimeout(timer);
          const stderr = normalizeLineEndings(await new Response(proc.stderr).text());
          if (swap !== null)
            throw new Error(`(config ${fromConfig}) the script never asked for the swap (exit ${exitCode}):\n${stderr}`);
          return { exitCode, stderr };
        };

        // A subdirectory swapped for a link mid-run: that file is refused, the
        // rest is written, and the run fails.
        let { exitCode, stderr } = await run(() => {
          renameSync(join(tmp, "out", "sub"), join(tmp, "sub.real"));
          symlinkSync(join(tmp, "elsewhere"), join(tmp, "out", "sub"));
        });
        if (exitCode !== 1 || existsSync(join(tmp, "elsewhere", "s.txt")) ||
            readFileSync(join(tmp, "out", "keep.txt"), "utf-8") !== "NEW" ||
            !stderr.includes(`write-back: ${join(tmp, "out", "sub", "s.txt")} is a symlink or resolves outside its input; refused`))
          throw new Error(`(config ${fromConfig}) a link planted mid-run should be refused with exit 1, got (exit ${exitCode}):\n${stderr}`);

        // The whole input moved away and replaced by a real directory: nothing
        // is written into the new one.
        unlinkSync(join(tmp, "out", "sub"));
        renameSync(join(tmp, "sub.real"), join(tmp, "out", "sub"));
        writeFileSync(join(tmp, "out", "keep.txt"), "orig");
        ({ exitCode, stderr } = await run(() => {
          renameSync(join(tmp, "out"), join(tmp, "out.real"));
          mkdirSync(join(tmp, "out"));
        }));
        if (exitCode !== 1 || readdirSync(join(tmp, "out")).length !== 0 ||
            !stderr.includes(`write-back: ${join(tmp, "out")} was replaced during the run; nothing written`))
          throw new Error(`(config ${fromConfig}) an input replaced by a directory should get nothing written, got (exit ${exitCode}):\n${stderr}`);
      } finally {
        clean(tmp);
      }
    }
  } finally {
    server.stop(true);
  }
});

await section("Runner sandbox mode: --entry beats the section's entry, with a note...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "console.log('cli entry');");
    writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ sandbox: { entry: "/other.js", copy: ["main.js"] } }));
    const run = runSandboxCli(["-P", "--entry=/main.js"], { cwd: tmp });
    if (run.exitCode !== 0 || run.stdout.trim() !== "cli entry" ||
        !run.stderr.includes(`Note: ${join(tmp, "goccia.json")}: "sandbox.entry" /other.js is not used; the command line names the entry (--entry /main.js)`))
      throw new Error(`--entry should win with a note, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --print prints the last value like host mode...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "value.js"), "1 + 1;");
    writeFileSync(join(tmp, "empty.js"), "const x = 5;");
    const value = runSandboxCli(["value.js", "--sandbox", "--print"], { cwd: tmp });
    if (value.exitCode !== 0 || value.stdout !== "2\n")
      throw new Error(`Sandbox mode --print should print 2, got (exit ${value.exitCode}):\n${value.stdout}${value.stderr}`);
    const undef = runSandboxCli(["empty.js", "--sandbox", "--print"], { cwd: tmp });
    if (undef.exitCode !== 0 || undef.stdout !== "undefined\n")
      throw new Error(`Sandbox mode --print should print undefined, got (exit ${undef.exitCode}):\n${undef.stdout}${undef.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --print converts any last value as host mode does...", async () => {
  const tmp = makeNativeTmp();
  try {
    // The root value used to be copied out of the run without a realm, so
    // an object lost its prototype and printed an empty "Error:", and a
    // BigInt or Symbol became undefined.
    const cases: Array<[string, string, string]> = [
      ["object", "({ a: 1 });", "[object Object]\n"],
      ["nested object", '({ a: [1, { b: 2 }], c: "x" });', "[object Object]\n"],
      ["typed array", "new Uint8Array(3);", "0,0,0\n"],
      ["Map", "new Map([[1, 2]]);", "[object Map]\n"],
      ["arrow function", "(() => 1);", "() => 1\n"],
      ["BigInt", "10n;", "10\n"],
      ["array", "[1, 2, 3];", "1,2,3\n"],
      ["own toString", '({ toString() { return "custom"; } });', "custom\n"],
      ["toString that logs", 'const x = { toString: () => { console.log("side"); return "y"; } };\nx;', "side\ny\n"],
    ];
    for (const [label, source, expected] of cases) {
      writeFileSync(join(tmp, "value.js"), source);
      const run = runSandboxCli(["value.js", "--sandbox", "--print"], { cwd: tmp });
      if (run.exitCode !== 0 || run.stdout !== expected || run.stderr !== "")
        throw new Error(`Sandbox --print of ${label} should print ${JSON.stringify(expected)}, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    }
    // A Symbol has no string conversion, in host mode either: the run fails
    // with the TypeError.
    writeFileSync(join(tmp, "symbol.js"), 'Symbol("s");');
    const symbol = runSandboxCli(["symbol.js", "--sandbox", "--print"], { cwd: tmp });
    if (symbol.exitCode !== 1 || symbol.stdout !== "" || !symbol.stderr.includes("TypeError: Cannot convert a Symbol value to a string"))
      throw new Error(`Sandbox --print of a Symbol should fail with the TypeError, got (exit ${symbol.exitCode}):\n${symbol.stdout}${symbol.stderr}`);
    // The conversion is part of the run, under its limits.
    writeFileSync(join(tmp, "forever.js"), [
      "const forever = { [Symbol.iterator]: () => ({ next: () => ({ done: false, value: 0 }) }) };",
      'const x = { toString: () => { for (const _ of forever) {} return "never"; } };',
      "x;",
    ].join("\n"));
    const forever = runSandboxCli(["forever.js", "--sandbox", "--print", "--max-instructions=100000"], { cwd: tmp });
    if (forever.exitCode !== 1 || forever.stdout !== "" || !forever.stderr.includes("instruction limit"))
      throw new Error(`A conversion that never ends should hit the run's instruction limit, got (exit ${forever.exitCode}):\n${forever.stdout}${forever.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: without --print the last value is not copied out of the run...", async () => {
  const tmp = makeNativeTmp();
  try {
    // Copying a typed array walks it one index key at a time and is charged
    // to the run, so a value host mode leaves alone used to exhaust the
    // run's own memory budget after the program had finished.
    writeFileSync(join(tmp, "bytes.js"), "new Uint8Array(262144);");
    const bytes = runSandboxCli(["bytes.js", "--sandbox", "--max-memory=16MiB"], { cwd: tmp });
    if (bytes.exitCode !== 0 || bytes.stdout !== "" || bytes.stderr !== "")
      throw new Error(`A typed-array last value should cost nothing without --print, got (exit ${bytes.exitCode}):\n${bytes.stdout}${bytes.stderr}`);
    // As in host mode, nothing reads the value, so none of its getters run.
    writeFileSync(join(tmp, "getter.js"), 'const o = { get x() { console.log("getter ran"); return 1; } };\no;');
    const getter = runSandboxCli(["getter.js", "--sandbox"], { cwd: tmp });
    if (getter.exitCode !== 0 || getter.stdout !== "")
      throw new Error(`The last value's getters should not run without --print, got (exit ${getter.exitCode}):\n${getter.stdout}${getter.stderr}`);
    // A nested runScript still hands its child's value to the caller.
    writeFileSync(join(tmp, "child.js"), "[1, { a: 2 }];");
    writeFileSync(join(tmp, "parent.js"), 'import { runScript } from "goccia";\nconsole.log(JSON.stringify(runScript("/child.js").result));');
    const nested = runSandboxCli(["--copy", "child.js", "--copy", "parent.js", "--entry", "/parent.js"], { cwd: tmp });
    if (nested.exitCode !== 0 || nested.stdout !== '[1,{"a":2}]\n')
      throw new Error(`runScript should return the child's last value, got (exit ${nested.exitCode}):\n${nested.stdout}${nested.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --diff prints JSON with metadata, or unified...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "write.js"), [
      'import fs from "fs";',
      'fs.writeFileSync("/new.txt", "n");',
      'console.log("guest");',
    ].join("\n"));
    const base = ["write.js", "--sandbox", "--source-type=module"];

    const json = runSandboxCli([...base, "--diff"], { cwd: tmp });
    if (json.exitCode !== 0 || !json.stdout.startsWith("guest\n"))
      throw new Error(`Sandbox mode --diff should exit 0 after the guest output, got (exit ${json.exitCode}):\n${json.stdout}${json.stderr}`);
    const parsed = JSON.parse(json.stdout.slice("guest\n".length));
    if (!parsed.changes.some((c: any) => c.kind === "create" && c.path === "/new.txt") ||
        !Array.isArray(parsed.metadataChanges))
      throw new Error(`Sandbox mode --diff should print a JSON diff with metadataChanges, got:\n${json.stdout}`);
    const explicitJson = runSandboxCli([...base, "--diff=json"], { cwd: tmp });
    if (explicitJson.exitCode !== 0 ||
        !Array.isArray(JSON.parse(explicitJson.stdout.slice("guest\n".length)).metadataChanges))
      throw new Error(`Sandbox mode --diff=json should print a JSON diff, got (exit ${explicitJson.exitCode}):\n${explicitJson.stdout}${explicitJson.stderr}`);

    const unified = runSandboxCli([...base, "--diff=unified"], { cwd: tmp });
    if (unified.exitCode !== 0 ||
        !unified.stdout.startsWith("guest\n--- /new.txt\n+++ /new.txt\n") ||
        !containsLine(unified.stdout, "+n") ||
        unified.stdout.includes("metadata"))
      throw new Error(`Sandbox mode --diff=unified should print a content-only unified diff, got (exit ${unified.exitCode}):\n${unified.stdout}${unified.stderr}`);

    // A diff file replaces printing; its format comes from .json or .diff
    // unless --diff=<format> names one.
    for (const [file, extra, format] of [
      ["out.json", [], "json"],
      ["out.diff", [], "unified"],
      ["explicit.json", ["--diff=unified"], "unified"],
      ["explicit.patch", ["--diff=json"], "json"],
      ["explicit.txt", ["--diff=unified"], "unified"],
    ] as const) {
      const run = runSandboxCli([...base, `--diff-file=${file}`, ...extra], { cwd: tmp });
      if (run.exitCode !== 0 || run.stdout !== "guest\n")
        throw new Error(`Sandbox mode --diff-file=${file} ${extra.join(" ")} should leave only the guest output on stdout, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
      const text = normalizeLineEndings(readFileSync(join(tmp, file), "utf-8"));
      if (format === "json") {
        const diff = JSON.parse(text);
        if (!Array.isArray(diff.changes) || !Array.isArray(diff.metadataChanges))
          throw new Error(`Sandbox mode --diff-file=${file} should hold a JSON diff with metadata, got:\n${text}`);
      } else if (!text.startsWith("--- /new.txt\n") || text.includes("metadata")) {
        throw new Error(`Sandbox mode --diff-file=${file} should hold a unified diff, got:\n${text}`);
      }
    }

    // Any other extension needs an explicit format. R1: .patch does not
    // infer, since a unified sandbox diff is not a patch.
    for (const file of ["out.patch", "out.txt"]) {
      const run = runSandboxCli([...base, `--diff-file=${file}`], { cwd: tmp });
      const output = run.stdout + run.stderr;
      if (run.exitCode !== 1 ||
          !output.includes(`Cannot tell the diff format from "${file}": name the file .json or .diff, or pass --diff=json or --diff=unified`))
        throw new Error(`Sandbox mode --diff-file=${file} should fail naming the formats, got (exit ${run.exitCode}):\n${output}`);
      if (existsSync(join(tmp, file)))
        throw new Error(`Sandbox mode --diff-file=${file} should write nothing when the format is unknown`);
    }

    for (const [flag, needle] of [
      ["--diff=xml", "Invalid value for --diff: xml (use --diff=json or --diff=unified)"],
      ["--diff=", "--diff= needs a format: use --diff=json or --diff=unified, or --diff alone for json"],
    ]) {
      const run = runSandboxCli([...base, flag], { cwd: tmp });
      if (run.exitCode === 0 || !(run.stdout + run.stderr).includes(needle))
        throw new Error(`Sandbox mode ${flag} should fail with ${JSON.stringify(needle)}, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    }

    writeFileSync(join(tmp, "host.js"), "1;");
    for (const flag of ["--diff", "--diff=unified", "--diff-file=host.json"]) {
      const name = flag.startsWith("--diff-file") ? "--diff-file" : "--diff";
      expectSandboxUsageError(
        `${flag} without sandbox mode`,
        runSandboxCli(["host.js", flag], { cwd: tmp }),
        `${name} only applies in sandbox mode; enable sandbox mode with --sandbox or --copy <host>[=<sandbox>]`,
      );
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: only net is granted; host capabilities are refused...", async () => {
  // Canonical, so the paths the binary reports from its working
  // directory match the ones built here (macOS links /var).
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), 'console.log("ran");');
    for (const [flags, reason] of [
      [["--sandbox", "--allow-read"], "--sandbox"],
      [["--sandbox", "--allow-read=."], "--sandbox"],
      [["--copy", "main.js=/copy.js", "--allow-import=node_modules"], "--copy"],
      [["--copy-rw", "main.js=/copy.js", "--allow-ffi"], "--copy-rw"],
    ] as const) {
      const flag = flags[flags.length - 1].split("=")[0];
      expectSandboxUsageError(
        `Sandbox mode ${flags.join(" ")}`,
        runSandboxCli(["main.js", ...flags], { cwd: tmp }),
        `${flag} cannot be used in sandbox mode (enabled by ${reason}): the sandbox has no host filesystem; copy inputs with --copy`,
      );
    }
    for (const flag of ["--allow-net", "--allow-net=127.0.0.1,private", "--deny-read", "--deny-read=.", "--deny-import=github", "--deny-ffi", "--deny-net=private"]) {
      const run = runSandboxCli(["main.js", "--sandbox", flag], { cwd: tmp });
      if (run.exitCode !== 0 || run.stdout.trim() !== "ran")
        throw new Error(`Sandbox mode should accept ${flag}, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    }

    // The same capabilities from a config warn instead, and only net needs
    // trust.
    const configPath = join(tmp, "goccia.json");
    writeFileSync(configPath, JSON.stringify({ permissions: { "allow-read": true, "allow-ffi": true } }));
    const warned = runSandboxCli(["main.js", "--sandbox"], { cwd: tmp });
    if (warned.exitCode !== 0 || warned.stdout.trim() !== "ran")
      throw new Error(`Sandbox mode with an allow-read config should run, got (exit ${warned.exitCode}):\n${warned.stdout}${warned.stderr}`);
    for (const capability of ["allow-read", "allow-ffi"]) {
      const warning = `Warning: ${configPath} requests ${capability}, which GocciaRunner sandbox mode cannot grant; ignoring it`;
      if (!warned.stderr.includes(warning))
        throw new Error(`Sandbox mode should warn ${JSON.stringify(warning)}, got:\n${warned.stderr}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: removed sandbox-runner flags name their replacements...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    for (const [flag, replacement] of [
      ["--seed=dir", "--seed was removed in GocciaScript 0.14.0; use --copy <host>[=<sandbox>] (default sandbox path is /<basename>)"],
      ["--seed-config=seed.json", '--seed-config was removed in GocciaScript 0.14.0; declare inputs in the "sandbox" section of goccia.json or pass --copy'],
      ["--write-back", "--write-back was removed in GocciaScript 0.14.0; copy the inputs that may be written with --copy-rw"],
      ["--diff-format=unified", "--diff-format was removed in GocciaScript 0.14.0; use --diff=json|unified"],
      ["--diff-output=diff.json", "--diff-output was removed in GocciaScript 0.14.0; use --diff-file=<path>"],
      ["--diff-metadata", "--diff-metadata was removed in GocciaScript 0.14.0; JSON diffs always include timestamp metadata; remove the flag"],
      ["--fs-quota-bytes=1024", "--fs-quota-bytes was removed in GocciaScript 0.14.0; use --max-fs-bytes instead (units: 16MiB)"],
      ["--fs-node-limit=10", "--fs-node-limit was removed in GocciaScript 0.14.0; use --max-fs-nodes instead"],
    ]) {
      // In sandbox mode and out of it alike.
      for (const mode of [["--sandbox"], []]) {
        expectSandboxUsageError(
          `${flag} ${mode.join(" ")}`,
          runSandboxCli(["main.js", ...mode, flag], { cwd: tmp }),
          replacement,
        );
      }
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: runScript and the goccia builtin reject the pre-0.14 option names...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, {
      "/main.js": [
        'import { $, runScript } from "goccia";',
        "for (const options of [",
        '  { seed: ["/child.js"] },',
        '  { seeds: ["/child.js"] },',
        '  { diffFormat: "unified" },',
        "  { diffMetadata: true },",
        "]) {",
        "  try { runScript(\"/child.js\", options); console.log(\"accepted\"); }",
        '  catch (error) { console.log(error.name + ": " + error.message); }',
        "}",
        "for (const command of [",
        '  "goccia --seed /child.js /child.js",',
        '  "goccia --diff-format=unified /child.js",',
        '  "goccia --diff-metadata /child.js",',
        '  "goccia --diff=xml /child.js",',
        "]) {",
        "  try { await $(command).quiet().run(); console.log(\"accepted\"); }",
        '  catch (error) { console.log(error.name + ": " + error.message); }',
        "}",
      ].join("\n"),
      "/child.js": 'console.log("child");',
    });
    const run = runSandboxCli(["--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"]);
    if (run.exitCode !== 0)
      throw new Error(`Sandbox mode removed-option probe should exit 0, got ${run.exitCode}:\n${run.stdout}${run.stderr}`);
    for (const expected of [
      'TypeError: runScript option "seed" was removed; use "copy"',
      'TypeError: runScript option "seeds" was removed; use "copy"',
      'TypeError: runScript option "diffFormat" was removed; use diff: "json" or diff: "unified"',
      'TypeError: runScript option "diffMetadata" was removed; JSON diffs always include timestamp metadata; use diff: true',
      "TypeError: Shell command failed with exit code 2: goccia: --seed was removed; use --copy <from>[=<to>]",
      "TypeError: Shell command failed with exit code 2: goccia: --diff-format was removed; use --diff=json or --diff=unified",
      "TypeError: Shell command failed with exit code 2: goccia: --diff-metadata was removed; JSON diffs always include timestamp metadata (use --diff)",
      "TypeError: Shell command failed with exit code 2: goccia: --diff must be json or unified",
    ]) {
      if (!run.stdout.includes(expected))
        throw new Error(`Sandbox mode should report ${JSON.stringify(expected)}, got:\n${run.stdout}`);
    }
    if (run.stdout.includes("accepted"))
      throw new Error(`Sandbox mode runScript accepted a removed option:\n${run.stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --max-fs-bytes and --max-fs-nodes take units and apply...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "fill.js"), [
      'import fs from "fs";',
      'let bytes = "ok";',
      'try { fs.writeFileSync("/big.txt", "x".repeat(4096)); } catch (error) { bytes = error.code; }',
      'let nodes = "ok";',
      'try { for (const i of [1, 2, 3, 4, 5, 6]) fs.writeFileSync("/n" + i + ".txt", ""); } catch (error) { nodes = error.code; }',
      'console.log("bytes:" + bytes + " nodes:" + nodes);',
    ].join("\n"));
    const base = ["fill.js", "--sandbox", "--source-type=module"];
    for (const [flags, expected] of [
      [[], "bytes:ok nodes:ok"],
      [["--max-fs-bytes=2KiB"], "bytes:ENOSPC nodes:ok"],
      [["--max-fs-bytes=1MiB"], "bytes:ok nodes:ok"],
      [["--max-fs-bytes=2048"], "bytes:ENOSPC nodes:ok"],
      [["--max-fs-nodes=5"], "bytes:ok nodes:ENOSPC"],
    ] as const) {
      const run = runSandboxCli([...base, ...flags], { cwd: tmp });
      if (run.exitCode !== 0 || run.stdout.trim() !== expected)
        throw new Error(`Sandbox mode ${flags.join(" ") || "(defaults)"} should print ${expected}, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    }
    for (const [flag, needle] of [
      ["--max-fs-bytes=abc", "Invalid value for --max-fs-bytes: abc"],
      ["--max-fs-nodes=0", "--max-fs-nodes must be greater than 0."],
    ]) {
      const run = runSandboxCli([...base, flag], { cwd: tmp });
      if (run.exitCode === 0 || !(run.stdout + run.stderr).includes(needle))
        throw new Error(`Sandbox mode ${flag} should fail with ${JSON.stringify(needle)}, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    }
    for (const flag of ["--max-fs-bytes=1MiB", "--max-fs-nodes=10"]) {
      expectSandboxUsageError(
        `${flag} without sandbox mode`,
        runSandboxCli(["fill.js", flag], { cwd: tmp }),
        `${flag.split("=")[0]} only applies in sandbox mode; enable sandbox mode with --sandbox or --copy <host>[=<sandbox>]`,
      );
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a discovered config's limits apply...", async () => {
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "fill.js"), [
      'import fs from "fs";',
      'let bytes = "ok";',
      'try { fs.writeFileSync("/big.txt", "x".repeat(4096)); } catch (error) { bytes = error.code; }',
      'console.log("bytes:" + bytes);',
    ].join("\n"));
    // Keys the sandbox does not use (output) are ignored rather than
    // breaking the clean stdout.
    writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ "max-fs-bytes": "2KiB", output: "json" }));
    const limited = runSandboxCli(["fill.js", "--sandbox", "--source-type=module"], { cwd: tmp });
    if (limited.exitCode !== 0 || limited.stdout !== "bytes:ENOSPC\n")
      throw new Error(`Sandbox mode should apply the discovered config's max-fs-bytes, got (exit ${limited.exitCode}):\n${limited.stdout}${limited.stderr}`);
    if (limited.stderr.includes("ignoring discovered configuration"))
      throw new Error(`Sandbox mode should not skip the discovered config, got:\n${limited.stderr}`);
    // The command line still wins.
    const overridden = runSandboxCli(["fill.js", "--sandbox", "--source-type=module", "--max-fs-bytes=1MiB"], { cwd: tmp });
    if (overridden.exitCode !== 0 || overridden.stdout !== "bytes:ok\n")
      throw new Error(`Sandbox mode --max-fs-bytes should override the config, got (exit ${overridden.exitCode}):\n${overridden.stdout}${overridden.stderr}`);
    // A config's max-fs-* are ignored in host mode, so one config serves both.
    writeFileSync(join(tmp, "host.js"), 'console.log("host");');
    const host = runSandboxCli(["host.js"], { cwd: tmp });
    if (host.exitCode !== 0 || !host.stdout.includes("host"))
      throw new Error(`Host mode should run with a max-fs-bytes config, got (exit ${host.exitCode}):\n${host.stdout}${host.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a trusted sandbox section switches it on...", async () => {
  // Canonical, so the paths the binary reports from its working
  // directory match the ones built here (macOS links /var).
  const tmp = makeNativeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(join(project, "src"), { recursive: true });
    mkdirSync(join(project, "out"), { recursive: true });
    writeFileSync(join(project, "src", "input.txt"), "input");
    writeFileSync(join(project, "out", "result.txt"), "before");
    writeFileSync(join(project, "main.js"), [
      'import fs from "fs";',
      'console.log(fs.readFileSync("/src/input.txt", "utf8"));',
      'fs.writeFileSync("/out/result.txt", "after");',
    ].join("\n"));
    const configPath = join(project, "goccia.json");
    writeFileSync(configPath, JSON.stringify({ sandbox: { copy: ["src"], "copy-rw": ["out"] } }));
    const store = join(tmp, "trust.json");
    const result = () => readFileSync(join(project, "out", "result.txt"), "utf-8");

    // Untrusted: nothing runs, and the error names both ways forward.
    const untrusted = runSandboxCli(["main.js", "--source-type=module", `--trust-store=${store}`], { cwd: project });
    if (untrusted.exitCode !== 2 ||
        !untrusted.stderr.includes("goccia.json (never trusted)") ||
        !untrusted.stderr.includes(`sandbox.copy: ${join(project, "src")}`) ||
        !untrusted.stderr.includes(`sandbox.copy-rw: ${join(project, "out")}`) ||
        !untrusted.stderr.includes("--trust goccia.json") ||
        !untrusted.stderr.includes("-P main.js"))
      throw new Error(`An untrusted sandbox section should stop the run naming --trust and -P, got (exit ${untrusted.exitCode}):\n${untrusted.stdout}${untrusted.stderr}`);
    if (result() !== "before")
      throw new Error("An untrusted sandbox section must not write back");

    // A command-line --copy of the same target replaces the config's
    // copy-rw: a dry run that writes nothing back.
    const dryRun = runSandboxCli(["main.js", "--source-type=module", "-P", "--copy", "out"], { cwd: project });
    if (dryRun.exitCode !== 0 || dryRun.stdout.trim() !== "input" || result() !== "before")
      throw new Error(`--copy out should downgrade the config's copy-rw, got (exit ${dryRun.exitCode}, result ${result()}):\n${dryRun.stdout}${dryRun.stderr}`);
    if (dryRun.stderr.includes("write-back:"))
      throw new Error(`A dry run has no read-write input, so no write-back report, got:\n${dryRun.stderr}`);

    // -P accepts the section for one run.
    const accepted = runSandboxCli(["main.js", "--source-type=module", "-P"], { cwd: project });
    if (accepted.exitCode !== 0 || accepted.stdout.trim() !== "input" || result() !== "after")
      throw new Error(`-P should run the config sandbox and write back, got (exit ${accepted.exitCode}, result ${result()}):\n${accepted.stdout}${accepted.stderr}`);
    if (!accepted.stderr.includes(`write-back: ${join(project, "out", "result.txt")}`))
      throw new Error(`The config sandbox should report its write-back on stderr, got:\n${accepted.stderr}`);

    // --trust stores it; later runs need no flag.
    writeFileSync(join(project, "out", "result.txt"), "before");
    const trust = runSandboxCli(["--trust", "goccia.json", "--yes", `--trust-store=${store}`], { cwd: project });
    if (trust.exitCode !== 0)
      throw new Error(`--trust should store the sandbox section, got (exit ${trust.exitCode}):\n${trust.stdout}${trust.stderr}`);
    const trusted = runSandboxCli(["main.js", "--source-type=module", `--trust-store=${store}`], { cwd: project });
    if (trusted.exitCode !== 0 || trusted.stdout.trim() !== "input" || result() !== "after")
      throw new Error(`A trusted sandbox section should run, got (exit ${trusted.exitCode}, result ${result()}):\n${trusted.stdout}${trusted.stderr}`);

    // --ignore-config-permissions ignores the section: host mode, where
    // "fs" does not resolve.
    const ignored = runSandboxCli(["main.js", "--source-type=module", "--ignore-config-permissions"], { cwd: project });
    if (ignored.exitCode === 0 || !(ignored.stdout + ignored.stderr).includes('Cannot resolve bare module specifier "fs"'))
      throw new Error(`--ignore-config-permissions should ignore the sandbox section, got (exit ${ignored.exitCode}):\n${ignored.stdout}${ignored.stderr}`);

    // --config=<other> is the way out of a config sandbox (R3): the entry's
    // own config is then not the root config, so its section is ignored
    // with a warning and needs no trust.
    const otherDir = join(tmp, "other");
    mkdirSync(otherDir);
    writeFileSync(join(otherDir, "goccia.json"), "{}");
    const other = runSandboxCli(["main.js", "--source-type=module", `--config=${otherDir}`,
      `--trust-store=${join(tmp, "empty-trust.json")}`], { cwd: project });
    if (other.exitCode === 0 || !(other.stdout + other.stderr).includes('Cannot resolve bare module specifier "fs"') ||
        !other.stderr.includes(`Warning: ${configPath} declares a "sandbox" section, which GocciaRunner reads only from the root config; ignoring it`))
      throw new Error(`--config=<other> should leave the entry's sandbox section unused, got (exit ${other.exitCode}):\n${other.stdout}${other.stderr}`);

    // With --entry, the config is discovered from the working directory.
    const entryRun = runSandboxCli(["--copy", "main.js=/app/main.js", "--entry=/app/main.js", "--source-type=module", "-P"], { cwd: project });
    if (entryRun.exitCode !== 0 || entryRun.stdout.trim() !== "input")
      throw new Error(`--entry should run with the working directory's sandbox section, got (exit ${entryRun.exitCode}):\n${entryRun.stdout}${entryRun.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: the section's entry and diff keys, from the root config only...", async () => {
  const tmp = makeNativeTmp();
  try {
    const project = join(tmp, "project");
    mkdirSync(join(project, "src"), { recursive: true });
    writeFileSync(join(project, "src", "main.js"), 'console.log("config-entry");');
    writeFileSync(join(project, "goccia.json"), JSON.stringify({
      sandbox: { copy: ["src=/"], entry: "/main.js", diff: true },
    }));
    // No positional and no --entry: the section names the entry, and stdin
    // (piped here) is not read.
    for (const stdin of [undefined, 'console.log("from-stdin");']) {
      const run = runSandboxCli(["-P"], { cwd: project, stdin });
      if (run.exitCode !== 0 || !run.stdout.startsWith("config-entry\n"))
        throw new Error(`The section's entry should run, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
      const diff = JSON.parse(run.stdout.slice("config-entry\n".length));
      if (!Array.isArray(diff.changes) || !Array.isArray(diff.metadataChanges))
        throw new Error(`The section's diff: true should print a JSON diff, got:\n${run.stdout}`);
    }

    // Only the root config's section counts. With --config naming another
    // root, the entry directory's section is not used: host mode, where
    // "fs" does not resolve.
    const other = join(tmp, "other");
    mkdirSync(other, { recursive: true });
    writeFileSync(join(other, "goccia.json"), JSON.stringify({ timeout: "5s" }));
    writeFileSync(join(project, "host.mjs"), 'import fs from "fs";\nconsole.log(typeof fs);\n');
    const hostRun = runSandboxCli(["host.mjs", `--config=${other}`, "-P"], { cwd: project });
    if (hostRun.exitCode === 0 || !(hostRun.stdout + hostRun.stderr).includes('Cannot resolve bare module specifier "fs"'))
      throw new Error(`A non-root sandbox section should not switch sandbox mode on, got (exit ${hostRun.exitCode}):\n${hostRun.stdout}${hostRun.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: the sandbox section in TOML...", async () => {
  const tmp = makeNativeTmp();
  try {
    mkdirSync(join(tmp, "src"), { recursive: true });
    writeFileSync(join(tmp, "src", "data.txt"), "toml-input");
    writeFileSync(join(tmp, "main.js"), [
      'import fs from "fs";',
      'console.log(fs.readFileSync("/data/data.txt", "utf8"));',
      'fs.writeFileSync("/made.txt", "made");',
    ].join("\n"));
    writeFileSync(join(tmp, "goccia.toml"), '[sandbox]\ncopy = ["src=/data"]\ndiff = "unified"\n');
    const run = runSandboxCli(["main.js", "--source-type=module", "-P"], { cwd: tmp });
    if (run.exitCode !== 0 || !run.stdout.startsWith("toml-input\n"))
      throw new Error(`A TOML sandbox section should run, got (exit ${run.exitCode}):\n${run.stdout}${run.stderr}`);
    // "diff" from the section prints a unified diff after the guest output.
    if (!run.stdout.startsWith("toml-input\n--- /made.txt\n+++ /made.txt\n"))
      throw new Error(`A TOML sandbox section's diff = "unified" should print a unified diff, got:\n${run.stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: sandbox section keys are validated...", async () => {
  // Canonical, so the paths the binary reports from its working
  // directory match the ones built here (macOS links /var).
  const tmp = makeNativeTmp();
  try {
    writeFileSync(join(tmp, "main.js"), "1;");
    mkdirSync(join(tmp, "project"), { recursive: true });
    mkdirSync(join(tmp, "elsewhere"), { recursive: true });
    writeFileSync(join(tmp, "project", "main.js"), "1;");
    const configPath = join(tmp, "goccia.json");
    for (const [label, sandbox, needle] of [
      ["the removed files key", { files: [{ path: "/a.txt", text: "a" }] },
        `${configPath}: "sandbox.files" was removed in GocciaScript 0.14.0; list host inputs as "copy" or "copy-rw" strings (<host>[=<sandbox>]) instead`],
      ["an unknown key", { seeds: ["src"] },
        `${configPath}: unknown sandbox key "seeds" (valid: copy, copy-rw, entry, diff, diff-file)`],
      ["an invalid diff", { diff: "xml" },
        `${configPath}: "sandbox.diff" must be true, false, "json", or "unified"`],
      ["a string for the section", "on",
        `${configPath}: "sandbox" must be an object with copy, copy-rw, entry, diff, diff-file keys`],
    ] as const) {
      writeFileSync(configPath, JSON.stringify({ sandbox }));
      // A malformed section fails before trust is considered.
      for (const extra of [[], ["-P"]]) {
        expectSandboxUsageError(
          `Sandbox section with ${label} ${extra.join(" ")}`,
          runSandboxCli(["main.js", ...extra], { cwd: tmp }),
          needle,
        );
      }
    }
    rmSync(configPath);

    // Decision B: what a config may write stays inside its own directory
    // (status 1, like every config output path).
    const projectConfig = join(tmp, "project", "goccia.json");
    for (const [label, sandbox, needle] of [
      ["copy-rw", { "copy-rw": ["../elsewhere"] },
        `${projectConfig}: "sandbox.copy-rw" writes to ${join(tmp, "elsewhere")}, which is outside ${join(tmp, "project")}; a config may only write inside its own directory (pass --copy-rw on the command line to write elsewhere)`],
      ["diff-file", { "diff-file": "../elsewhere/diff.json" },
        `${projectConfig}: "sandbox.diff-file" writes to ${join(tmp, "elsewhere", "diff.json")}, which is outside ${join(tmp, "project")}`],
    ] as const) {
      writeFileSync(projectConfig, JSON.stringify({ sandbox }));
      const refused = runSandboxCli(["main.js", "-P"], { cwd: join(tmp, "project") });
      if (refused.exitCode !== 1 || !refused.stderr.includes(`Error: ${needle}`) || refused.stdout !== "")
        throw new Error(`A config ${label} outside its directory should exit 1 with ${JSON.stringify(needle)} on stderr, got (exit ${refused.exitCode}):\n${refused.stdout}${refused.stderr}`);
    }
    // A --copy input, never written back, may come from anywhere.
    writeFileSync(join(tmp, "elsewhere", "shared.txt"), "shared");
    writeFileSync(join(tmp, "project", "main.js"), [
      'import fs from "fs";',
      'console.log(fs.readFileSync("/elsewhere/shared.txt", "utf8"));',
    ].join("\n"));
    writeFileSync(projectConfig, JSON.stringify({ sandbox: { copy: ["../elsewhere"] } }));
    const readOnly = runSandboxCli(["main.js", "-P", "--source-type=module"], { cwd: join(tmp, "project") });
    if (readOnly.exitCode !== 0 || readOnly.stdout.trim() !== "shared")
      throw new Error(`A config copy from outside its directory should be allowed, got (exit ${readOnly.exitCode}):\n${readOnly.stdout}${readOnly.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: binaries that ignore the sandbox section warn about it...", async () => {
  // Canonical, so the paths the binary reports from its working
  // directory match the ones built here (macOS links /var).
  const tmp = makeNativeTmp();
  try {
    const configPath = join(tmp, "goccia.json");
    writeFileSync(configPath, JSON.stringify({ sandbox: { copy: ["missing-dir"] } }));
    writeFileSync(join(tmp, "a.test.js"), 'test("t", () => { expect(1).toBe(1); });\n');
    const proc = Bun.spawnSync([resolve(TESTRUNNER), "a.test.js", "--no-progress"], { cwd: tmp, stdout: "pipe", stderr: "pipe" });
    const output = proc.stdout.toString() + proc.stderr.toString();
    // No trust is needed for a section the binary does not use (R5).
    if (proc.exitCode !== 0 || !output.includes("Test Results Passed: 1"))
      throw new Error(`GocciaTestRunner should run past an unused sandbox section, got (exit ${proc.exitCode}):\n${output}`);
    const warning = `Warning: ${configPath} declares a "sandbox" section, which GocciaTestRunner does not use; ignoring it`;
    if (!proc.stderr.toString().includes(warning))
      throw new Error(`GocciaTestRunner should warn ${JSON.stringify(warning)}, got:\n${proc.stderr.toString()}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner: --help lists the sandbox options and explains sandbox mode...", async () => {
  const proc = Bun.spawnSync([RUNNER, "--help"], { stdout: "pipe", stderr: "pipe" });
  const help = normalizeLineEndings(proc.stdout.toString());
  if (proc.exitCode !== 0)
    throw new Error(`GocciaRunner --help exited ${proc.exitCode}: ${proc.stderr.toString()}`);
  for (const needle of [
    "Usage: GocciaRunner [file|directory|-] [options]",
    "       GocciaRunner <file> [--copy <host>[=<sandbox>]]... [options]",
    "Sandbox Options:",
    "--sandbox ",
    "--copy <host>[=<sandbox>] ",
    "--copy-rw <host>[=<sandbox>] ",
    "--entry <sandbox-path> ",
    "--diff[=json|unified] ",
    "--diff-file <path> ",
    "--max-fs-bytes=",
    "--max-fs-nodes=",
    "Sandbox mode:",
    'Enabled by --sandbox, --copy, --copy-rw, or a trusted "sandbox" section in goccia.json.',
    "Only --allow-net applies; --allow-read, --allow-import and --allow-ffi are errors.",
    "Nothing reaches the host unless an input was copied with --copy-rw and the run succeeded.",
  ]) {
    if (!help.includes(needle))
      throw new Error(`GocciaRunner --help is missing ${JSON.stringify(needle)}:\n${help}`);
  }
  // The removed options are not advertised.
  for (const removed of ["--seed", "--write-back", "--diff-format", "--diff-output", "--diff-metadata", "--fs-quota-bytes", "--fs-node-limit"]) {
    if (help.includes(removed))
      throw new Error(`GocciaRunner --help should not list the removed ${removed}:\n${help}`);
  }
});

// ============================================================================
// --hide-paths option (ADR 0225)
// ============================================================================

/** Runs `binary` with `args` in `cwd`; its exit code and its stdout and stderr together. */
const spawnOutput = (binary: string, args: string[], cwd: string) => {
  const proc = Bun.spawnSync([resolve(binary), ...args], { cwd, stdout: "pipe", stderr: "pipe" });
  return { exitCode: proc.exitCode, out: normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString()) };
};
const expectIncludes = (text: string, needle: string, label: string) => {
  if (!text.includes(needle)) throw new Error(`${label}: expected ${JSON.stringify(needle)} in:\n${text}`);
};
const expectExcludes = (text: string, needle: string, label: string) => {
  if (text.includes(needle)) throw new Error(`${label}: expected no ${JSON.stringify(needle)} in:\n${text}`);
};
/**
 * Fails when `text` names `dir` as the OS spells it or as its real path (/private/var/... on macOS, the long name
 * for an 8.3 short name on Windows).
 */
const expectNoDirectory = (text: string, dir: string, label: string) => {
  for (const base of new Set([dir, realpathSync(dir), realpathSync.native(dir)])) expectExcludes(text, base, label);
};

await section("Runner: --hide-paths shows diagnostic files relative to the config's directory...", async () => {
  // proj/goccia.json is the root config; ext/ is outside it. The temporary directory is used as the OS spells it, so on
  // macOS the entry is under /var/... while imported modules are named by their real path under /private/var/...
  const tmp = makeTmp();
  try {
    const proj = join(tmp, "proj");
    const ext = join(tmp, "ext");
    mkdirSync(join(proj, "src"), { recursive: true });
    mkdirSync(ext, { recursive: true });
    writeFileSync(join(proj, "goccia.json"), "{}\n");
    writeFileSync(join(proj, "src", "lib.mjs"), [
      "export const stack = () => new Error(\"s\").stack;",
      "export const meta = import.meta.url;",
      "export const boom = () => {",
      "  throw new Error(\"boom\");",
      "};",
      "",
    ].join("\n"));
    writeFileSync(join(ext, "other.mjs"), "export const where = () => new Error(\"ext\").stack;\n");
    writeFileSync(join(proj, "main.mjs"), [
      "import { stack, meta, boom } from \"./src/lib.mjs\";",
      "import { where } from \"../ext/other.mjs\";",
      "console.log(stack());",
      "console.log(where());",
      "console.log(meta);",
      "boom();",
      "",
    ].join("\n"));
    writeFileSync(join(proj, "bad.mjs"), "import \"./src/broken.mjs\";\n");
    writeFileSync(join(proj, "src", "broken.mjs"), "export const x = ;\n");
    writeFileSync(join(proj, "link.mjs"), "import { nope } from \"./src/lib.mjs\";\n");
    writeFileSync(join(proj, "throws.js"), "const f = () => { throw new TypeError(\"t\"); };\nf();\n");
    const run = (args: string[], cwd: string) => {
      const proc = Bun.spawnSync([resolve(RUNNER), ...args], { cwd, stdout: "pipe", stderr: "pipe" });
      return {
        exitCode: proc.exitCode,
        out: normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString()),
        stdout: proc.stdout.toString(),
      };
    };
    const readExt = `--allow-read=${ext}`;
    const expectIn = expectIncludes;
    const expectNot = expectExcludes;

    // Frames, the uncaught error's location and its code frame, from proj/ with the config in use.
    const hidden = run(["main.mjs", readExt, "--hide-paths"], proj);
    if (hidden.exitCode === 0) throw new Error(`The run should fail on boom(): ${hidden.out}`);
    expectIn(hidden.out, "    at stack (src/lib.mjs:1:28)", "an imported module's frame");
    expectIn(hidden.out, "    at <module> (main.mjs:3:13)", "the entry's frame");
    expectIn(hidden.out, "    at where (<external>/other.mjs:1:28)", "a module outside the root");
    expectIn(hidden.out, "  --> src/lib.mjs:4:9", "the uncaught error's location");
    expectIn(hidden.out, "   4 |   throw new Error(\"boom\");", "the code frame still reads the real file");
    // Modules are named by their real path (/private/var/... on macOS for a /var/... temporary directory).
    const realTmp = realpathSync(tmp);
    for (const base of [tmp, realTmp]) {
      expectNot(hidden.out, `(${base}`, "no absolute frame path");
      expectNot(hidden.out, `--> ${base}`, "no absolute location");
    }
    // import.meta.url is the program's own value and keeps the real path.
    expectIn(hidden.out, "file://", "import.meta.url");
    expectIn(hidden.out, "/proj/src/lib.mjs", "import.meta.url names the module's real file");

    // The same through the config key, and a Script entry named by its absolute path.
    writeFileSync(join(proj, "goccia.json"), "{ \"hide-paths\": true }\n");
    const fromConfig = run([join(proj, "throws.js")], tmp);
    expectIn(fromConfig.out, "  --> throws.js:1:25", "a Script entry named by its absolute path");
    writeFileSync(join(proj, "goccia.json"), "{}\n");

    // --output=json's file names.
    const json = run(["main.mjs", readExt, "--hide-paths", "--output=json"], proj);
    const report = JSON.parse(json.stdout);
    if (report.error?.fileName !== "src/lib.mjs")
      throw new Error(`The JSON error's fileName should be src/lib.mjs: ${JSON.stringify(report.error)}`);
    if (report.files?.[0]?.fileName !== "main.mjs")
      throw new Error(`The JSON file's fileName should be main.mjs: ${JSON.stringify(report.files?.[0])}`);
    const output = (report.output ?? []).join("\n");
    expectIn(output, "    at stack (src/lib.mjs:1:28)", "a stack the script printed into the JSON output");

    // A parse error in an imported module and a link error.
    expectIn(run(["bad.mjs", "--hide-paths"], proj).out, "  --> src/broken.mjs:1:18", "an imported parse error");
    expectIn(run(["link.mjs", "--hide-paths"], proj).out, "  --> link.mjs:1:1", "a link error");

    // Without a config file the working directory is the root.
    rmSync(join(proj, "goccia.json"));
    const noConfig = run([join("proj", "main.mjs"), readExt, "--hide-paths"], tmp);
    expectIn(noConfig.out, "    at stack (proj/src/lib.mjs:1:28)", "relative to the working directory");
    expectIn(noConfig.out, "    at where (ext/other.mjs:1:28)", "inside the working directory");

    // GocciaTestRunner: a failing test's frame.
    writeFileSync(join(proj, "a.test.js"), "test(\"fails\", () => { throw new TypeError(\"nope\"); });\n");
    const testProc = Bun.spawnSync([resolve(TESTRUNNER), "-P", "a.test.js", "--hide-paths"],
      { cwd: proj, stdout: "pipe", stderr: "pipe" });
    const testOut = normalizeLineEndings(testProc.stdout.toString() + testProc.stderr.toString());
    expectIn(testOut, "    at <anonymous> (a.test.js:1:29)", "a failing test's frame");
    expectNot(testOut, `(${tmp}`, "no absolute frame path in a test report");
    expectNot(testOut, `(${realTmp}`, "no real absolute frame path in a test report");
    // Its JSON report names the file as given on the command line, absolute here, relative to the root.
    const testJson = Bun.spawnSync([resolve(TESTRUNNER), "-P", join(proj, "a.test.js"), "--hide-paths", "--output=json"],
      { cwd: proj, stdout: "pipe", stderr: "pipe" });
    const testText = testJson.stdout.toString();
    if (!testText.includes("\"fileName\":\"a.test.js\"") || testText.includes(tmp) || testText.includes(realTmp))
      throw new Error(`The test runner's JSON should name a.test.js relative to the root: ${testText}`);

    // A file that throws before its tests, by absolute path: the JSON's fileName and failedTests entry.
    writeFileSync(join(proj, "top.test.js"), "throw new Error(\"top\");\n");
    const topJson = Bun.spawnSync([resolve(TESTRUNNER), "-P", join(proj, "top.test.js"), "--hide-paths", "--output=json"],
      { cwd: proj, stdout: "pipe", stderr: "pipe" });
    const topText = topJson.stdout.toString();
    if (!topText.includes("top.test.js: ") || topText.includes(tmp) || topText.includes(realTmp))
      throw new Error(`A file that throws should be named relative to the root in the JSON: ${topText}`);

    // A thrown value that is not an Error, by absolute path: the JSON's error.fileName on that way out too.
    writeFileSync(join(proj, "t1.mjs"), "throw 1;\n");
    const t1 = run([join(proj, "t1.mjs"), "--hide-paths", "--output=json"], proj);
    if (!t1.stdout.includes("\"fileName\":\"t1.mjs\"") || t1.stdout.includes(tmp) || t1.stdout.includes(realTmp))
      throw new Error(`A thrown non-Error should be named relative to the root in the JSON: ${t1.stdout}`);

    // A nested vi.mock's hoisting warning names the test file as diagnostics do.
    writeFileSync(join(proj, "m.test.js"),
      "test(\"t\", () => { vi.mock(\"./src/lib.mjs\"); expect(1).toBe(1); });\n");
    const hoist = Bun.spawnSync([resolve(TESTRUNNER), "-P", join(proj, "m.test.js"), "--hide-paths"],
      { cwd: proj, stdout: "pipe", stderr: "pipe" });
    const hoistOut = normalizeLineEndings(hoist.stdout.toString() + hoist.stderr.toString());
    expectIn(hoistOut, "  --> m.test.js:1:", "a nested vi.mock's warning");
    // the progress line echoes the input as given; the warning's own lines name it as diagnostics do
    const warning = hoistOut.split("\n").filter((line) => line.startsWith("Warning:") || line.startsWith("  --> ")).join("\n");
    for (const base of [tmp, realTmp]) expectNot(warning, base, "no absolute path in a vi.mock warning");

    // GocciaBenchmarkRunner: a file that throws, by absolute path, in its JSON report.
    writeFileSync(join(proj, "b.bench.js"), "throw new Error(\"bench\");\n");
    const benchJson = Bun.spawnSync([resolve(BENCHRUNNER), join(proj, "b.bench.js"), "--hide-paths", "--format=json"],
      { cwd: proj, stdout: "pipe", stderr: "pipe" });
    const benchText = benchJson.stdout.toString();
    if (!benchText.includes("b.bench.js") || benchText.includes(tmp) || benchText.includes(realTmp))
      throw new Error(`The benchmark runner's JSON should name b.bench.js relative to the root: ${benchText}`);

    // A stack an import() failure carries, made as text from the module's link error.
    writeFileSync(join(proj, "dyn.mjs"),
      "await import(\"./link.mjs\").catch((e) => console.log(e.stack));\n");
    const dyn = run(["dyn.mjs", "--hide-paths"], proj);
    expectIn(dyn.out, "(link.mjs:1:", "an import() failure's stack");
    for (const base of [tmp, realTmp]) expectNot(dyn.out, base, "no absolute path in an import() failure's stack");

    // Off by default: the real paths.
    const shown = run(["main.mjs", readExt], proj);
    expectIn(shown.out, `${join("src", "lib.mjs")}:1:28)`, "the default frame");
    expectNot(shown.out, "<external>", "the default names no file <external>");
    expectNot(shown.out, "(src/lib.mjs:1:28)", "the default frame is not relative");
  } finally {
    clean(tmp);
  }
});

await section("Runner: --hide-paths also hides paths in messages, suggestions and progress lines...", async () => {
  // proj/goccia.json is the root config; ext/ is outside it. Every runner's output is checked for the temporary
  // directory as the OS spells it and as its real path (/private/var/... on macOS).
  const tmp = makeTmp();
  try {
    const proj = join(tmp, "proj");
    const ext = join(tmp, "ext");
    mkdirSync(join(proj, "src"), { recursive: true });
    mkdirSync(ext, { recursive: true });
    writeFileSync(join(proj, "goccia.json"), "{}\n");
    writeFileSync(join(proj, "src", "data.mjs"), "export const d = 1;\n");
    writeFileSync(join(proj, "here.mjs"), "export const h = 1;\n");
    writeFileSync(join(ext, "x.mjs"), "export const x = 1;\n");
    writeFileSync(join(ext, "ok.mjs"), "console.log(\"ok\");\n");
    writeFileSync(join(proj, "ok.mjs"), "console.log(\"ok\");\n");
    writeFileSync(join(proj, "outside.mjs"), "import { x } from \"../ext/x.mjs\";\nconsole.log(x);\n");
    writeFileSync(join(proj, "computed.mjs"), "const p = \"./src/\" + \"data.mjs\";\nawait import(p);\n");
    writeFileSync(join(proj, "computedRoot.mjs"), "const p = \"./\" + \"here.mjs\";\nawait import(p);\n");
    const spawn = spawnOutput;
    const expectIn = expectIncludes;
    const expectNoPaths = (text: string, label: string) => expectNoDirectory(text, tmp, label);

    // A permission error's Suggestion line: a file outside the root, one inside it, and the root itself.
    const outside = spawn(RUNNER, ["outside.mjs", "--hide-paths"], proj);
    expectIn(outside.out,
      "  Suggestion: the read capability does not cover <external>/x.mjs; grant it with --allow-read=<external>/ext,",
      "a Suggestion for a file outside the root");
    expectNoPaths(outside.out, "a Suggestion for a file outside the root");
    const inside = spawn(RUNNER, ["computed.mjs", "--hide-paths"], proj);
    expectIn(inside.out, "so src/data.mjs needs a read grant: --allow-read=src,", "a Suggestion for a file inside the root");
    expectNoPaths(inside.out, "a Suggestion for a file inside the root");
    const root = spawn(RUNNER, ["computedRoot.mjs", "--hide-paths"], proj);
    expectIn(root.out, "so here.mjs needs a read grant: --allow-read=.,", "a Suggestion that names the root");
    expectNoPaths(root.out, "a Suggestion that names the root");
    // The same Suggestion through an import() rejection the program catches and reports itself.
    writeFileSync(join(proj, "caught.mjs"),
      "try { await import(\"../ext/x.mjs\"); } catch (e) { console.log(e.name, e.message); }\n");
    const caught = spawn(RUNNER, ["caught.mjs", "--hide-paths"], proj);
    expectIn(caught.out, "PermissionDenied read: ../ext/x.mjs", "an import() rejection's message is the specifier");
    expectNoPaths(caught.out, "an import() rejection");

    // Engine messages that name a host file: an absolute specifier that is not there, and a file that cannot be read.
    writeFileSync(join(proj, "absMissing.mjs"), `import ${JSON.stringify(join(proj, "missing.mjs"))};\n`);
    const absMissing = spawn(RUNNER, ["absMissing.mjs", "--hide-paths"], proj);
    expectIn(absMissing.out, "Module not found: \"missing.mjs\"", "an absolute specifier in Module not found");
    expectNoPaths(absMissing.out.replace(/^ +\d+ \|.*$/gm, ""), "an absolute specifier in Module not found");
    writeFileSync(join(proj, "outsideAbs.mjs"), `import ${JSON.stringify(join(ext, "x.mjs"))};\n`);
    const outsideAbs = spawn(RUNNER, ["outsideAbs.mjs", "--hide-paths"], proj);
    expectIn(outsideAbs.out, "PermissionDenied: read: <external>/x.mjs", "an absolute specifier in PermissionDenied");
    expectNoPaths(outsideAbs.out.replace(/^ +\d+ \|.*$/gm, ""), "an absolute specifier in PermissionDenied");
    if (process.platform !== "win32" && process.getuid?.() !== 0) {
      writeFileSync(join(proj, "src", "locked.mjs"), "export const l = 1;\n");
      chmodSync(join(proj, "src", "locked.mjs"), 0o000);
      writeFileSync(join(proj, "locked.mjs"), "import { l } from \"./src/locked.mjs\";\n");
      try {
        const locked = spawn(RUNNER, ["locked.mjs", "--hide-paths"], proj);
        expectIn(locked.out, "Cannot find module 'src/locked.mjs'", "Cannot find module");
        expectNoPaths(locked.out, "Cannot find module");
      } finally {
        chmodSync(join(proj, "src", "locked.mjs"), 0o644);
      }
      // The test runner refuses a snapshot directory that is a link, naming it as diagnostics do.
      mkdirSync(join(ext, "snaps"), { recursive: true });
      symlinkSync(join(ext, "snaps"), join(proj, "__snapshots__"));
      writeFileSync(join(proj, "snap.test.js"), "test(\"s\", () => { expect({ a: 1 }).toMatchSnapshot(); });\n");
      const snap = spawn(TESTRUNNER, ["-P", "snap.test.js", "--hide-paths"], proj);
      expectIn(snap.out, "Refusing to use snapshot directory __snapshots__: it is a symbolic link", "a refused snapshot directory");
      expectNoPaths(snap.out, "a refused snapshot directory");
      rmSync(join(proj, "__snapshots__"));
    }

    // GocciaRunner's Running script line, inside and outside the root, and a path that is not there.
    const okInside = spawn(RUNNER, [join(proj, "ok.mjs"), "--hide-paths"], proj);
    expectIn(okInside.out, "Running script (bytecode): ok.mjs", "the Running script line inside the root");
    expectNoPaths(okInside.out, "the Running script line inside the root");
    const okOutside = spawn(RUNNER, [join(ext, "ok.mjs"), "--hide-paths"], proj);
    expectIn(okOutside.out, "Running script (bytecode): <external>/ok.mjs", "the Running script line outside the root");
    expectNoPaths(okOutside.out, "the Running script line outside the root");
    const missing = spawn(RUNNER, [join(proj, "missing.mjs"), "--hide-paths"], proj);
    expectIn(missing.out, "Path not found: missing.mjs", "a path that is not there");
    expectNoPaths(missing.out, "a path that is not there");
    // An entry that cannot be read as UTF-8, named by its absolute path.
    writeFileSync(join(proj, "latin1.mjs"), Buffer.from([0x63, 0x6f, 0x6e, 0x73, 0x6f, 0x6c, 0x65, 0x2e, 0x6c, 0x6f, 0x67,
      0x28, 0x22, 0xff, 0x22, 0x29, 0x3b, 0x0a]));
    const latin1 = spawn(RUNNER, [join(proj, "latin1.mjs"), "--hide-paths"], proj);
    expectIn(latin1.out, "in file \"latin1.mjs\"", "an entry that is not UTF-8");
    expectNoPaths(latin1.out, "an entry that is not UTF-8");
    const latin1Test = spawn(TESTRUNNER, ["-P", join(proj, "latin1.mjs"), "--hide-paths"], proj);
    expectIn(latin1Test.out, "in file \"latin1.mjs\"", "the test runner's entry that is not UTF-8");
    expectNoPaths(latin1Test.out, "the test runner's entry that is not UTF-8");

    // A typed JSON import that does not parse, by its absolute specifier.
    writeFileSync(join(proj, "bad.json"), "{ \"a\": \n");
    writeFileSync(join(proj, "dataAbs.mjs"),
      `import d from ${JSON.stringify(join(proj, "bad.json"))} with { type: "json" };\n`);
    const dataAbs = spawn(RUNNER, ["dataAbs.mjs", "--hide-paths"], proj);
    expectIn(dataAbs.out, "Failed to parse JSON module \"bad.json\"", "a typed JSON import that does not parse");
    expectNoPaths(dataAbs.out.replace(/^ +\d+ \|.*$/gm, ""), "a typed JSON import that does not parse");

    // A bytecode module that does not load, the source map's line, a --globals file and a --host-environment module
    // that are not there.
    writeFileSync(join(proj, "bad.gbc"), "garbage");
    writeFileSync(join(proj, "gbc.mjs"), "import \"./bad.gbc\";\n");
    const gbc = spawn(RUNNER, ["gbc.mjs", "--hide-paths"], proj);
    expectIn(gbc.out, "Cannot load bytecode module 'bad.gbc'", "a bytecode module that does not load");
    expectNoPaths(gbc.out, "a bytecode module that does not load");
    writeFileSync(join(proj, "j.jsx"), "const x = 1;\nconsole.log(<b>{x}</b>);\n");
    const map = spawn(RUNNER, [join(proj, "j.jsx"), "--source-map", "--hide-paths"], proj);
    expectIn(map.out, "  Source map written to j.jsx.map", "the source map's line");
    expectNoPaths(map.out, "the source map's line");
    const globals = spawn(RUNNER, ["ok.mjs", `--globals=${join(ext, "missing.json")}`, "--hide-paths"], proj);
    expectIn(globals.out, "\"<external>/missing.json\"", "a --globals file that is not there");
    expectNoPaths(globals.out, "a --globals file that is not there");
    const hostEnvironment = spawn(RUNNER, ["ok.mjs", `--host-environment=${join(ext, "nope.js")}`, "--hide-paths"], proj);
    expectIn(hostEnvironment.out, "Module not found: \"<external>/nope.js\"", "a --host-environment module that is not there");
    expectNoPaths(hostEnvironment.out, "a --host-environment module that is not there");

    // The test runner's progress lines, inside and outside the root.
    writeFileSync(join(proj, "a.test.js"), "test(\"a\", () => { expect(1).toBe(1); });\n");
    writeFileSync(join(ext, "e.test.js"), "test(\"e\", () => { expect(1).toBe(1); });\n");
    const progress = spawn(TESTRUNNER, ["-P", "--config=goccia.json", join(proj, "a.test.js"), join(ext, "e.test.js"),
      "--hide-paths"], proj);
    expectIn(progress.out, "] a.test.js", "a progress line inside the root");
    expectIn(progress.out, "] <external>/e.test.js", "a progress line outside the root");
    expectNoPaths(progress.out, "the test runner's progress lines");

    // The bundler's Compiling and Compiled to lines, inside and outside the root.
    const bundled = spawn(BUNDLER, [join(proj, "ok.mjs"), `--output=${join(ext, "ok.gbc")}`, "--hide-paths"], proj);
    expectIn(bundled.out, "Compiling: ok.mjs", "the bundler's input inside the root");
    expectIn(bundled.out, "  Compiled to <external>/ok.gbc", "the bundler's output outside the root");
    expectNoPaths(bundled.out, "the bundler's lines");
    // A bytecode file the bundler refuses, and one the runner cannot open.
    const gbcInput = spawn(BUNDLER, [join(ext, "ok.gbc"), "--hide-paths"], proj);
    expectIn(gbcInput.out, "Cannot compile bytecode file: <external>/ok.gbc", "the bundler's bytecode input");
    expectNoPaths(gbcInput.out, "the bundler's bytecode input");
    if (process.platform !== "win32" && process.getuid?.() !== 0) {
      chmodSync(join(ext, "ok.gbc"), 0o000);
      try {
        const gbcLocked = spawn(RUNNER, [join(ext, "ok.gbc"), "--hide-paths"], proj);
        expectIn(gbcLocked.out, "\"<external>/ok.gbc\"", "a bytecode file the runner cannot open");
        expectNoPaths(gbcLocked.out, "a bytecode file the runner cannot open");
      } finally {
        chmodSync(join(ext, "ok.gbc"), 0o644);
      }
    }

    // The benchmark runner's Path not found line.
    const bench = spawn(BENCHRUNNER, [join(proj, "nope.bench.js"), "--hide-paths"], proj);
    expectIn(bench.out, "Path not found: nope.bench.js", "the benchmark runner's Path not found");
    expectNoPaths(bench.out, "the benchmark runner's Path not found");

    // The REPL: an import() refused from it.
    const repl = Bun.spawnSync([resolve(REPL), "--hide-paths"], {
      cwd: proj, stdin: Buffer.from("import(\"../ext/x.mjs\")\n"), stdout: "pipe", stderr: "pipe",
    });
    const replOut = normalizeLineEndings(repl.stdout.toString() + repl.stderr.toString());
    expectIn(replOut, "does not cover <external>/x.mjs; grant it with --allow-read=<external>/ext,", "the REPL's Suggestion");
    expectNoPaths(replOut, "the REPL's Suggestion");

    // Off by default: the Suggestion names the full path (spelled as the host spells it: its real path on macOS, its
    // long name on Windows, so only its end is compared).
    const shown = spawn(RUNNER, ["outside.mjs"], proj);
    expectIn(shown.out, `${sep}ext, or "allow-read"`, "the default Suggestion");
    expectExcludes(shown.out, "<external>", "the default Suggestion");
    if (!/--allow-read=(\/|[A-Za-z]:\\)/.test(shown.out))
      throw new Error(`The default Suggestion should name an absolute directory:\n${shown.out}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner: --hide-paths resolves per file: the command line, then the file's nearest config, then the root config...", async () => {
  // ADR 0229: "hide-paths" resolves as every option does. The root files are shown relative to stays the root config's
  // directory (else the working directory); lines that belong to no single file follow the command line and the root
  // config.
  const tmp = makeTmp();
  try {
    // the temporary directory as the OS spells it and as its real path (/private/var/... on macOS, the long name for
    // an 8.3 short name on Windows)
    const spellings = [...new Set([tmp, realpathSync(tmp), realpathSync.native(tmp)])];
    const proj = join(tmp, "proj");
    mkdirSync(join(proj, "sub"), { recursive: true });
    writeFileSync(join(proj, "throws.mjs"), "throw new Error(\"top\");\n");
    writeFileSync(join(proj, "sub", "throws.mjs"), "throw new Error(\"nested\");\n");
    writeFileSync(join(proj, "a.test.js"), "test(\"a\", () => { throw new Error(\"a\"); });\n");
    writeFileSync(join(proj, "b.test.js"), "test(\"b\", () => { throw new Error(\"b\"); });\n");
    writeFileSync(join(proj, "sub", "n.test.js"), "test(\"n\", () => { throw new Error(\"nested\"); });\n");
    const spawn = (binary: string, args: string[]) => spawnOutput(binary, args, proj).out;
    const expectIn = expectIncludes;
    const hasPath = (text: string) => spellings.some((dir) => text.includes(dir));
    const expectNoPath = (text: string, label: string) => {
      if (hasPath(text)) throw new Error(`${label}: no absolute path expected:\n${text}`);
    };
    const expectPath = (text: string, label: string) => {
      if (!hasPath(text)) throw new Error(`${label}: an absolute path expected:\n${text}`);
    };

    // GocciaTestRunner given several files and no --config applies no root config: each file's nearest config,
    // which sets "hide-paths": true, hides its paths, with no warning.
    writeFileSync(join(proj, "goccia.json"), "{ \"hide-paths\": true }\n");
    const several = spawn(TESTRUNNER, ["-P", join(proj, "a.test.js"), join(proj, "b.test.js")]);
    expectIn(several, "[1/2] a.test.js", "several test files without --config: a's progress line");
    expectIn(several, "[2/2] b.test.js", "several test files without --config: b's progress line");
    expectIn(several, "(a.test.js:1:", "several test files without --config: a's stack frame");
    expectIn(several, "(b.test.js:1:", "several test files without --config: b's stack frame");
    expectNoPath(several, "several test files without --config");
    expectExcludes(several, "Warning", "several test files without --config");
    const severalJson = spawn(TESTRUNNER, ["-P", join(proj, "a.test.js"), join(proj, "b.test.js"), "--output=json"]);
    expectIn(severalJson, "\"a.test.js\"", "several test files without --config: a's JSON file name");
    expectNoPath(severalJson, "several test files without --config, JSON");

    // A nested config's false turns it off for its own files and leaves the root config's true for the others,
    // with no warning.
    writeFileSync(join(proj, "sub", "goccia.json"), "{ \"hide-paths\": false }\n");
    const nestedOff = spawn(RUNNER, ["--config=goccia.json", join(proj, "sub", "throws.mjs")]);
    expectPath(nestedOff, "a nested config's false");
    expectIn(nestedOff, `${sep}sub${sep}throws.mjs:1:7`, "a nested config's false: the full path");
    expectExcludes(nestedOff, "hide-paths", "a nested config's false");
    const rootOn = spawn(RUNNER, ["--config=goccia.json", join(proj, "throws.mjs")]);
    expectIn(rootOn, "  --> throws.mjs:1:7", "the root config's true for a file it governs");
    expectNoPath(rootOn, "the root config's true for a file it governs");
    const testMixed = spawn(TESTRUNNER, ["-P", "a.test.js", join(proj, "sub", "n.test.js"), "--config=goccia.json"]);
    expectIn(testMixed, "[1/2] a.test.js", "the root config's file in a mixed test run");
    expectIn(testMixed, "(a.test.js:1:", "the root config's file's frame in a mixed test run");
    expectIn(testMixed, `[2/2] ${join(proj, "sub", "n.test.js")}`, "the nested config's file in a mixed test run");
    expectIn(testMixed, `${sep}sub${sep}n.test.js:1:`, "the nested config's file's frame in a mixed test run");
    expectExcludes(testMixed, "hide-paths", "a mixed test run");
    // GocciaRunner's JSON report names the nested config's file in full and the root config's file relatively.
    const jsonOff = spawn(RUNNER, ["--config=goccia.json", join(proj, "sub", "throws.mjs"), "--output=json"]);
    expectIn(jsonOff, JSON.stringify(join(proj, "sub", "throws.mjs")).slice(1, -1), "a nested config's false in JSON");
    const jsonOn = spawn(RUNNER, ["--config=goccia.json", join(proj, "throws.mjs"), "--output=json"]);
    expectIn(jsonOn, "\"fileName\":\"throws.mjs\"", "the root config's true in JSON");
    expectNoPath(jsonOn, "the root config's true in JSON");
    // The bundler's lines about one input follow that input's config.
    const bundleOff = spawn(BUNDLER, ["--config=goccia.json", join(proj, "sub", "throws.mjs")]);
    expectIn(bundleOff, `Compiling: ${join(proj, "sub", "throws.mjs")}`, "a nested config's false in the bundler");
    const bundleOn = spawn(BUNDLER, ["--config=goccia.json", join(proj, "throws.mjs")]);
    expectIn(bundleOn, "Compiling: throws.mjs", "the root config's true in the bundler");
    expectIn(bundleOn, "Compiled to throws.gbc", "the root config's true for the bundler's output");
    expectNoPath(bundleOn, "the root config's true in the bundler");

    // The command line turns it on over both a root config's and a nested config's false.
    writeFileSync(join(proj, "goccia.json"), "{ \"hide-paths\": false }\n");
    const cliOn = spawn(RUNNER, ["--config=goccia.json", join(proj, "sub", "throws.mjs"), "--hide-paths"]);
    expectIn(cliOn, "  --> sub/throws.mjs:1:7", "--hide-paths over a nested config's false");
    expectNoPath(cliOn, "--hide-paths over a nested config's false");
    const cliTest = spawn(TESTRUNNER, ["-P", join(proj, "a.test.js"), join(proj, "sub", "n.test.js"), "--hide-paths"]);
    expectIn(cliTest, "[2/2] sub/n.test.js", "--hide-paths over the test runner's nested config");
    expectNoPath(cliTest, "--hide-paths over the test runner's configs");

    // A nested config's true turns it on for its own files, relative to the root config's directory (a nested
    // config does not move the root), while a line that belongs to no single file (a config's warning) follows
    // the command line and the root config, which leave it off.
    writeFileSync(join(proj, "sub", "goccia.json"), "{ \"hide-paths\": true, \"sandbox\": {} }\n");
    const nestedOn = spawn(RUNNER, ["--config=goccia.json", join(proj, "sub", "throws.mjs")]);
    expectIn(nestedOn, "  --> sub/throws.mjs:1:7", "a nested config's true, relative to the root config's directory");
    expectIn(nestedOn, `${sep}sub${sep}goccia.json declares a "sandbox" section`,
      "the nested config's warning follows the root config");
    const topOff = spawn(RUNNER, ["--config=goccia.json", join(proj, "throws.mjs")]);
    expectIn(topOff, `${sep}throws.mjs:1:7`, "the root config's false for its own file");
    expectPath(topOff, "the root config's false for its own file");
    // A host file the nested config's file loads is named as that file's lines name it.
    const hostEnvironment = spawn(RUNNER,
      ["--config=goccia.json", join(proj, "sub", "throws.mjs"), `--host-environment=${join(tmp, "nope.js")}`]);
    expectIn(hostEnvironment, "Module not found: \"<external>/nope.js\"", "a nested config's true for a host file");
    // An input that is not there belongs to no file: it follows the root config's false.
    const missing = spawn(RUNNER, ["--config=goccia.json", join(proj, "sub", "missing.mjs")]);
    expectIn(missing, `Path not found: ${join(proj, "sub", "missing.mjs")}`, "a missing input follows the root config");

    // An inline snapshot that cannot be written back fails the file its message names, under --hide-paths too
    // (#2497): the message names the file hidden, and the failure is still that file's.
    if (process.platform !== "win32" && process.getuid?.() !== 0) {
      const inline = join(proj, "inline.test.js");
      writeFileSync(inline, "test(\"s\", () => { expect(\"hi\").toMatchInlineSnapshot(); });\n");
      chmodSync(inline, 0o444);
      try {
        // --update-snapshots writes it in CI too, where a new snapshot is otherwise not written
        const writeBack = spawn(TESTRUNNER, ["-P", inline, "--hide-paths", "--update-snapshots", "--output=json"]);
        expectIn(writeBack, "\"failedTests\": [\"Snapshot finalization failed:",
          "a write-back failure under --hide-paths is the file's");
        expectIn(writeBack, "\\\"inline.test.js\\\"", "a write-back failure names the file hidden");
        expectNoPath(writeBack, "a write-back failure under --hide-paths");
      } finally {
        chmodSync(inline, 0o644);
      }
    }
  } finally {
    clean(tmp);
  }
});

// ============================================================================
// --allow-net option
// ============================================================================

await section("Loader: --allow-net blocks unlisted host...", async () => {
  const tmp = makeTmp();
  try {
    const audit = join(tmp, "blocked-fetch-audit.jsonl");
    const res = await $`echo 'fetch("http://user:password@blocked.test/private?token=secret");' | ${RUNNER} --allow-net=example.com --audit-log=${audit} 2>&1`.nothrow();
    if (res.exitCode === 0) throw new Error("Fetch to unlisted host should fail");
    if (!res.text().includes("blocked.test")) throw new Error(`Error should mention blocked host, got: ${res.text()}`);
    const { events } = readCapabilityEvents(audit);
    if (events.length !== 1 ||
        events[0].kind !== "net.fetch" ||
        events[0].decision !== "deny" ||
        events[0].subject !== "blocked.test" ||
        JSON.stringify(events).includes("password") ||
        JSON.stringify(events).includes("token=secret"))
      throw new Error(`Blocked fetch audit event mismatch: ${JSON.stringify(events)}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: a denied non-ASCII fetch host is audited and refused whole, in its ToASCII form...", async () => {
  const tmp = makeTmp();
  try {
    // a character above U+007F once ended the authority, so the capability judged and audited "ex". The host is
    // judged in its UTS #46 ToASCII form (ADR 0221); one ToASCII refuses, here a zero width joiner out of its context,
    // keeps its spelling
    const hosts: Array<[string, string]> = [
      ["ex\u00e4mple.test", "xn--exmple-cua.test"],
      ["ex\u0100mple.test", "xn--exmple-4za.test"],
      ["\u65e5\u672c.test", "xn--wgv71a.test"],
      ["ex\u200dmple.test", "ex\u200dmple.test"],
    ];
    for (const [written, host] of hosts) {
      const audit = join(tmp, `non-ascii-${[...written].map((c) => c.codePointAt(0)).join("-")}.jsonl`);
      // the denial's text is written in the locale's encoding: pin UTF-8 so the check reads the host as it is
      const res = await $`echo ${`fetch("http://${written}/a");`} | ${RUNNER} --allow-net=example.test --audit-log=${audit} 2>&1`
        .env({ ...process.env, LC_ALL: "C.UTF-8" }).nothrow();
      if (res.exitCode === 0) throw new Error(`Fetch to ${written} should fail`);
      if (!res.text().includes(`PermissionDenied: net: ${host}`))
        throw new Error(`The denial should name the whole host ${host}, got: ${res.text()}`);
      const { events } = readCapabilityEvents(audit);
      if (events.length !== 1 || events[0].decision !== "deny" || events[0].subject !== host)
        throw new Error(`The denial of ${host} should be audited for the whole host: ${JSON.stringify(events)}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: a denied fetch host is audited with the reason it was refused...", async () => {
  const tmp = makeTmp();
  try {
    const cases: Array<[string, string]> = [
      ["http://blocked.test/", "the net capability does not allow this host"],
      ["http://example.com:8080/", "the net capability does not allow port 8080 of this host"],
    ];
    for (const [url, reason] of cases) {
      const audit = join(tmp, `reason-${cases.findIndex(([u]) => u === url)}.jsonl`);
      await $`echo ${`fetch("${url}");`} | ${RUNNER} --allow-net=example.com:80 --audit-log=${audit} 2>&1`.nothrow();
      const { events } = readCapabilityEvents(audit);
      if (events.length !== 1 || events[0].decision !== "deny" || events[0].reason !== reason)
        throw new Error(`Denied ${url} should be audited as "${reason}": ${JSON.stringify(events)}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: no --allow-net blocks all fetch...", async () => {
  const res = await $`echo 'fetch("http://example.com");' | ${RUNNER} 2>&1`.nothrow();
  if (res.exitCode === 0) throw new Error("Fetch without --allow-net should fail");
  // The denial names the capability and the host; the host-side suggestion
  // names the option that grants it.
  if (!res.text().includes("PermissionDenied: net: example.com"))
    throw new Error(`Error should be a net PermissionDenied, got: ${res.text()}`);
  if (!res.text().includes("--allow-net"))
    throw new Error(`Suggestion should name --allow-net, got: ${res.text()}`);
  if (res.text().includes("--allowed-host") || res.text().includes("allowed-hosts"))
    throw new Error(`Suggestion should not name the removed --allowed-host, got: ${res.text()}`);
});

await section("Loader: read denials report one suggestion and location...", async () => {
  const tmp = makeTmp();
  try {
    const proj = join(tmp, "proj");
    mkdirSync(proj, { recursive: true });
    const outside = join(tmp, "outside.js");
    writeFileSync(outside, 'export const secret = "HOST-FILE-READ";\n');
    writeFileSync(join(proj, "static.mjs"),
      'import { secret } from "../outside.js";\nconsole.log(secret);\n');
    writeFileSync(join(proj, "dynamic.mjs"),
      'const name = "../outside" + ".js";\nconst m = await import(name);\nconsole.log(m.secret);\n');
    // The suggestion names the canonical path the read capability judges:
    // symlinks resolved and, on Windows, 8.3 short names (RUNNER~1) expanded.
    // realpathSync.native computes the same; plain realpathSync keeps the
    // short spelling the temporary directory was handed out with.
    const suggestion = `Suggestion: a read deny (--deny-read or "deny-read" in goccia.json) covers ${realpathSync.native(outside)}`;
    for (const file of ["static.mjs", "dynamic.mjs"]) {
      const proc = Bun.spawnSync(
        [resolve(RUNNER), join(proj, file), "--deny-read"],
        { stdout: "pipe", stderr: "pipe", cwd: tmp },
      );
      const text = normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString())
        .split("\n")
        .filter((line) => !line.includes("Running script") && !line.includes("Lex:"))
        .join("\n");
      if (proc.exitCode === 0 || text.includes("HOST-FILE-READ"))
        throw new Error(`${file} should be refused: ${text}`);
      // The guest-visible message names only the specifier; the host-side
      // suggestion names the canonical path.
      if (!text.includes("PermissionDenied: read: ../outside.js") || !text.includes(suggestion))
        throw new Error(`${file} should report the denial with its suggestion: ${text}`);
      // A dynamic import is located at its import() call.
      if (file === "dynamic.mjs" && !text.includes(`${join(proj, file)}:2:`))
        throw new Error(`The dynamic import denial should point at its import() call: ${text}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: a static-import denial is located at the declaration...", async () => {
  const tmp = makeTmp();
  try {
    const proj = join(tmp, "proj");
    mkdirSync(proj, { recursive: true });
    writeFileSync(join(tmp, "outside.js"), "export const o = 1;\n");
    // A script entry (.js) and a module entry (.mjs) take different paths
    // through the engine; both must locate the denial at the declaration.
    for (const name of ["static.js", "static.mjs"]) {
      const file = join(proj, name);
      writeFileSync(file, 'const x = 1;\nimport { o } from "../outside.js";\nconsole.log(o);\n');
      const proc = Bun.spawnSync(
        [resolve(RUNNER), file],
        { stdout: "pipe", stderr: "pipe", cwd: tmp },
      );
      const text = normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString());
      const location = text.split("\n").find((line) => line.includes("--> "));
      if (proc.exitCode === 0 || !text.includes("PermissionDenied: read: ../outside.js") || !location)
        throw new Error(`${name} static-import denial should be located: ${text}`);
      if (location.trim() !== `--> ${file}:2:1`)
        throw new Error(`${name} static-import denial should be located at the declaration, got: ${location.trim()}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: a fetch() denial is located at the call...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "denied-fetch.js");
    writeFileSync(file, 'const x = 1;\n  globalThis.result = fetch("http://example.com/");\n');
    const proc = Bun.spawnSync([resolve(RUNNER), file], {
      stdout: "pipe",
      stderr: "pipe",
      cwd: tmp,
    });
    const text = normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString());
    const location = text.split("\n").find((line) => line.includes("--> "));
    if (proc.exitCode === 0 || !text.includes("PermissionDenied: net: example.com") || !location)
      throw new Error(`fetch denial should be located: ${text}`);
    // ADR 0014: the call expression's own position, as import() uses: the
    // callee's name, where V8 locates the call (ADR 0135).
    if (location.trim() !== `--> ${file}:2:23`)
      throw new Error(`fetch denial should be located at the call, got: ${location.trim()}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --allow-net multiple hosts...", async () => {
  // Both hosts in the list; blocked.test is not
  // The comma list and the repeated flag are two spellings of the same grant.
  for (const args of [["--allow-net=example.com,other.com"], ["--allow-net=example.com", "--allow-net=other.com"]]) {
    const res = await $`echo 'fetch("http://blocked.test");' | ${RUNNER} ${args} 2>&1`.nothrow();
    if (res.exitCode === 0) throw new Error(`Fetch to unlisted host should fail with ${args.join(" ")}`);
    if (!res.text().includes("PermissionDenied: net: blocked.test"))
      throw new Error(`Error should be a net PermissionDenied naming the blocked host, got: ${res.text()}`);
  }
});

await section("Loader: local fetch smoke with --allow-net...", () => withFetchTestServer(async (baseUrl) => {
  const tmp = makeTmp();
  const audit = join(tmp, "fetch-audit.jsonl");
  try {
    const { exitCode, json, stderr } = await runLoaderJsonAsync(
      `const response = await fetch("${baseUrl}/", { method: "HEAD" });\nresponse.status;\n`,
      ["--compat-asi", "--allow-net=127.0.0.1", `--audit-log=${audit}`],
      { timeout: 10_000 },
    );
    if (exitCode !== 0) throw new Error(`Local fetch should exit 0, got ${exitCode}: ${stderr}`);
    if (json.ok !== true) throw new Error(`Local fetch JSON ok should be true, got ${json.ok}`);
    if (json.files?.[0]?.result !== 200) throw new Error(`Local fetch status should be 200, got ${json.files?.[0]?.result}`);
    const { events } = readCapabilityEvents(audit);
    // The name is checked before dispatch; the resolved address is checked
    // again by the request itself.
    if (events.length !== 3 ||
        events[0].kind !== "net.fetch" ||
        events[0].decision !== "allow" ||
        events[0].subject !== "127.0.0.1" ||
        events[1].kind !== "net.dispatch" ||
        events[1].decision !== "allow" ||
        events[2].kind !== "net.fetch" ||
        events[2].decision !== "allow" ||
        events[2].subject !== "127.0.0.1")
      throw new Error(`Local fetch audit events mismatch: ${JSON.stringify(events)}`);
  } finally {
    clean(tmp);
  }
}));

// An aborted or discarded request records its own net.fetch event (docs/capability-audit.md): allow, the request's
// host, and a reason starting "abandoned:", so the log never stops at its net.dispatch. A decision the worker reports
// while the engine still runs follows it.
function checkAbandonedAudit(label: string, events: any[]): void {
  if (events.length < 3 ||
      events[0].kind !== "net.fetch" || events[0].decision !== "allow" || events[0].subject !== "127.0.0.1" ||
      events[1].kind !== "net.dispatch" ||
      events[2].kind !== "net.fetch" || events[2].decision !== "allow" || events[2].subject !== "127.0.0.1" ||
      typeof events[2].reason !== "string" || !events[2].reason.startsWith("abandoned:"))
    throw new Error(`${label}: the log should go on from net.dispatch to an abandoned net.fetch: ${JSON.stringify(events)}`);
  for (const event of events.slice(3))
    if (event.kind !== "net.fetch" || event.subject !== "127.0.0.1" || String(event.reason).startsWith("abandoned:"))
      throw new Error(`${label}: only the request's own decisions may follow its abandoned event: ${JSON.stringify(events)}`);
}

await section("Loader: an aborted fetch records an abandoned audit event...", () => withFetchTestServer(async (baseUrl) => {
  const tmp = makeTmp();
  const audit = join(tmp, "aborted-audit.jsonl");
  try {
    const { exitCode, json, stderr } = await runLoaderJsonAsync(
      `const c = new AbortController();\n` +
      `const p = fetch("${baseUrl}/sleep/300/aborted", { signal: c.signal });\n` +
      `c.abort();\n` +
      `let name = "";\ntry { await p; } catch (e) { name = e.name; }\nname;\n`,
      ["--compat-asi", "--allow-net=127.0.0.1", `--audit-log=${audit}`],
      { timeout: 10_000 },
    );
    if (exitCode !== 0 || json.files?.[0]?.result !== "AbortError")
      throw new Error(`An aborted fetch should reject with AbortError, got ${exitCode} ${JSON.stringify(json.files?.[0]?.result)}: ${stderr}`);
    checkAbandonedAudit("Aborted fetch", readCapabilityEvents(audit).events);
  } finally {
    clean(tmp);
  }
}));

await section("Loader: an aborted fetch's worker reports its address decision after the abandoned event...", () => withFetchTestServer(async (baseUrl) => {
  const tmp = makeTmp();
  const audit = join(tmp, "aborted-hops-audit.jsonl");
  try {
    // the fixture answers at once: line 2's worker connects (its resolved-address decision is made) and finishes
    // during line 3's busy wait, which runs no pump, so line 4's abort cancels a request whose worker is done. Line
    // 6's fetch pumps again while the engine runs, and the finished worker's decision follows the abandoned event
    const { exitCode, json, stderr } = await runLoaderJsonAsync(
      `const c = new AbortController();\n` +
      `const p = fetch("${baseUrl}/aborted-hops", { signal: c.signal });\n` +
      `const t0 = Date.now(); for (const _ of Array(1e9).keys()) { if (Date.now() - t0 >= 300) break; }\n` +
      `c.abort();\n` +
      `let name = "";\ntry { await p; } catch (e) { name = e.name; }\n` +
      `await fetch("${baseUrl}/after-abort");\nname;\n`,
      ["--compat-asi", "--allow-net=127.0.0.1", `--audit-log=${audit}`],
      { timeout: 15_000 },
    );
    if (exitCode !== 0 || json.files?.[0]?.result !== "AbortError")
      throw new Error(`An aborted fetch should reject with AbortError, got ${exitCode} ${JSON.stringify(json.files?.[0]?.result)}: ${stderr} ${JSON.stringify(json.error ?? json.files?.[0]?.error)}`);
    // the aborted request's own events, by its fetch() call's line
    const events = readCapabilityEvents(audit).events.filter((event) => event.source?.line === 2);
    checkAbandonedAudit("Aborted fetch whose worker had finished", events);
    if (events.length !== 4 || events[3].kind !== "net.fetch" || events[3].decision !== "allow")
      throw new Error(`The worker's address decision should follow the abandoned event: ${JSON.stringify(events)}`);
  } finally {
    clean(tmp);
  }
}));

await section("Loader: a fetch a failed run discards records an abandoned audit event...", () => withFetchTestServer(async (baseUrl) => {
  const tmp = makeTmp();
  const audit = join(tmp, "discarded-audit.jsonl");
  try {
    const { exitCode, stderr } = await runLoaderJsonAsync(
      `fetch("${baseUrl}/sleep/2000/discarded");\nthrow new Error("the run fails with the request in flight");\n`,
      ["--compat-asi", "--allow-net=127.0.0.1", `--audit-log=${audit}`],
      { timeout: 10_000 },
    );
    if (exitCode !== 1) throw new Error(`The failing run should exit 1, got ${exitCode}: ${stderr}`);
    checkAbandonedAudit("Discarded fetch", readCapabilityEvents(audit).events);
  } finally {
    clean(tmp);
  }
}));

await section("TestRunner: a fetch a timed-out test drops records an abandoned audit event...", () => withFetchTestServer(async (baseUrl) => {
  const tmp = makeTmp();
  const audit = join(tmp, "dropped-audit.jsonl");
  try {
    const file = join(tmp, "dropped.test.js");
    // afterEach aborts the dropped request's signal: the request was let go of once, so it records one event
    writeFileSync(file,
      `const c = new AbortController();\n` +
      `afterEach(() => c.abort());\n` +
      `test("waits past its timeout", async () => { await fetch("${baseUrl}/sleep/3000/dropped", { signal: c.signal }); });\n`);
    const proc = Bun.spawnSync(
      [TESTRUNNER, file, "--no-progress", "--test-timeout=200", "--allow-net=127.0.0.1", `--audit-log=${audit}`],
      { stdout: "pipe", stderr: "pipe", timeout: 30_000 },
    );
    const output = proc.stdout.toString() + proc.stderr.toString();
    if (!output.includes("TIMEOUT") && !/timed out/i.test(output))
      throw new Error(`The test should time out: ${output}`);
    // the test runner's log has no capabilities.effective line, so its events are read as they are
    const events = readJsonLines(audit).filter((event) => event.kind !== "capabilities.effective");
    checkAbandonedAudit("Dropped fetch", events);
    if (events.filter((event) => String(event.reason).startsWith("abandoned:")).length !== 1)
      throw new Error(`A dropped request whose signal then aborts should record one abandoned event: ${JSON.stringify(events)}`);
  } finally {
    clean(tmp);
  }
}));

await section("Loader: fetch re-checks the net capability on every redirect hop...", async () => {
  // The first hop names an allowed address; the redirect names a host the
  // capability does not allow, so the request is refused mid-flight.
  const tmp = makeTmp();
  const audit = join(tmp, "redirect-audit.jsonl");
  let server: ReturnType<typeof Bun.serve> | undefined;
  try {
    server = Bun.serve({
      hostname: "127.0.0.1",
      port: 0,
      fetch(request) {
        const url = new URL(request.url);
        if (url.pathname === "/redirect")
          return new Response(null, {
            status: 302,
            headers: { location: `http://localhost:${url.port}/final` },
          });
        return new Response("final", { status: 200 });
      },
    });
    const { exitCode, json, stderr } = await runLoaderJsonAsync(
      [
        "globalThis.outcome = \"pending\";",
        `await fetch("http://127.0.0.1:${server.port}/redirect").then(`,
        "  () => { globalThis.outcome = \"followed\"; },",
        "  (e) => { globalThis.outcome = e.name + \"|\" + e.message; });",
        "globalThis.outcome;",
        "",
      ].join("\n"),
      ["--compat-asi", "--allow-net=127.0.0.1", `--audit-log=${audit}`],
      { timeout: 10_000 },
    );
    if (exitCode !== 0) throw new Error(`Redirect run should exit 0, got ${exitCode}: ${stderr}`);
    const outcome = json.files?.[0]?.result;
    if (outcome !== `PermissionDenied|net: localhost:${server.port}`)
      throw new Error(`Redirect to a denied host should reject with PermissionDenied, got ${outcome}`);
    const { events } = readCapabilityEvents(audit);
    if (!events.some((event) =>
      event.kind === "net.fetch" && event.decision === "deny" && event.subject === "localhost"))
      throw new Error(`The refused redirect hop should be audited: ${JSON.stringify(events)}`);
  } finally {
    server?.stop(true);
    clean(tmp);
  }
});

await section("Loader: a redirect to a non-ASCII host is checked in its ToASCII form against Unicode net scopes...", async () => {
  // The Location names b\u00fccher.invalid percent-encoded (a header value is bytes). The hop is checked as
  // xn--bcher-kva.invalid (ADR 0221): a Unicode deny refuses it, and a Unicode allow lets it reach name resolution,
  // which an .invalid name never passes.
  const tmp = makeTmp();
  const audit = join(tmp, "idna-redirect-audit.jsonl");
  let server: ReturnType<typeof Bun.serve> | undefined;
  try {
    server = Bun.serve({
      hostname: "127.0.0.1",
      port: 0,
      fetch: () => new Response(null, { status: 302, headers: { location: "http://b%C3%BCcher.invalid/final" } }),
    });
    const script = [
      "globalThis.outcome = \"pending\";",
      `await fetch("http://127.0.0.1:${server.port}/redirect").then(`,
      "  () => { globalThis.outcome = \"followed\"; },",
      "  (e) => { globalThis.outcome = e.name + \"|\" + e.message; });",
      "globalThis.outcome;",
      "",
    ].join("\n");
    const denied = await runLoaderJsonAsync(script,
      ["--compat-asi", "--allow-net=127.0.0.1,*.invalid", "--deny-net=b\u00fccher.invalid", `--audit-log=${audit}`],
      { timeout: 10_000 });
    if (denied.exitCode !== 0) throw new Error(`Denied redirect run should exit 0, got ${denied.exitCode}: ${denied.stderr}`);
    if (denied.json.files?.[0]?.result !== "PermissionDenied|net: xn--bcher-kva.invalid")
      throw new Error(`A Unicode deny should refuse the hop's ASCII form, got ${denied.json.files?.[0]?.result}`);
    const { events } = readCapabilityEvents(audit);
    if (!events.some((event) =>
      event.kind === "net.fetch" && event.decision === "deny" && event.subject === "xn--bcher-kva.invalid"))
      throw new Error(`The refused hop should be audited in its ASCII form: ${JSON.stringify(events)}`);
    const allowed = await runLoaderJsonAsync(script,
      ["--compat-asi", "--allow-net=127.0.0.1,b\u00fccher.invalid"], { timeout: 10_000 });
    if (allowed.exitCode !== 0) throw new Error(`Allowed redirect run should exit 0, got ${allowed.exitCode}: ${allowed.stderr}`);
    const result = String(allowed.json.files?.[0]?.result);
    if (!result.startsWith("TypeError|Failed to resolve host: xn--bcher-kva.invalid"))
      throw new Error(`A Unicode allow should let the hop's ASCII form reach name resolution, got ${result}`);
  } finally {
    server?.stop(true);
    clean(tmp);
  }
});

// The first HTTPS handshake in a process loads OpenSSL on a fetch worker
// thread. FPC 3.2.2's loader is not safe when several workers reach it at once:
// the losers reported "HTTPS requires OpenSSL but it could not be loaded" for
// a library that had just loaded (#1676). Only the Linux OpenSSL backend loads
// lazily; macOS and Windows link their TLS stacks and would not trust a
// self-signed fixture anyway. Every run is a fresh process, because only the
// first batch races, and several runs make a regression all but certain to
// show: before the fix about half of all fresh processes lost requests.
await section("Loader: concurrent HTTPS fetches in a fresh process all load OpenSSL...", async () => {
  if (process.platform !== "linux") {
    console.log("  skipped: the lazily loaded OpenSSL backend is Linux-only");
    return;
  }
  const tmp = makeTmp();
  const certFile = join(tmp, "cert.pem");
  const keyFile = join(tmp, "key.pem");
  const generated = Bun.spawnSync(
    [
      "openssl", "req", "-x509", "-newkey", "rsa:2048", "-nodes",
      "-keyout", keyFile, "-out", certFile, "-days", "1",
      "-subj", "/CN=localhost", "-addext", "subjectAltName=DNS:localhost",
    ],
    { stdout: "pipe", stderr: "pipe" },
  );
  if (generated.exitCode !== 0) {
    clean(tmp);
    throw new Error(`openssl could not create the HTTPS fixture certificate: ${generated.stderr.toString()}`);
  }
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    tls: { cert: readFileSync(certFile, "utf-8"), key: readFileSync(keyFile, "utf-8") },
    fetch() {
      return new Response("ok", { status: 200 });
    },
  });
  const requestCount = 16;
  const runs = 10;
  const script = join(tmp, "concurrent-https.js");
  writeFileSync(
    script,
    [
      `const urls = Array.from({ length: ${requestCount} }, (_, i) => "https://localhost:${server.port}/?" + i);`,
      "const results = await Promise.allSettled(urls.map((url) => fetch(url).then((response) => response.status)));",
      "console.log(results.map((r) => r.status === 'fulfilled' ? String(r.value) : 'rejected: ' + r.reason.message).join('\\n'));",
      "",
    ].join("\n"),
  );
  try {
    for (let run = 1; run <= runs; run++) {
      // Async spawn: the fixture server answers on this process's event loop.
      const proc = Bun.spawn(
        [RUNNER, "--source-type=module", "--allow-net=localhost,private", "--timeout=20000", script],
        // OpenSSL's default verify paths honour SSL_CERT_FILE, so the
        // runner's ordinary certificate verification trusts the fixture.
        { stdout: "pipe", stderr: "pipe", env: { ...process.env, SSL_CERT_FILE: certFile } },
      );
      const [exitCode, stdout, stderr] = await Promise.all([
        proc.exited,
        new Response(proc.stdout).text(),
        new Response(proc.stderr).text(),
      ]);
      const lines = normalizeLineEndings(stdout).split("\n").filter((line) => /^(\d{3}|rejected: )/.test(line));
      const failures = lines.filter((line) => line !== "200");
      if (exitCode !== 0 || lines.length !== requestCount || failures.length > 0)
        throw new Error(
          `Run ${run}/${runs}: all ${requestCount} concurrent HTTPS fetches should return 200 ` +
            `(exit ${exitCode}, ${failures.length} failed):\n${stdout}${stderr}`,
        );
    }
  } finally {
    server.stop(true);
    clean(tmp);
  }
});

// ============================================================================
// --multifile (all runners)
// ============================================================================

await section("Loader: --multifile splits a single file into N section results...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "multifile-loader.js");
    writeFileSync(
      file,
      'console.log("section A:", 1 + 1);\n' +
      "---\n" +
      'console.log("section B:", 2 + 2);\n' +
      "---\n" +
      'console.log("section C:", 3 + 3);\n',
    );
    const proc = Bun.spawnSync([RUNNER, "--multifile", "--output=json", file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Loader --multifile should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const json = JSON.parse(proc.stdout.toString());
    if (!Array.isArray(json.files) || json.files.length !== 3)
      throw new Error(`Loader --multifile should produce 3 file entries, got ${json.files?.length}`);
    for (let i = 0; i < 3; i++) {
      const expected = `${file.replace(/\.js$/, "")}[part${i + 1}].js`;
      if (json.files[i].fileName !== expected)
        throw new Error(`Loader --multifile file ${i} fileName mismatch: expected ${expected}, got ${json.files[i].fileName}`);
      if (json.files[i].ok !== true)
        throw new Error(`Loader --multifile section ${i + 1} should succeed`);
    }
    if (!json.stdout.includes("section A: 2") || !json.stdout.includes("section C: 6"))
      throw new Error(`Loader --multifile stdout missing section output: ${json.stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --multifile on stdin produces <stdin>[partN] entries...", async () => {
  const { exitCode, json } = runLoaderJson(
    "console.log('a');\n---\nconsole.log('b');\n---\nconsole.log('c');\n",
    ["--multifile"],
  );
  if (exitCode !== 0) throw new Error(`Loader --multifile stdin should exit 0, got ${exitCode}`);
  if (json.files?.length !== 3) throw new Error(`Loader --multifile stdin should produce 3 entries, got ${json.files?.length}`);
  for (let i = 0; i < 3; i++) {
    const expected = `<stdin>[part${i + 1}]`;
    if (json.files[i].fileName !== expected)
      throw new Error(`Loader --multifile stdin file ${i} fileName mismatch: expected ${expected}, got ${json.files[i].fileName}`);
  }
});

await section("Loader: --multifile with no separator runs file as a single section...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "no-sep.js");
    writeFileSync(file, "console.log('only section');\n");
    const proc = Bun.spawnSync([RUNNER, "--multifile", "--output=json", file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Loader --multifile no-sep should exit 0, got ${proc.exitCode}`);
    const json = JSON.parse(proc.stdout.toString());
    if (json.files?.length !== 1) throw new Error(`Loader --multifile no-sep should produce 1 entry, got ${json.files?.length}`);
    if (json.files[0].fileName !== file)
      throw new Error(`Loader --multifile no-sep should keep original file name, got ${json.files[0].fileName}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --multifile drops leading/trailing separators...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "edge.js");
    writeFileSync(file, "---\nconsole.log('a');\n---\nconsole.log('b');\n---\n");
    const proc = Bun.spawnSync([RUNNER, "--multifile", "--output=json", file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Loader --multifile edge should exit 0, got ${proc.exitCode}`);
    const json = JSON.parse(proc.stdout.toString());
    if (json.files?.length !== 2) throw new Error(`Loader --multifile edge should produce 2 entries, got ${json.files?.length}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --multifile dispatches sections in parallel with --jobs...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "parallel.js");
    writeFileSync(file, "1;\n---\n2;\n---\n3;\n");
    const proc = Bun.spawnSync([RUNNER, "--multifile", "--jobs=3", file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Loader --multifile --jobs should exit 0, got ${proc.exitCode}`);
    const out = proc.stdout.toString();
    if (!/Running 3 files with 3 workers/.test(out))
      throw new Error(`Loader --multifile --jobs should report 3-worker dispatch, got: ${out}`);
  } finally {
    clean(tmp);
  }
});

// Each worker writes the standard streams from its own thread. A child's output on a memfd (what Bun 1.3's
// spawnSync gives it) takes two threads' writes at one offset unless they take turns (#2352).
await section("Runner: parallel --multifile sections lose no console line on stdout or stderr...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "parallel-console.js");
    const sections = Array.from({ length: 8 }, (_, n) =>
      `for (const i of Array.from({ length: 500 }, (_, k) => k)) { console.log("s${n} " + i); console.error("e${n} " + i); }\n`);
    writeFileSync(file, sections.join("---\n"));
    const proc = Bun.spawnSync([RUNNER, "--multifile", "--jobs=8", file], { stdout: "pipe", stderr: "pipe" });
    if (proc.exitCode !== 0) throw new Error(`Runner parallel --multifile should exit 0, got ${proc.exitCode}`);
    for (const [stream, prefix] of [[proc.stdout, "s"], [proc.stderr, "Error: e"]] as const) {
      const lines = stream.toString().split(/\r?\n/).filter((line) => line !== "" && !line.startsWith("Running "));
      const expected = Array.from({ length: 8 }, (_, n) => Array.from({ length: 500 }, (_, i) => `${prefix}${n} ${i}`)).flat();
      if (lines.length !== expected.length || lines.sort().join("\n") !== expected.sort().join("\n"))
        throw new Error(`Runner parallel --multifile should write each of the 4000 "${prefix}" lines once, got ${lines.length} lines`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: --source-map with --multifile is rejected...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "sm.js");
    const sm = join(tmp, "sm.map");
    writeFileSync(file, "1;\n---\n2;\n");
    const proc = Bun.spawnSync([RUNNER, "--multifile", `--source-map=${sm}`, file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode === 0) throw new Error("Loader --source-map with --multifile should fail");
    const message = proc.stdout.toString() + proc.stderr.toString();
    if (!message.includes("--multifile") || !message.includes("source-map"))
      throw new Error(`Loader --source-map with --multifile error message should mention both options, got: ${message}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: --multifile splits a single test file into N file results...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "multifile-tests.js");
    writeFileSync(
      file,
      'describe("section A", () => { test("a", () => { expect(1).toBe(1); }); });\n' +
      "---\n" +
      'describe("section B", () => { test("b", () => { expect(2).toBe(2); }); });\n' +
      "---\n" +
      'describe("section C", () => { test("c", () => { expect(3).toBe(3); }); });\n',
    );
    const out = join(tmp, "results.json");
    const proc = Bun.spawnSync(
      [TESTRUNNER, "--multifile", "--no-progress", "--no-results", `--output=${out}`, file],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (proc.exitCode !== 0) throw new Error(`TestRunner --multifile should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const json = JSON.parse(readFileSync(out, "utf-8"));
    if (json.totalFiles !== 3) throw new Error(`TestRunner --multifile totalFiles should be 3, got ${json.totalFiles}`);
    if (json.totalTests !== 3) throw new Error(`TestRunner --multifile totalTests should be 3, got ${json.totalTests}`);
    if (json.passed !== 3) throw new Error(`TestRunner --multifile passed should be 3, got ${json.passed}`);
  } finally {
    clean(tmp);
  }
});

await section("Bundler: --multifile compiles each section as a separate .gbc...", async () => {
  const tmp = makeTmp();
  const out = join(tmp, "out");
  try {
    mkdirSync(out, { recursive: true });
    const file = join(tmp, "bundle.js");
    writeFileSync(file, "const a = 1;\nconsole.log(a);\n---\nconsole.log(2 + 2);\n");
    const proc = Bun.spawnSync([BUNDLER, "--multifile", `--output=${out}/`, file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Bundler --multifile should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const part1 = join(out, "bundle[part1].gbc");
    const part2 = join(out, "bundle[part2].gbc");
    if (!existsSync(part1)) throw new Error(`Bundler --multifile should emit ${part1}`);
    if (!existsSync(part2)) throw new Error(`Bundler --multifile should emit ${part2}`);
    // Each .gbc should run independently in the script loader.
    const r1 = Bun.spawnSync([RUNNER, part1], { stdout: "pipe" });
    if (r1.exitCode !== 0 || !r1.stdout.toString().includes("1"))
      throw new Error(`Bundler --multifile part1 .gbc should run successfully`);
  } finally {
    clean(tmp);
  }
});

await section("Bundler: --multifile rejects --output=<file>...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "rejected.js");
    writeFileSync(file, "1;\n---\n2;\n");
    const single = join(tmp, "single.gbc");
    const proc = Bun.spawnSync([BUNDLER, "--multifile", `--output=${single}`, file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode === 0) throw new Error("Bundler --multifile with --output=<file> should fail");
    const message = proc.stdout.toString() + proc.stderr.toString();
    if (!message.includes("--multifile") || !message.includes("--output"))
      throw new Error(`Bundler --multifile --output=<file> message should mention both options, got: ${message}`);
  } finally {
    clean(tmp);
  }
});

await section("BenchmarkRunner: --multifile produces multiple file entries...", async () => {
  const tmp = makeTmp();
  const benchEnv = {
    ...process.env,
    GOCCIA_BENCH_CALIBRATION_MS: "50",
    GOCCIA_BENCH_ROUNDS: "3",
  } as Record<string, string>;
  try {
    const file = join(tmp, "bench.js");
    writeFileSync(
      file,
      microbenchModule(['group("A", () => { bench("a", () => 1 + 1); });']) +
      "---\n" +
      microbenchModule(['group("B", () => { bench("b", () => 2 + 2); });']),
    );
    const proc = Bun.spawnSync([BENCHRUNNER, "--multifile", "--source-type=module", "--no-progress", "--format=json", file], {
      stdout: "pipe",
      stderr: "pipe",
      env: benchEnv,
      timeout: 120_000,
    });
    if (proc.exitCode !== 0) throw new Error(`BenchmarkRunner --multifile should exit 0, got ${proc.exitCode}: ${proc.stderr.toString()}`);
    const json = JSON.parse(proc.stdout.toString());
    if (!Array.isArray(json.files) || json.files.length !== 2)
      throw new Error(`BenchmarkRunner --multifile should produce 2 file entries, got ${json.files?.length}`);
    if (!json.files.some((f: any) => f.fileName?.includes("[part1]")))
      throw new Error(`BenchmarkRunner --multifile should have a [part1] entry`);
    if (!json.files.some((f: any) => f.fileName?.includes("[part2]")))
      throw new Error(`BenchmarkRunner --multifile should have a [part2] entry`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: goccia.json multifile=true works without --multifile flag...", async () => {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "goccia.json"), JSON.stringify({ multifile: true }));
    const file = join(tmp, "config-driven.js");
    writeFileSync(file, "1;\n---\n2;\n");
    const proc = Bun.spawnSync([RUNNER, "--output=json", file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0) throw new Error(`Loader config-driven multifile should exit 0, got ${proc.exitCode}`);
    const json = JSON.parse(proc.stdout.toString());
    if (json.files?.length !== 2)
      throw new Error(`Loader config-driven multifile should produce 2 entries, got ${json.files?.length}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: --module virtual modules use the ordinary module pipeline...", async () => {
  const source = [
    'import bytes from "host:asset";',
    'import source moduleSource from "host:pkg/main";',
    'import defer * as deferred from "host:deferred";',
    'import special from "host:with space";',
    'import { url, resolved } from "host:pkg/main";',
    'url + "|" + resolved() + "|" + bytes[2] + "|" + deferred.value + "|" + special + "|" + typeof moduleSource;',
  ].join("\n");
  const proc = Bun.spawnSync(
    [
      RUNNER,
      "-",
      "--source-type=module",
      "--print",
      "--experimental-js-module-source",
      "--module",
      'host:asset={"type":"bytes","content":"AQID"}',
      "--module",
      'host:pkg/dep=export const value = 7;',
      "--module",
      'host:pkg/main=export const url = import.meta.url; export const resolved = () => import.meta.resolve("./dep");',
      "--module",
      'host:deferred=export const value = 11;',
      "--module",
      'host:with space=export default 5;',
    ],
    { stdin: new TextEncoder().encode(source), stdout: "pipe", stderr: "pipe" },
  );
  if (proc.exitCode !== 0)
    throw new Error(
      `--module exited ${proc.exitCode}: ${proc.stdout.toString()}${proc.stderr.toString()}`,
    );
  if (!containsLine(proc.stdout.toString(), "host:pkg/main|host:pkg/dep|3|11|5|object"))
    throw new Error(`--module did not preserve module phases, addresses, and bytes: ${proc.stdout.toString()}`);
});

await section("Loader: dynamic import and ShadowRealm use configured virtual modules...", async () => {
  const source = [
    'import("host:dynamic").then(ns => console.log("dynamic:" + ns.value));',
    'import { count } from "host:realm-state";',
    'console.log("parent-state:" + count);',
    'new ShadowRealm().importValue("host:realm", "value").then(value => console.log("realm:" + value));',
    'new ShadowRealm().importValue("host:realm-state", "count").then(value => console.log("child-state:" + value));',
  ].join("\n");
  const proc = Bun.spawnSync(
    [
      RUNNER,
      "-",
      "--source-type=module",
      "--unsafe-shadowrealm",
      "--module",
      'host:dynamic=export const value = 9;',
      "--module",
      'host:realm=export const value = 13;',
      "--module",
      'host:realm-state=import.meta.count = (import.meta.count ?? 0) + 1; export const count = import.meta.count;',
    ],
    { stdin: new TextEncoder().encode(source), stdout: "pipe", stderr: "pipe" },
  );
  if (proc.exitCode !== 0)
    throw new Error(`Dynamic/ShadowRealm virtual modules failed: ${proc.stderr.toString()}`);
  const output = proc.stdout.toString();
  if (!output.includes("dynamic:9") || !output.includes("realm:13") ||
      !output.includes("parent-state:1") || !output.includes("child-state:1"))
    throw new Error(`Dynamic/ShadowRealm virtual modules produced unexpected output: ${output}`);
});

await section("Loader: hierarchical virtual module addresses preserve canonical URLs...", async () => {
  const proc = Bun.spawnSync(
    [
      RUNNER,
      "-",
      "--source-type=module",
      "--print",
      "--module",
      'https://example.test/pkg/main?redirect/a/../b=export default import.meta.url + "|" + import.meta.resolve("./dep");',
    ],
    {
      stdin: new TextEncoder().encode(
        'import value from "https://example.test/pkg/main?redirect/a/../b"; value;',
      ),
      stdout: "pipe",
      stderr: "pipe",
    },
  );
  if (proc.exitCode !== 0)
    throw new Error(`Hierarchical virtual address failed: ${proc.stderr.toString()}`);
  if (!containsLine(proc.stdout.toString(),
      "https://example.test/pkg/main?redirect/a/../b|https://example.test/pkg/dep"))
    throw new Error(`Hierarchical virtual address was not preserved: ${proc.stdout.toString()}`);
});

await section("Loader: virtual modules under a non-ASCII directory import and stay apart...", async () => {
  // a character above U+007F once ended a virtual address at what looked like a query, and its segments went through
  // the code page's strings, so mem:/\u65e5/a.js and mem:/\u672c/a.js could meet
  const proc = Bun.spawnSync(
    [
      RUNNER,
      "-",
      "--source-type=module",
      "--module",
      'mem:/caf\u00e9/main.js=import { v } from "./dep.js"; export const out = "main+" + v;',
      "--module",
      'mem:/caf\u00e9/dep.js=export const v = "dep";',
      "--module",
      'mem:/\u65e5/a.js=export const which = "first";',
      "--module",
      'mem:/\u672c/a.js=export const which = "second";',
    ],
    {
      stdin: new TextEncoder().encode(
        'import { out } from "mem:/caf\u00e9/main.js";\n' +
        'import { which as a } from "mem:/\u65e5/a.js";\n' +
        'import { which as b } from "mem:/\u672c/a.js";\n' +
        'console.log([out, a, b].join("|"));\n',
      ),
      stdout: "pipe",
      stderr: "pipe",
      env: { ...process.env, LC_ALL: "C.UTF-8" },
    },
  );
  if (proc.exitCode !== 0)
    throw new Error(`Non-ASCII virtual modules failed: ${proc.stderr.toString()}`);
  if (!containsLine(proc.stdout.toString(), "main+dep|first|second"))
    throw new Error(`Non-ASCII virtual modules resolved wrongly: ${proc.stdout.toString()}`);
});

await section("Loader: virtual import.meta.resolve uses aliases for bare specifiers...", async () => {
  const tmp = makeTmp();
  try {
    const dependency = join(tmp, "dependency.mjs");
    writeFileSync(dependency, "export default 1;\n");
    const proc = Bun.spawnSync(
      [
        RUNNER,
        "-",
        "--source-type=module",
        "--print",
        "--alias",
        `dependency=${dependency}`,
        "--module",
        'host:resolver=export default import.meta.resolve("dependency");',
      ],
      {
        stdin: new TextEncoder().encode(
          'import value from "host:resolver"; value;',
        ),
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    if (proc.exitCode !== 0)
      throw new Error(`Virtual bare resolution failed: ${proc.stderr.toString()}`);
    const resolvedURL = normalizeLineEndings(proc.stdout.toString())
      .split("\n")
      .find((line) => line.startsWith("file:"));
    const normalizePath = (path: string) => {
      const canonical = realpathSync(path);
      return process.platform === "win32" ? canonical.toLowerCase() : canonical;
    };
    if (resolvedURL === undefined ||
        normalizePath(fileURLToPath(resolvedURL)) !== normalizePath(dependency))
      throw new Error(
        `Virtual bare resolution skipped aliases: expected ${dependency}, got ${resolvedURL ?? "no URL"}`,
      );
  } finally {
    clean(tmp);
  }
});

await section("Loader: attributed virtual modules reinterpret their stored content...", async () => {
  const proc = Bun.spawnSync(
    [
      RUNNER,
      "-",
      "--source-type=module",
      "--print",
      "--module",
      "host:source=A",
    ],
    {
      stdin: new TextEncoder().encode(
        'import bytes from "host:source" with { type: "bytes" }; bytes[0];',
      ),
      stdout: "pipe",
      stderr: "pipe",
    },
  );
  if (proc.exitCode !== 0)
    throw new Error(`Attributed virtual module failed: ${proc.stderr.toString()}`);
  if (!containsLine(proc.stdout.toString(), "65"))
    throw new Error(`Attributed virtual module should expose source bytes: ${proc.stdout.toString()}`);
});

await section("Loader: virtual definitions validate eagerly but JavaScript parses lazily...", async () => {
  const unused = Bun.spawnSync(
    [RUNNER, "-", "--module", "host:unused=!!! not valid JavaScript !!!"],
    { stdin: new TextEncoder().encode("1;"), stdout: "pipe", stderr: "pipe" },
  );
  if (unused.exitCode !== 0)
    throw new Error(`Unused invalid virtual source should not fail startup: ${unused.stderr.toString()}`);

  const invalidBytes = Bun.spawnSync(
    [RUNNER, "-", "--module", 'host:bad={"type":"bytes","content":"%%%"}'],
    { stdin: new TextEncoder().encode("1;"), stdout: "pipe", stderr: "pipe" },
  );
  const invalidBytesOutput = invalidBytes.stdout.toString() + invalidBytes.stderr.toString();
  if (invalidBytes.exitCode === 0 || !invalidBytesOutput.includes("invalid base64"))
    throw new Error(`Invalid virtual bytes should fail configuration: ${invalidBytesOutput}`);

  const runtimeCollision = Bun.spawnSync(
    [RUNNER, "-", "--module", "goccia:csv=export default 1;"],
    { stdin: new TextEncoder().encode("1;"), stdout: "pipe", stderr: "pipe" },
  );
  const collisionOutput = runtimeCollision.stdout.toString() + runtimeCollision.stderr.toString();
  if (runtimeCollision.exitCode === 0 || !collisionOutput.includes("runtime module"))
    throw new Error(`Runtime module collision should be a configuration error: ${collisionOutput}`);
});

await section("Runner sandbox mode: virtual modules share the CLI surface and cannot shadow host modules...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [{
      path: "/main.js",
      text: 'import value from "host:configured"; console.log(value);',
    }]);
    const configured = Bun.spawnSync(
      [
        RUNNER,
        "--copy",
        `${tree}=/`,
        "--entry=/main.js",
        "--source-type=module",
        "--module",
        "host:configured=export default 17;",
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (configured.exitCode !== 0 ||
        normalizeLineEndings(configured.stdout.toString()).trim() !== "17")
      throw new Error(`Sandbox virtual module configuration failed: ${configured.stdout.toString()}${configured.stderr.toString()}`);

    // A sandbox path is not a host path, even when it spells one: running
    // --entry=<path> must not walk the host directory of that name for a
    // per-file config. POSIX only, where an absolute host path is also a
    // valid sandbox path.
    if (process.platform !== "win32") {
      const hostConfigDir = join(tmp, "host-config");
      const sandboxEntry = join(hostConfigDir, "main.js");
      mkdirSync(hostConfigDir, { recursive: true });
      writeFileSync(
        join(hostConfigDir, "goccia.json"),
        JSON.stringify({ modules: "missing-modules.json" }),
      );
      const isolationTree = writeSandboxTree(
        tmp,
        [{ path: sandboxEntry, text: 'console.log("isolated");' }],
        "isolation-tree",
      );
      const isolated = Bun.spawnSync(
        [resolve(RUNNER), "--copy", `${isolationTree}=/`, `--entry=${sandboxEntry}`],
        { stdout: "pipe", stderr: "pipe", cwd: tmp },
      );
      if (isolated.exitCode !== 0 ||
          normalizeLineEndings(isolated.stdout.toString()).trim() !== "isolated")
        throw new Error(`Sandbox consulted host config for a virtual path: ${isolated.stdout.toString()}${isolated.stderr.toString()}`);
      // The root config is discovered normally now, so the old notice about
      // skipping it is gone.
      if (isolated.stderr.toString().includes("ignoring discovered configuration"))
        throw new Error(`Sandbox mode should not skip discovered config: ${isolated.stderr.toString()}`);
    }

    const manifest = join(tmp, "modules.mjs");
    const manifestSource = join(tmp, "module-map.mjs");
    writeFileSync(
      manifestSource,
      'export default {"host:configured": {content: "export default 19;"}};\n',
    );
    writeFileSync(
      manifest,
      'import modules from "./module-map.mjs"; export default modules;\n',
    );
    const configuredFromManifest = Bun.spawnSync(
      [
        RUNNER,
        "--copy",
        `${tree}=/`,
        "--entry=/main.js",
        "--source-type=module",
        "--modules",
        manifest,
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    if (configuredFromManifest.exitCode !== 0 ||
        normalizeLineEndings(configuredFromManifest.stdout.toString()).trim() !== "19")
      throw new Error(`Sandbox executable module manifest failed: ${configuredFromManifest.stdout.toString()}${configuredFromManifest.stderr.toString()}`);

    const hostCollision = Bun.spawnSync(
      [
        RUNNER,
        "--copy",
        `${tree}=/`,
        "--entry=/main.js",
        "--source-type=module",
        "--module",
        "fs=export default 1;",
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    const hostCollisionOutput =
      hostCollision.stdout.toString() + hostCollision.stderr.toString();
    if (hostCollision.exitCode === 0 ||
        !hostCollisionOutput.includes("host module"))
      throw new Error(`Host module collision should be a configuration error: ${hostCollisionOutput}`);
  } finally {
    clean(tmp);
  }
});

// ============================================================================
// No-argument stdin policy (clig.dev)
//
// The interactive-terminal branch cannot be exercised here — Bun.spawn has no
// pty — so the decision itself is covered by the Pascal unit tests in
// source/app/Goccia.CLI.Stdin.Test.pas.  What matters for CI is that every
// NON-terminal path is byte-for-byte unchanged: piped stdin, closed stdin,
// and an explicit "-" must all still read the program from standard input.
// See docs/contributing/cli-conventions.md.
// ============================================================================

await section('Stdin policy: piped stdin, an explicit "-" and closed stdin still run...', async () => {
  const tmp = makeNativeTmp();
  const stdinBenchEnv = {
    ...process.env,
    GOCCIA_BENCH_CALIBRATION_MS: "50",
    GOCCIA_BENCH_ROUNDS: "3",
  } as Record<string, string>;

  // Each binary needs input it can actually accept: the benchmark runner
  // fails a run with zero benchmarks, and the bundler requires an explicit
  // --output when its source came from stdin.
  //
  // Exit 0 alone would not prove anything: a regression that drops stdin on
  // the floor and executes nothing still exits 0. Every entry therefore
  // carries a postcondition only a real execution of *this* source can
  // satisfy — a marker the program prints, or, for the bundler (which
  // prints nothing), the artifact it writes. `reset` runs before each
  // invocation so a stale artifact cannot stand in for a fresh one.
  const bundlerOut = join(tmp, "stdin-policy.gbc");
  const STDIN_MARKER = "stdin-policy-marker";
  type SpawnResult = {
    stdout: { toString(): string };
    stderr: { toString(): string };
  };
  const expectMarker = (name: string, run: string, proc: SpawnResult) => {
    const output = proc.stdout.toString();
    if (!output.includes(STDIN_MARKER))
      throw new Error(
        `${name} ${run}: stdin source did not run (no ${JSON.stringify(STDIN_MARKER)} in stdout): ${output}${proc.stderr.toString()}`,
      );
  };

  const stdinApps = [
    {
      name: "GocciaRunner",
      bin: RUNNER,
      args: [] as string[],
      source: `console.log("${STDIN_MARKER}");\n`,
      env: undefined as Record<string, string> | undefined,
      reset: undefined as (() => void) | undefined,
      verify: expectMarker,
    },
    {
      name: "GocciaScriptLoaderBare",
      bin: BARE,
      args: [],
      // The bare loader has no console; `print` is its output global.
      source: `print("${STDIN_MARKER}");\n`,
      env: undefined,
      reset: undefined,
      verify: expectMarker,
    },
    {
      name: "GocciaTestRunner",
      bin: TESTRUNNER,
      args: ["--no-progress"],
      // The marker proves the source ran; the passing test proves the suite
      // was registered and executed rather than merely parsed.
      source: [
        'test("stdin suite", () => {',
        `  console.log("${STDIN_MARKER}");`,
        "  expect(1 + 1).toBe(2);",
        "});",
        "",
      ].join("\n"),
      env: undefined,
      reset: undefined,
      verify: (name: string, run: string, proc: SpawnResult) => {
        expectMarker(name, run, proc);
        const output = proc.stdout.toString();
        if (!output.includes("Test Results Passed: 1"))
          throw new Error(
            `${name} ${run}: stdin suite did not run a passing test: ${output}${proc.stderr.toString()}`,
          );
      },
    },
    {
      name: "GocciaBenchmarkRunner",
      bin: BENCHRUNNER,
      args: ["--source-type=module", "--no-progress"],
      source: microbenchModule([`bench("${STDIN_MARKER}", () => 1);`]),
      env: stdinBenchEnv,
      reset: undefined,
      // The benchmark name only reaches the report if the benchmark was
      // registered and measured.
      verify: expectMarker,
    },
    {
      name: "GocciaBundler",
      bin: BUNDLER,
      args: [`--output=${bundlerOut}`],
      source: `console.log("${STDIN_MARKER}");\n`,
      env: undefined,
      reset: () => rmSync(bundlerOut, { force: true }),
      // The bundler compiles rather than runs, so its evidence is the
      // artifact: it must exist and, when executed, produce the marker that
      // only the stdin source could have put there.
      verify: (name: string, run: string, proc: SpawnResult) => {
        if (!existsSync(bundlerOut))
          throw new Error(
            `${name} ${run}: no bundle written from stdin source: ${proc.stdout.toString()}${proc.stderr.toString()}`,
          );
        const roundtrip = Bun.spawnSync([RUNNER, bundlerOut], {
          stdout: "pipe",
          stderr: "pipe",
          timeout: 120_000,
        });
        const roundtripOutput = roundtrip.stdout.toString();
        if (roundtrip.exitCode !== 0 || !roundtripOutput.includes(STDIN_MARKER))
          throw new Error(
            `${name} ${run}: the bundle does not carry the stdin source (exit ${roundtrip.exitCode}): ${roundtripOutput}${roundtrip.stderr.toString()}`,
          );
      },
    },
  ];

  try {
    console.log("Stdin policy: piped stdin with no arguments still runs...");
    for (const app of stdinApps) {
      app.reset?.();
      const proc = Bun.spawnSync([app.bin, ...app.args], {
        stdin: new TextEncoder().encode(app.source),
        stdout: "pipe",
        stderr: "pipe",
        env: app.env,
        timeout: 120_000,
      });
      if (proc.exitCode !== 0)
        throw new Error(
          `${app.name} with piped stdin exited ${proc.exitCode}: ${proc.stdout.toString()}${proc.stderr.toString()}`,
        );
      app.verify(app.name, "with piped stdin", proc);
    }

    console.log('Stdin policy: explicit "-" with piped stdin still runs...');
    for (const app of stdinApps) {
      app.reset?.();
      const proc = Bun.spawnSync([app.bin, ...app.args, "-"], {
        stdin: new TextEncoder().encode(app.source),
        stdout: "pipe",
        stderr: "pipe",
        env: app.env,
        timeout: 120_000,
      });
      if (proc.exitCode !== 0)
        throw new Error(
          `${app.name} with explicit "-" exited ${proc.exitCode}: ${proc.stdout.toString()}${proc.stderr.toString()}`,
        );
      app.verify(app.name, 'with explicit "-"', proc);
    }

    console.log("Stdin policy: closed stdin with no arguments is not a usage error...");
    for (const app of stdinApps) {
      // No `stdin` option: Bun attaches the null device, which is not a
      // terminal, so the implicit-stdin path must still be taken.  The run
      // may fail on its empty program, but it must never be the usage exit.
      const proc = Bun.spawnSync([app.bin, ...app.args], {
        stdout: "pipe",
        stderr: "pipe",
        env: app.env,
        timeout: 120_000,
      });
      if (proc.exitCode === 2)
        throw new Error(
          `${app.name} treated closed stdin as an interactive terminal: ${proc.stderr.toString()}`,
        );
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (output.includes("standard input is a terminal"))
        throw new Error(`${app.name} printed the terminal hint for closed stdin: ${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Stdin policy: --help documents the stdin rule and escape hatch...", async () => {
  for (const app of [
    { name: "GocciaRunner", bin: RUNNER },
    { name: "GocciaScriptLoaderBare", bin: BARE },
    { name: "GocciaTestRunner", bin: TESTRUNNER },
    { name: "GocciaBenchmarkRunner", bin: BENCHRUNNER },
    { name: "GocciaBundler", bin: BUNDLER },
  ]) {
    const proc = Bun.spawnSync([app.bin, "--help"], {
      stdout: "pipe",
      stderr: "pipe",
    });
    if (proc.exitCode !== 0)
      throw new Error(`${app.name} --help exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    const help = normalizeLineEndings(proc.stdout.toString());
    // The EOF key sequence is platform-specific: a Unix console ends input on
    // Ctrl-D, a Windows console on Ctrl-Z followed by Enter, and the help text
    // renders whichever one the local console honours (Goccia.CLI.Stdin).
    const endOfInputKeys = process.platform === "win32" ? "Ctrl-Z then Enter" : "Ctrl-D";
    for (const needle of ["Input:", `${app.name} < app.js`, '"-"', endOfInputKeys, "exits 2"]) {
      if (!help.includes(needle))
        throw new Error(`${app.name} --help is missing ${JSON.stringify(needle)}:\n${help}`);
    }
    if (proc.stderr.toString() !== "")
      throw new Error(`${app.name} --help wrote to stderr: ${proc.stderr.toString()}`);
  }
});

await section("Stdin policy: GocciaREPL opts out...", async () => {
  for (const app of [
    { name: "GocciaREPL", bin: REPL },
  ]) {
    const proc = Bun.spawnSync([app.bin, "--help"], { stdout: "pipe", stderr: "pipe" });
    // Without these the test also passes when --help fails outright and prints
    // nothing: an empty stdout trivially lacks "Input:". Same postconditions as
    // the stdin-defaulting binaries above.
    if (proc.exitCode !== 0)
      throw new Error(`${app.name} --help exited ${proc.exitCode}: ${proc.stderr.toString()}`);
    if (proc.stderr.toString() !== "")
      throw new Error(`${app.name} --help wrote to stderr: ${proc.stderr.toString()}`);
    const help = normalizeLineEndings(proc.stdout.toString());
    if (!help.includes(app.name))
      throw new Error(`${app.name} --help did not print its own usage:\n${help}`);
    if (help.includes("Input:"))
      throw new Error(`${app.name} should not advertise the stdin rule:\n${help}`);
  }
});

await section("TestRunner: vitest compatibility shim and its off-switch...", async () => {
  const tmp = makeTmp();
  try {
    const suitePath = join(tmp, "vitest-import.test.js");
    writeFileSync(
      suitePath,
      [
        'import { vi } from "vitest";',
        'test("vi.fn is available", () => {',
        "  const fn = vi.fn();",
        "  fn(1);",
        "  expect(fn).toHaveBeenCalledWith(1);",
        "});",
        "",
      ].join("\n"),
    );

    const enabled = Bun.spawnSync([TESTRUNNER, suitePath, "--no-progress"]);
    const enabledOutput = new TextDecoder().decode(enabled.stdout);
    // Output alone does not pin the contract: the process status is what CI
    // and every caller act on, so assert it on both invocations.
    if (enabled.exitCode !== 0)
      throw new Error(
        `TestRunner with the default shim exited ${enabled.exitCode}:\n${enabledOutput}${new TextDecoder().decode(enabled.stderr)}`,
      );
    if (!enabledOutput.includes("Passed: 1"))
      throw new Error(
        `TestRunner should resolve the bare vitest specifier by default:\n${enabledOutput}`,
      );

    const disabled = Bun.spawnSync([
      TESTRUNNER,
      suitePath,
      "--no-progress",
      "--no-vitest-compat",
    ]);
    const disabledOutput =
      new TextDecoder().decode(disabled.stdout) +
      new TextDecoder().decode(disabled.stderr);
    if (disabled.exitCode === 0)
      throw new Error(
        `--no-vitest-compat should fail the run, but it exited 0:\n${disabledOutput}`,
      );
    if (!disabledOutput.includes('Cannot resolve bare module specifier "vitest"'))
      throw new Error(
        `--no-vitest-compat should leave the vitest specifier unresolvable:\n${disabledOutput}`,
      );
  } finally {
    clean(tmp);
  }
});

// ============================================================================
// goccia:test availability per binary
// ============================================================================
//
// The testing API has two halves that install independently: the `goccia:test`
// module namespace, which every host attaching the loader runtime profile
// gets, and the testing globals, which only GocciaTestRunner injects. These
// cases pin both directions — the import must work where the profile is
// applied, and no binary but the runner may grow a testing global.

await section("Loader: goccia:test is importable and injects no globals...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "self-test.js");
    writeFileSync(
      file,
      [
        'import { describe, test, expect, mock, runTests } from "goccia:test";',
        "",
        "// Importing the module must not publish anything globally.",
        'for (const name of ["describe", "test", "it", "expect", "mock", "spyOn",',
        '  "beforeAll", "beforeEach", "afterEach", "afterAll", "onTestFinished",',
        '  "runTests", "__gocciaTest262Describe", "__gocciaTest262Test"]) {',
        "  if (globalThis[name] !== undefined)",
        '    throw new Error("leaked testing global: " + name);',
        "}",
        "",
        'describe("loader suite", () => {',
        '  test("registers and runs", () => { expect(1 + 1).toBe(2); });',
        '  test("mock is wired to the same registry", () => {',
        "    const fn = mock(() => 42);",
        "    expect(fn()).toBe(42);",
        "    expect(fn).toHaveBeenCalledTimes(1);",
        "  });",
        "});",
        "",
        "// Nothing drives execution in a loader script: runTests is the entry point.",
        "const results = runTests({ showTestResults: false });",
        'console.log("passed:" + results.passed);',
        'console.log("failed:" + results.failed);',
        'console.log("run:" + results.totalRunTests);',
        "",
      ].join("\n"),
    );

    const proc = Bun.spawnSync([RUNNER, file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 0)
      throw new Error(`Loader goccia:test exited ${proc.exitCode}:\n${out}`);
    if (!containsLine(out, "passed:2"))
      throw new Error(`Loader goccia:test should run 2 tests:\n${out}`);
    if (!containsLine(out, "failed:0"))
      throw new Error(`Loader goccia:test should report no failures:\n${out}`);
    if (!containsLine(out, "run:2"))
      throw new Error(`Loader goccia:test should report 2 run tests:\n${out}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: a failing imported suite is only fatal if the script says so...", async () => {
  const tmp = makeTmp();
  try {
    // A loader script has no runner to interpret results, so runTests reports
    // rather than decides. The process status stays 0 unless the script throws.
    const reporting = join(tmp, "reporting.js");
    writeFileSync(
      reporting,
      [
        'import { test, expect, runTests } from "goccia:test";',
        'test("fails", () => { expect(1).toBe(2); });',
        "const results = runTests({ showTestResults: false });",
        'console.log("failed:" + results.failed);',
        "",
      ].join("\n"),
    );
    const lenient = Bun.spawnSync([RUNNER, reporting], { stdout: "pipe", stderr: "pipe" });
    const lenientOut = lenient.stdout.toString() + lenient.stderr.toString();
    if (lenient.exitCode !== 0)
      throw new Error(`A failing imported suite should not fail the loader by itself, got ${lenient.exitCode}:\n${lenientOut}`);
    if (!containsLine(lenientOut, "failed:1"))
      throw new Error(`Loader runTests should report the failure:\n${lenientOut}`);

    const strict = join(tmp, "strict.js");
    writeFileSync(
      strict,
      [
        'import { test, expect, runTests } from "goccia:test";',
        'test("fails", () => { expect(1).toBe(2); });',
        "const results = runTests({ showTestResults: false });",
        'if (results.failed > 0) throw new Error(results.failed + " test(s) failed");',
        "",
      ].join("\n"),
    );
    const failing = Bun.spawnSync([RUNNER, strict], { stdout: "pipe", stderr: "pipe" });
    const failingOut = failing.stdout.toString() + failing.stderr.toString();
    if (failing.exitCode === 0)
      throw new Error(`Throwing on a failed suite should fail the loader:\n${failingOut}`);
    if (!failingOut.includes("1 test(s) failed"))
      throw new Error(`Loader should surface the thrown suite error:\n${failingOut}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: goccia:test imported after a script changed the intrinsics uses the realm's own...", async () => {
  // Outside the runner goccia:test is made on its first import, which a
  // dynamic import can put after the script changed the intrinsics. The
  // library calls only what it captured when the host's globals were
  // installed, so neither the replaced methods nor the tripwire's lookups
  // reach it.
  const tmp = makeTmp();
  try {
    const patched = join(tmp, "patched.js");
    writeFileSync(
      patched,
      [
        "Object.is = () => false;",
        'String.prototype.split = () => { throw new Error("split"); };',
        'Array.prototype.join = () => { throw new Error("join"); };',
        'Object.getOwnPropertyDescriptor = () => { throw new Error("descriptor"); };',
        "// setters for names the library gives its own objects (test.skip, expect.any, the matcher aliases)",
        'for (const [o, k] of [[Function.prototype, "skip"], [Function.prototype, "any"], [Object.prototype, "toBeCalled"]])',
        '  Reflect.defineProperty(o, k, { set() { throw new Error(k + " setter"); }, configurable: true });',
        'const { expect, test, runTests } = await import("goccia:test");',
        "expect(1).toBe(1);",
        "expect([1, { a: 2 }]).toEqual([1, { a: 2 }]);",
        'expect("a b").toContain("b");',
        'expect(() => { throw new TypeError("t"); }).toThrow(TypeError);',
        'test("runs", () => { expect(NaN).toBe(NaN); });',
        "const results = runTests({ showTestResults: false });",
        'console.log("passed:" + results.passed + " failed:" + results.failed);',
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync([RUNNER, patched], { stdout: "pipe", stderr: "pipe" });
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 0 || !containsLine(out, "passed:1 failed:0"))
      throw new Error(`goccia:test imported after the intrinsics changed should use the realm's own, exit ${proc.exitCode}:\n${out}`);

    // Every property a script can replace, watched while the import runs:
    // making the library looks up none of them.
    const helpers = resolve(dirname(fileURLToPath(import.meta.url)), "..", "tests", "built-ins", "prelude-intrinsics", "helpers");
    const watched = join(tmp, "watched.js");
    writeFileSync(
      watched,
      [
        `import { installTripwire } from ${JSON.stringify(join(helpers, "tripwire.js"))};`,
        "const wire = installTripwire();",
        'const r = await wire.watchAsync(() => import("goccia:test"));',
        "wire.uninstall();",
        "if (r.threw) throw r.error;",
        'console.log("exports:" + typeof r.value.expect);',
        'console.log("hits:" + JSON.stringify(r.hits));',
        "",
      ].join("\n"),
    );
    const traced = Bun.spawnSync([RUNNER, watched, `--allow-read=${helpers}`], { stdout: "pipe", stderr: "pipe" });
    const tracedOut = traced.stdout.toString() + traced.stderr.toString();
    if (traced.exitCode !== 0 || !containsLine(tracedOut, "exports:function") || !containsLine(tracedOut, "hits:[]"))
      throw new Error(`Importing goccia:test should look up nothing a script can replace, exit ${traced.exitCode}:\n${tracedOut}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: the bare vitest specifier stays unresolvable...", async () => {
  // The compatibility shim is a GocciaTestRunner default, not a loader one.
  // Having goccia:test available must not drag `vitest` along with it.
  const tmp = makeTmp();
  try {
    const file = join(tmp, "vitest-import.js");
    writeFileSync(file, 'import { vi } from "vitest";\n');
    const proc = Bun.spawnSync([RUNNER, file], { stdout: "pipe", stderr: "pipe" });
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode === 0)
      throw new Error(`Loader should not resolve the bare vitest specifier:\n${out}`);
    if (!out.includes('Cannot resolve bare module specifier "vitest"'))
      throw new Error(`Loader should report the vitest specifier as unresolvable:\n${out}`);
  } finally {
    clean(tmp);
  }
});

await section("Bare Loader: goccia:test is absent along with the rest of the runtime...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "import-test.js");
    writeFileSync(file, 'import { expect } from "goccia:test";\n');
    const proc = Bun.spawnSync([BARE, file], { stdout: "pipe", stderr: "pipe" });
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode === 0)
      throw new Error(`Bare loader attaches no runtime, so goccia:test must not resolve:\n${out}`);
    if (!out.includes('Cannot resolve bare module specifier "goccia:test"'))
      throw new Error(`Bare loader should report goccia:test as unresolvable:\n${out}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: goccia:test is importable and injects no globals...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { test, expect, runTests } from "goccia:test";',
          'if (globalThis.describe !== undefined) throw new Error("leaked describe");',
          'if (globalThis.expect !== undefined) throw new Error("leaked expect");',
          'test("runs inside the sandbox", () => { expect(2 + 2).toBe(4); });',
          "const results = runTests({ showTestResults: false });",
          'console.log("sandbox-passed:" + results.passed);',
        ].join("\n"),
      },
    ]);
    const proc = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--source-type=module"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 0)
      throw new Error(`Sandbox mode goccia:test exited ${proc.exitCode}:\n${out}`);
    if (!containsLine(out, "sandbox-passed:1"))
      throw new Error(`Sandbox mode should run the imported suite:\n${out}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: globals stay injected and share the imported registry...", async () => {
  const tmp = makeTmp();
  try {
    const suitePath = join(tmp, "globals.test.js");
    writeFileSync(
      suitePath,
      [
        'import { expect as importedExpect, test as importedTest } from "goccia:test";',
        'describe("runner globals", () => {',
        '  test("the whole API is global", () => {',
        '    for (const name of ["describe", "test", "it", "expect", "mock", "spyOn",',
        '      "beforeAll", "beforeEach", "afterEach", "afterAll", "onTestFinished",',
        '      "runTests", "__gocciaTest262Describe", "__gocciaTest262Test"]) {',
        '      expect(typeof globalThis[name]).toBe("function");',
        "    }",
        "  });",
        '  test("import and global are the same function", () => {',
        "    expect(importedExpect).toBe(globalThis.expect);",
        "    expect(importedTest).toBe(globalThis.test);",
        "  });",
        "});",
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync([TESTRUNNER, suitePath, "--no-progress"], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const out = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 0)
      throw new Error(`TestRunner globals regression exited ${proc.exitCode}:\n${out}`);
    if (!out.includes("Passed: 2"))
      throw new Error(`TestRunner should keep injecting the testing globals:\n${out}`);
  } finally {
    clean(tmp);
  }
});

// ── GocciaFuzzHarness ──────────────────────────────────────────────────
//
// The harness's contract is entirely in its exit code: every engine-modelled
// outcome must be 0, and only an unmodelled fault may be nonzero. If that
// inverts, a fuzz campaign either reports nothing or reports everything, and
// in both cases it is worthless. These sections pin the contract.

await section("Fuzz Harness: engine-modelled outcomes exit zero...", async () => {
  const tmp = makeTmp();
  try {
    // One input per outcome class the engine models. All must exit 0.
    const cases: Record<string, string> = {
      completed: "const x = 1 + 1;",
      "parse-error": "const = = = {{{",
      "runtime-error": "undefinedIdentifier;",
      "script-throw": "null.x;",
      timeout: "while (true) {}",
      "module-denied": 'import { a } from "./nope.js";',
      "deep-recursion": "const f = () => { f(); }; f();",
      // Requests ~800 MB of element storage in one step, past the harness's
      // 256 MB budget. The refusal raises the uncatchable TGocciaMemoryLimitError;
      // the harness must classify it as a bounded outcome (exit 0), not let it
      // escape the typed ladder into an unexpected-fault report.
      "memory-limit": "const a = new Array(100000000); a.length;",
    };
    for (const [name, source] of Object.entries(cases)) {
      const file = join(tmp, `${name}.js`);
      writeFileSync(file, source);
      const proc = Bun.spawnSync([FUZZHARNESS, "--verbose", file], {
        stdout: "pipe",
        stderr: "pipe",
      });
      const output = proc.stdout.toString() + proc.stderr.toString();
      if (proc.exitCode !== 0)
        throw new Error(`Fuzz harness treated "${name}" as a fault (exit ${proc.exitCode}):\n${output}`);
      // The bytecode executor must report, otherwise the input was silently
      // skipped.
      if (!output.includes("[bytecode]"))
        throw new Error(`Fuzz harness did not run the bytecode executor for "${name}":\n${output}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Fuzz Harness: unmodelled fault exits nonzero with a backtrace...", async () => {
  const proc = Bun.spawnSync([FUZZHARNESS, "--self-test-fault"], {
    stdout: "pipe",
    stderr: "pipe",
  });
  const output = proc.stdout.toString() + proc.stderr.toString();
  if (proc.exitCode === 0)
    throw new Error(`Fuzz harness fault path exited 0; findings would be invisible:\n${output}`);
  if (!output.includes("unexpected fault"))
    throw new Error(`Fuzz harness fault path did not report the fault:\n${output}`);
  // Frames print as symbols on Linux and bare $ addresses on macOS; either
  // proves a backtrace was captured before the handler unwound.
  if (!/\$[0-9A-F]{8}|\.pas|\.dpr/i.test(output))
    throw new Error(`Fuzz harness fault path produced no backtrace:\n${output}`);
});

await section("Fuzz Harness: modules cannot reach the host filesystem...", async () => {
  const tmp = makeTmp();
  try {
    // A real, readable file on disk. The harness must still refuse it: fuzz
    // input driving host file reads is the property this guards.
    const secret = join(tmp, "secret.js");
    writeFileSync(secret, "globalThis.__leaked = 1; export const a = 1;\n");
    const entry = join(tmp, "entry.js");
    writeFileSync(entry, `import { a } from ${JSON.stringify(secret)};\n`);
    const proc = Bun.spawnSync([FUZZHARNESS, "--verbose", entry], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const output = proc.stdout.toString() + proc.stderr.toString();
    if (proc.exitCode !== 0)
      throw new Error(`Fuzz harness faulted on a module import (exit ${proc.exitCode}):\n${output}`);
    if (!output.includes("module-denied"))
      throw new Error(`Fuzz harness loaded a host file instead of denying it:\n${output}`);
  } finally {
    clean(tmp);
  }
});

await section("Fuzz Harness: stdin input path...", async () => {
  const proc = Bun.spawnSync([FUZZHARNESS, "--verbose", "-"], {
    stdin: new TextEncoder().encode("const x = 1;\n"),
    stdout: "pipe",
    stderr: "pipe",
  });
  const output = proc.stdout.toString() + proc.stderr.toString();
  if (proc.exitCode !== 0)
    throw new Error(`Fuzz harness stdin path exited ${proc.exitCode}:\n${output}`);
  if (!output.includes("completed"))
    throw new Error(`Fuzz harness stdin path did not run the input:\n${output}`);
});

await section("Fuzz Harness: oversized file is rejected without materializing it...", async () => {
  // The AFL common case is a file argument (`@@`). The size gate must fire on
  // the file's on-disk length BEFORE the whole file is read, otherwise a
  // pathologically large input OOMs the harness and the fuzzer misreads that
  // as a crash. A 256 MiB file proves it: rejecting it before read keeps peak
  // RSS at the harness's small startup floor, while materializing it would push
  // resident memory past the file size. The RSS ceiling sits well below both.
  const tmp = makeTmp();
  try {
    const huge = join(tmp, "oversized.js");
    const oversizeBytes = 256 * 1024 * 1024;
    writeFileSync(huge, Buffer.alloc(oversizeBytes, 0x61)); // 'a'

    const rejected = await runWithPeakRss([FUZZHARNESS, "--verbose", huge]);
    if (rejected.exitCode !== 0)
      throw new Error(`Fuzz harness oversized file exited ${rejected.exitCode}:\n${rejected.output}`);
    if (!rejected.output.includes("input-rejected"))
      throw new Error(`Fuzz harness did not reject the oversized file:\n${rejected.output}`);
    // Reading the 256 MiB file would peak well above 256 MiB; the pre-read gate
    // keeps it at startup scale. 128 MiB is far below the materialized cost and
    // clear of the harness's own startup.
    assertPeakRssBelow(rejected, "rejected oversized fuzz file", 128 * 1024 * 1024);
  } finally {
    clean(tmp);
  }
});

await section("Fuzz Harness: oversized stdin is rejected like an oversized file...", async () => {
  // The size bound must guard both interfaces. A fuzzer can pipe a multi-MB
  // input through `-`; it must be rejected before the lexer, not lexed.
  const huge = "a".repeat(2 * 1024 * 1024) + ";\n";
  const proc = Bun.spawnSync([FUZZHARNESS, "--verbose", "-"], {
    stdin: new TextEncoder().encode(huge),
    stdout: "pipe",
    stderr: "pipe",
  });
  const output = proc.stdout.toString() + proc.stderr.toString();
  if (proc.exitCode !== 0)
    throw new Error(`Fuzz harness oversized stdin exited ${proc.exitCode}:\n${output}`);
  if (!output.includes("input-rejected"))
    throw new Error(`Fuzz harness did not reject oversized stdin before lexing:\n${output}`);
});

// ── Memory budget (WP-3) ───────────────────────────────────────────────
//
// The budget's whole promise is that it bounds the process. A limit that is
// only noticed after the allocation has already happened bounds nothing, and
// it prints the same error and exits the same way either case, so every
// refusal below asserts peak resident memory as well as the error. See
// scripts/test-cli/rss.ts for how that is measured and where it cannot be.

await section("Memory budget: a large allocation is refused, close to the ceiling...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "alloc.js");
    // 80 MB of element storage, filled so it is allocated: `new Array(n)` alone
    // only sets a length, which an engine may keep without storage.
    writeFileSync(file, "const a = new Array(10000000).fill(0); print('len ' + a.length);\n");

    const refused = await runWithPeakRss([BARE, "--max-memory=67108864", file]);
    if (refused.exitCode === 0)
      throw new Error(`Allocation past the budget was permitted:\n${refused.output}`);
    // The engine refuses at the next back edge or call after the collection that left
    // the heap over the ceiling (ADR 0185): the allocation that crossed it has
    // happened, so resident memory ends near the ceiling plus that allocation.
    if (!/exceeds the configured memory limit/i.test(refused.output))
      throw new Error(`Expected a memory-budget error, got:\n${refused.output}`);
    // Measured ~91 MiB; the bound keeps it well under twice the ceiling plus
    // the allocation, and far below an unbounded run.
    assertPeakRssBelow(refused, "refused Array(10000000).fill(0)", 192 * 1024 * 1024);

    // The same script under a budget that accommodates it must still work,
    // otherwise the gate is just broken rather than enforcing anything.
    const permitted = Bun.spawnSync([BARE, "--max-memory=2147483648", file], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const permittedOut = permitted.stdout.toString() + permitted.stderr.toString();
    if (permitted.exitCode !== 0 || !permittedOut.includes("len 10000000"))
      throw new Error(`Allocation within budget was refused:\n${permittedOut}`);
  } finally {
    clean(tmp);
  }
});

// Property storage grows in doublings rather than in one step, so the refusal
// arrives after several successful growths rather than on the first request —
// the assertion is that the script cannot outrun the budget, not that any
// single write is refused. Keys are produced by nested loops over two small
// arrays so the driver itself stays far inside the budget: a keys array would
// have to hold every key string alive and could exhaust the budget on its own,
// which would prove nothing about property storage.
await section("Memory budget: property storage growth is refused before it happens...", async () => {
  const tmp = makeTmp();
  try {
    const runaway = join(tmp, "properties-runaway.js");
    writeFileSync(
      runaway,
      "const outer = Array.from({ length: 2000 }, (_, i) => i);\n" +
        "const inner = Array.from({ length: 2000 }, (_, i) => i);\n" +
        "const target = {};\n" +
        "for (const a of outer) {\n" +
        "  for (const b of inner) {\n" +
        '    target["k" + (a * 2000 + b)] = b;\n' +
        "  }\n" +
        "}\n" +
        'print("kept " + Object.keys(target).length);\n',
    );

    // Same shape, small enough that its property storage fits the same budget.
    const bounded = join(tmp, "properties-bounded.js");
    writeFileSync(
      bounded,
      'const keys = Array.from({ length: 20000 }, (_, i) => "k" + i);\n' +
        "const target = {};\n" +
        "for (const k of keys) {\n" +
        "  target[k] = 1;\n" +
        "}\n" +
        'print("kept " + keys.length);\n',
    );

    const refused = await runWithPeakRss([
      BARE,
      "--max-memory=16777216",
      runaway,
    ]);
    if (refused.exitCode === 0)
      throw new Error(
        `Property growth past the budget was permitted:\n${refused.output}`,
      );
    if (!/exceeds the configured memory limit/i.test(refused.output))
      throw new Error(`Expected a memory-budget error, got:\n${refused.output}`);
    // Measured ~80 MiB. The ceiling is far above that and far below the
    // ~1 GB the same 4M-property loop reaches when nothing refuses it — most
    // of what is resident here is descriptor and key-string storage the
    // budget never sees (ADR 0106 Amendment 1), not the entry array the gate
    // does bound.
    //
    // The collecting gate (ADR 0110) left this figure unchanged: measured on
    // one machine, production builds, before -> after: 73.8 -> 73.9 MiB. The
    // run is refused an 18,874,272-byte doubling both before and after.
    assertPeakRssBelow(refused, "refused property growth", 384 * 1024 * 1024);

    const permitted = Bun.spawnSync([BARE, "--max-memory=16777216", bounded], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const permittedOut = permitted.stdout.toString() + permitted.stderr.toString();
    if (permitted.exitCode !== 0 || !permittedOut.includes("kept 20000"))
      throw new Error(`Property growth within budget was refused:\n${permittedOut}`);
  } finally {
    clean(tmp);
  }
});

// Spreading the same properties across many objects once escaped the budget:
// ADR 0106 Amendment 1 measured it running to completion at about five times
// the limit. Each object past 64 properties has a dictionary shape, and shapes
// now count against the limit (ADR 0202), so the aggregate is refused too,
// before the process holds far more than the limit.
await section("Memory budget: aggregated small-object growth is bounded (ADR 0202)...", async () => {
  const tmp = makeTmp();
  try {
    const distributed = join(tmp, "properties-distributed.js");
    writeFileSync(
      distributed,
      'const outer = Array.from({ length: 4000 }, (_, i) => i);\n' +
        'const inner = Array.from({ length: 120 }, (_, i) => "k" + i);\n' +
        "const sink = [];\n" +
        "for (const a of outer) {\n" +
        "  const o = {};\n" +
        "  for (const k of inner) o[k] = a;\n" +
        "  sink.push(o);\n" +
        "}\n" +
        'print("objects " + sink.length);\n',
    );

    const run = await runWithPeakRss([BARE, "--max-memory=16777216", distributed]);
    if (run.exitCode !== 1 || run.output.includes("objects 4000") ||
        !run.output.includes("Allocation failed: GC heap size exceeds the configured memory limit"))
      throw new Error(`Distributed property growth should be refused by the memory limit:\n${run.output}`);
    // Measured ~37 MB, the process's own ~20 MB included, against ~80 MB when
    // the shapes were not counted. The ceiling is four times the 16 MiB budget.
    assertPeakRssBelow(run, "distributed property growth", 64 * 1024 * 1024);
  } finally {
    clean(tmp);
  }
});

// With --max-stack=0 nothing bounds a bytecode recursion but the memory
// ceiling, so the VM stacks are charged to it (ADR 0130). They were neither
// charged nor gated before, and this script grew until the kernel's OOM
// killer stopped it (#1472). The refusal must be a catchable RangeError, and
// the charge must be given back once the recursion has unwound: the 24 MiB
// ArrayBuffer after it does not fit beside the ~44 MiB the stacks hold at the
// refusal. --max-instructions is only the backstop that keeps a regression
// from taking the CI host with it: the refusal needs about 1M instructions
// here, while 4M without one reach ~800k frames and ~340 MiB resident, which
// fails the RSS ceiling below.
//
// The ceiling must also bound what the process holds when the RangeError
// fires (ADR 0132): the thread's call-stack and
// execution-context records are charged with the stacks, every stack is
// charged for its capacity, and a growth leaves room under the ceiling to copy
// the largest stack. Peak RSS is compared with an idle run of the same binary,
// so that the bound does not depend on how much a platform's runtime and
// libraries take before the script starts.
await section("Memory budget: unbounded bytecode recursion is refused at the ceiling...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "recursion.js");
    writeFileSync(
      file,
      "let d = 0;\n" +
        "const f = () => { d++; f(); };\n" +
        'try { f(); } catch (e) { console.log(e.constructor.name + ": " + e.message + " at " + d); }\n' +
        "const buffer = new ArrayBuffer(24 * 1024 * 1024);\n" +
        'console.log("after " + buffer.byteLength);\n',
    );

    const run = await runWithPeakRss([
      RUNNER,
      "--max-stack=0",
      "--max-memory=64MiB",
      "--max-instructions=4000000",
      file,
    ]);
    if (run.exitCode !== 0)
      throw new Error(`Unbounded recursion did not end in a caught RangeError (exit ${run.exitCode}):\n${run.output}`);
    const refused = run.output.match(/RangeError: Maximum call stack size exceeded at (\d+)/);
    if (!refused)
      throw new Error(`Expected a caught "Maximum call stack size exceeded" RangeError:\n${run.output}`);
    // Measured at 177,478 frames. A refusal far earlier would come from
    // something other than the ceiling.
    if (Number(refused[1]) < 100000)
      throw new Error(`Recursion was refused at depth ${refused[1]}, far short of the 64 MiB ceiling:\n${run.output}`);
    if (!run.output.includes(`after ${24 * 1024 * 1024}`))
      throw new Error(`The stacks kept their charge after the recursion unwound:\n${run.output}`);
    const idle = join(tmp, "idle.js");
    writeFileSync(idle, 'console.log("idle");\n');
    const idleRun = await runWithPeakRss([RUNNER, "--max-stack=0", "--max-memory=64MiB", idle]);
    if (idleRun.exitCode !== 0) throw new Error(`An idle run failed (exit ${idleRun.exitCode}):\n${idleRun.output}`);
    // Measured 69.4 to 70.3 MiB above an idle run's 11.0 to 11.3 MiB over 12
    // runs on Linux x64, 1.09 times the ceiling. Before the call-stack records
    // and the stack copies were charged, the same run held 132 MiB above it,
    // 2.07 times the ceiling. The bound leaves 13 MiB for other platforms'
    // allocators and page sizes.
    if (idleRun.peakRssBytes !== null)
      assertPeakRssBelow(
        run,
        "unbounded bytecode recursion, above an idle run",
        idleRun.peakRssBytes + 1.3 * 64 * 1024 * 1024,
      );

    // A heap that fills most of the ceiling must not turn an ordinary
    // recursion into a stack overflow: small stacks may still grow into the
    // memory-pressure reserve that a deep recursion is kept out of.
    const heavy = join(tmp, "heavy-heap.js");
    writeFileSync(
      heavy,
      "const big = new ArrayBuffer(56 * 1024 * 1024);\n" +
        "const f = (n) => (n === 0 ? 0 : 1 + f(n - 1));\n" +
        'console.log("depth " + f(1000) + " " + big.byteLength);\n',
    );
    const heavyRun = Bun.spawnSync([RUNNER, "--max-memory=64MiB", heavy], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const heavyOut = heavyRun.stdout.toString() + heavyRun.stderr.toString();
    if (heavyRun.exitCode !== 0 || !heavyOut.includes(`depth 1000 ${56 * 1024 * 1024}`))
      throw new Error(`A 1000-deep recursion beside a 56 MiB heap was refused under a 64 MiB ceiling:\n${heavyOut}`);

    // A generator is charged for the frame it suspends, and gives the charge
    // back when it finishes rather than when the collector frees it.
    const generators = join(tmp, "generators.js");
    writeFileSync(
      generators,
      "const source = { *make(seed) { const a = seed + 1; const b = a * 2; yield a + b; yield b; } };\n" +
        "const all = Array.from({ length: 2000 }, (_, i) => source.make(i));\n" +
        "for (const g of all) g.next();\n" +
        "Goccia.gc();\n" +
        "const suspended = Goccia.gc.bytesAllocated;\n" +
        "for (const g of all) { g.next(); g.next(); }\n" +
        "Goccia.gc();\n" +
        'console.log("released " + (suspended - Goccia.gc.bytesAllocated));\n' +
        // Default parameters give a generator a frame before its first
        // resume; return() before that start must give it back too.
        "const preset = { *make(seed = 1, other = seed * 2) { yield seed + other; } };\n" +
        "const fresh = Array.from({ length: 2000 }, (_, i) => preset.make(i));\n" +
        "Goccia.gc();\n" +
        "const created = Goccia.gc.bytesAllocated;\n" +
        "for (const g of fresh) g.return(0);\n" +
        "Goccia.gc();\n" +
        'console.log("unstarted " + (created - Goccia.gc.bytesAllocated));\n',
    );
    const generatorRun = Bun.spawnSync([RUNNER, generators], {
      stdout: "pipe",
      stderr: "pipe",
    });
    const generatorOut = generatorRun.stdout.toString() + generatorRun.stderr.toString();
    const released = generatorOut.match(/released (-?\d+)/);
    // Each suspended frame holds at least its receiver, its argument and two
    // locals, 64 bytes; measured 128 bytes a generator.
    if (generatorRun.exitCode !== 0 || !released || Number(released[1]) < 2000 * 64)
      throw new Error(`Finished generators kept the charge for their suspended frames:\n${generatorOut}`);
    const unstarted = generatorOut.match(/unstarted (-?\d+)/);
    // Measured 96 bytes a generator.
    if (!unstarted || Number(unstarted[1]) < 2000 * 48)
      throw new Error(`Generators returned before their first resume kept their frame charge:\n${generatorOut}`);

    // The engine does not charge its stacks or exception handlers to the ceiling: they
    // are fixed per engine, outside the collected heap the limit bounds
    // (docs/garbage-collector.md, "What the ceiling does not bound"; ADR 0185),
    // so the old engine's per-handler charge (ADR 0132) has nothing to measure.
  } finally {
    clean(tmp);
  }
});
// ── Sandbox mode engine options (WP-5) ─────────────────────────────────
//
// Sandbox mode builds its own engine, because it needs its own module
// resolver. The sandbox runner it replaced once built it without applying the
// engine options, so the mode whose entire purpose is running untrusted code
// silently ignored its own resource and network policy flags. These assert
// the flags reach the engine, and — for the budget — that the refusal is a
// refusal rather than a broken gate that rejects everything.

await section("Runner sandbox mode: --max-memory bounds the sandboxed program...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, [
      {
        path: "/alloc.js",
        // 32 MB of pointer storage in one step: enough to sit either side
        // of the two budgets below, small enough that the permitted arm
        // allocates it in milliseconds rather than seconds.
        text: "const a = new Array(4000000); console.log('len ' + a.length);\n",
      },
    ]);

    const refused = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/alloc.js", "--max-memory=8388608"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const refusedOut = refused.stdout.toString() + refused.stderr.toString();
    if (refused.exitCode === 0)
      throw new Error(`Sandbox allocation past the budget was permitted:\n${refusedOut}`);
    if (!/memory limit exceeded/i.test(refusedOut))
      throw new Error(`Expected a sandbox memory-budget error, got:\n${refusedOut}`);

    // The same script under a budget that accommodates it must still run,
    // otherwise the option is not applied so much as the runner is broken.
    const permitted = Bun.spawnSync(
      [RUNNER, "--copy", `${tree}=/`, "--entry=/alloc.js", "--max-memory=67108864"],
      { stdout: "pipe", stderr: "pipe" },
    );
    const permittedOut = permitted.stdout.toString() + permitted.stderr.toString();
    if (permitted.exitCode !== 0 || !permittedOut.includes("len 4000000"))
      throw new Error(`Sandbox allocation within budget was refused:\n${permittedOut}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: --allow-net and --deny-net reach the sandboxed fetch...", async () => {
  const tmp = makeNativeTmp();
  try {
    // Port 1 on loopback needs no server: a refused request never dispatches,
    // an allowed one fails at connect.
    const fetchScript = (url: string): string =>
      [
        "try {",
        `  await fetch('${url}');`,
        "  console.log('no-error');",
        "} catch (error) {",
        "  console.log('err:' + error.message);",
        "}",
      ].join("\n");
    const tree = writeSandboxTree(tmp, [
      { path: "/address.js", text: fetchScript("http://127.0.0.1:1/") },
      { path: "/name.js", text: fetchScript("http://localhost:1/") },
    ]);
    const run = (file: string, flags: string[]): { exitCode: number | null; out: string } => {
      const proc = Bun.spawnSync(
        [RUNNER, "--copy", `${tree}=/`, `--entry=${file}`, "--source-type=module", ...flags],
        { stdout: "pipe", stderr: "pipe" },
      );
      return { exitCode: proc.exitCode, out: proc.stdout.toString() + proc.stderr.toString() };
    };
    // Asserted positively: a reaching arm has to prove the request got to the
    // connect, because an absent refusal is also what a script that never ran
    // produces.
    const expectConnect = (label: string, result: { exitCode: number | null; out: string }, endpoint: RegExp) => {
      if (result.exitCode !== 0 || !endpoint.test(result.out))
        throw new Error(`Sandbox fetch ${label} should reach the connect, got (exit ${result.exitCode}):\n${result.out}`);
    };
    const ipv4 = /err:Failed to connect to 127\.0\.0\.1:1 /;
    const loopback = /err:Failed to connect to (127\.0\.0\.1|\[::1\]):1 /;
    // A refusal is a PermissionDenied carrying the guest-visible scope.
    const expectRefused = (label: string, result: { exitCode: number | null; out: string }, scope: string) => {
      if (result.exitCode !== 0 || !result.out.includes(`err:net: ${scope}`))
        throw new Error(`Sandbox fetch ${label} should be refused by the net capability, got (exit ${result.exitCode}):\n${result.out}`);
    };

    // Deny by default: no grant, no request.
    expectRefused("without --allow-net", run("/address.js", []), "127.0.0.1:1");
    // An explicit IP allow names the private address, so it reaches it.
    expectConnect("with --allow-net=127.0.0.1", run("/address.js", ["--allow-net=127.0.0.1"]), ipv4);
    expectConnect(
      "with --allow-net=127.0.0.1,private",
      run("/address.js", ["--allow-net=127.0.0.1,private"]),
      ipv4,
    );
    // --deny-net=private refuses private destinations even when the IP is allowed.
    expectRefused(
      "with --deny-net=private",
      run("/address.js", ["--allow-net=127.0.0.1", "--deny-net=private"]),
      "127.0.0.1:1",
    );
    // A host name that resolves to a private address is refused unless
    // private destinations are granted.
    expectRefused("to a privately-resolving name", run("/name.js", ["--allow-net=localhost"]), "localhost:1");
    expectConnect(
      "to a privately-resolving name with --allow-net=private",
      run("/name.js", ["--allow-net=localhost,private"]),
      loopback,
    );

    // The removed flags name their replacements.
    for (const [flag, replacement] of [
      ["--fetch-deny-private-ranges", "--allow-net=private"],
      ["--allowed-host=127.0.0.1", "--allow-net="],
    ] as const) {
      const removed = run("/address.js", [flag]);
      if (removed.exitCode !== 2 || !removed.out.includes("was removed") || !removed.out.includes(replacement))
        throw new Error(`Sandbox ${flag} should exit 2 naming ${replacement}, got (exit ${removed.exitCode}):\n${removed.out}`);
    }
  } finally {
    clean(tmp);
  }
});

// ── Fetch across a nested runScript ────────────────────────────────────
//
// Every engine on the runner thread shares one fetch manager. The nested
// child's teardown used to free it outright: the parent's next fetch then ran
// on a lazily recreated manager with the default policy (private ranges
// allowed again, default body ceiling), and a parent resuming inside the
// freed manager's own wait loop hung or aborted in glibc. Async spawns, with
// a kill timer, because a hang is one of the failures under test and the
// body-limit arm needs this process's event loop free to serve the response.

const runNestedFetchSandbox = async (
  files: Record<string, string>,
  extraArgs: string[],
): Promise<{ exitCode: number | null; stdout: string; combined: string; timedOut: boolean }> => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, files);
    const proc = Bun.spawn(
      [
        RUNNER,
        "--copy",
        `${tree}=/`,
        "--entry=/main.js",
        "--source-type=module",
        "--allow-net=127.0.0.1,localhost",
        ...extraArgs,
      ],
      { stdout: "pipe", stderr: "pipe" },
    );
    let timedOut = false;
    const timer = setTimeout(() => {
      timedOut = true;
      proc.kill();
    }, 20_000);
    try {
      const [exitCode, stdout, stderr] = await Promise.all([
        proc.exited,
        new Response(proc.stdout).text(),
        new Response(proc.stderr).text(),
      ]);
      return {
        exitCode,
        stdout: normalizeLineEndings(stdout).trim(),
        combined: stdout + stderr,
        timedOut,
      };
    } finally {
      clearTimeout(timer);
    }
  } finally {
    clean(tmp);
  }
};

const NESTED_FETCH_CHILD = "console.log('child ran');\n";
// `localhost` passes the net capability's name check, so the request is
// dispatched and the private-range refusal happens on the worker, against the
// address the name resolved to, under the requesting engine's own set.
const PRIVATE_DENIAL = "net: localhost:1";
const fetchPort1Lines = (label: string): string[] => [
  "try {",
  "  await fetch('http://localhost:1/');",
  `  console.log('${label}:no-error');`,
  "} catch (error) {",
  `  console.log('${label}:' + error.message);`,
  "}",
];

await section("Runner sandbox mode: a nested runScript child inherits its set silently and its fetch events name the child...", async () => {
  // A child inherits its parent's capability set, so like a ShadowRealm child
  // it reports no capabilities.effective of its own. The worker's address
  // check for the child's request is pumped by the parent, but belongs to the
  // child's fetch() call.
  const tmp = makeNativeTmp();
  try {
    const main = [
      "import { runScript } from 'goccia';",
      "runScript('/child.js');",
      "",
    ].join("\n");
    const child = [
      "const pending = fetch('http://localhost:1/');",
      "pending.catch(() => {});",
      "",
    ].join("\n");
    const audit = join(tmp, "nested.jsonl");
    const run = await runNestedFetchSandbox(
      { "/main.js": main, "/child.js": child },
      [`--audit-log=${audit}`],
    );
    if (run.timedOut || run.exitCode !== 0)
      throw new Error(`nested run should exit 0: ${run.combined}`);
    const { effective, events } = readCapabilityEvents(audit);
    if (effective.length !== 1)
      throw new Error(`only the root engine should report its set: ${JSON.stringify(effective)}`);
    const fetchEvents = events.filter((event) => event.kind.startsWith("net."));
    if (fetchEvents.length === 0 ||
        fetchEvents.some((event) => event.source?.file !== "/child.js"))
      throw new Error(`the child's fetch events should name /child.js: ${JSON.stringify(fetchEvents)}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a nested runScript leaves the parent's --deny-net=private in place...", async () => {
  const main = [
    "import { runScript } from 'goccia';",
    "const child = runScript('/child.js');",
    "console.log('child ok ' + child.ok);",
    ...fetchPort1Lines("after"),
  ].join("\n");
  const run = await runNestedFetchSandbox(
    { "/main.js": main, "/child.js": NESTED_FETCH_CHILD },
    ["--deny-net=private"],
  );
  if (run.timedOut || run.exitCode !== 0)
    throw new Error(`runScript then fetch should exit 0 (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
  if (!run.stdout.includes("child ok true"))
    throw new Error(`the nested child should run, got:\n${run.combined}`);
  if (!run.stdout.includes(`after:${PRIVATE_DENIAL}`))
    throw new Error(`SECURITY: the parent's private-range denial was lost after a nested runScript, got:\n${run.combined}`);
});

await section("Runner sandbox mode: a nested runScript leaves the parent's --max-fetch-bytes in place...", async () => {
  const body = "x".repeat(64);
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    fetch() {
      return new Response(body, { status: 200 });
    },
  });
  try {
    const url = `http://127.0.0.1:${server.port}/`;
    const main = [
      "import { runScript } from 'goccia';",
      "runScript('/child.js');",
      "try {",
      `  const response = await fetch('${url}');`,
      "  console.log('after:status ' + response.status);",
      "} catch (error) {",
      "  console.log('after:' + error.message);",
      "}",
    ].join("\n");
    const run = await runNestedFetchSandbox(
      { "/main.js": main, "/child.js": NESTED_FETCH_CHILD },
      ["--max-fetch-bytes=16"],
    );
    if (run.timedOut || run.exitCode !== 0)
      throw new Error(`runScript then fetch should exit 0 (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
    if (!/after:HTTP response (body )?exceeds 16 byte limit/.test(run.stdout))
      throw new Error(`SECURITY: the parent's response-body ceiling was lost after a nested runScript, got:\n${run.combined}`);
  } finally {
    server.stop(true);
  }
});

await section("Runner sandbox mode: a fetch followed by a nested runScript completes...", async () => {
  const main = [
    "import { runScript } from 'goccia';",
    ...fetchPort1Lines("before"),
    "const child = runScript('/child.js');",
    "console.log('child ok ' + child.ok);",
    "console.log('done');",
  ].join("\n");
  const run = await runNestedFetchSandbox(
    { "/main.js": main, "/child.js": NESTED_FETCH_CHILD },
    ["--deny-net=private"],
  );
  if (run.timedOut || run.exitCode !== 0)
    throw new Error(`fetch then runScript should exit 0 (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
  for (const expected of [`before:${PRIVATE_DENIAL}`, "child ok true", "done"])
    if (!run.stdout.includes(expected))
      throw new Error(`fetch then runScript should print ${JSON.stringify(expected)}, got:\n${run.combined}`);
});

await section("Runner sandbox mode: fetch, nested runScript, fetch completes without a crash...", async () => {
  const main = [
    "import { runScript } from 'goccia';",
    ...fetchPort1Lines("before"),
    "runScript('/child.js');",
    ...fetchPort1Lines("after"),
    "console.log('done');",
  ].join("\n");
  for (const [policyArgs, expectedError] of [
    [["--deny-net=private"], /net: localhost:1/],
    [[], /Failed to connect to (127\.0\.0\.1|\[::1\]):1 /],
  ] as const) {
    const run = await runNestedFetchSandbox(
      { "/main.js": main, "/child.js": NESTED_FETCH_CHILD },
      [...policyArgs],
    );
    const label = policyArgs.join(" ") || "(default policy)";
    if (run.timedOut || run.exitCode !== 0)
      throw new Error(`${label}: fetch, runScript, fetch should exit 0 (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
    for (const phase of ["before", "after"])
      if (!new RegExp(`^${phase}:${expectedError.source}`, "m").test(run.stdout))
        throw new Error(`${label}: ${phase} should report ${expectedError}, got:\n${run.combined}`);
    if (!run.stdout.includes("done"))
      throw new Error(`${label}: fetch, runScript, fetch did not finish:\n${run.combined}`);
  }
});

await section("Runner sandbox mode: a failing nested runScript keeps the parent's in-flight fetch...", async () => {
  // A failed run discards its engine's pending requests, which used to mean
  // every request on the thread. The parent's request is still in flight
  // across the whole nested run and must settle afterwards with the parent's
  // policy. The child starts no request of its own: a request abandoned at
  // process exit can crash its still-running worker, independently of this
  // fix, which would make this section flaky. The native fetch runtime
  // extension test covers a discard that drops only the child's requests.
  const child = "throw new Error('child failed');\n";
  const main = [
    "import { runScript } from 'goccia';",
    "const pending = fetch('http://localhost:1/parent');",
    "const child = runScript('/child.js');",
    "console.log('child ok ' + child.ok);",
    "try {",
    "  await pending;",
    "  console.log('parent:no-error');",
    "} catch (error) {",
    "  console.log('parent:' + error.message);",
    "}",
  ].join("\n");
  const run = await runNestedFetchSandbox(
    { "/main.js": main, "/child.js": child },
    ["--deny-net=private"],
  );
  if (run.timedOut || run.exitCode !== 0)
    throw new Error(`the parent should finish (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
  if (!run.stdout.includes("child ok false"))
    throw new Error(`the nested child should fail, got:\n${run.combined}`);
  if (!run.stdout.includes(`parent:${PRIVATE_DENIAL}`))
    throw new Error(`the parent's in-flight fetch should settle under its own policy, got:\n${run.combined}`);
});

await section("Runner sandbox mode: a parent's fetch that completes during a nested runScript settles in the parent...", async () => {
  // The fetch completion pump serves the whole thread, so the child's own
  // wait settles the parent's promise. Everything that follows from that —
  // the parent's reactions, and the job that calls a thenable response's
  // `then` — still belongs to the parent. The child's request is held back
  // so that it is still waiting when the parent's response arrives.
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    async fetch(request) {
      const path = new URL(request.url).pathname;
      if (path === "/slow")
        await Bun.sleep(300);
      return new Response(path.slice(1), { status: 200 });
    },
  });
  try {
    const base = `http://127.0.0.1:${server.port}`;
    const main = [
      "import { runScript } from 'goccia';",
      "const results = [];",
      "for (const [script, thenable] of [['/child.js', false], ['/failing.js', false], ['/child.js', true]]) {",
      "  const order = [];",
      "  if (thenable)",
      "    Response.prototype.then = ({",
      "      then(resolve) {",
      "        delete Response.prototype.then;",
      "        order.push('thenable');",
      "        console.log('parent thenable job');",
      "        resolve(this);",
      "      },",
      "    }).then;",
      `  const settled = fetch('${base}/fast').then((response) => response.text())`,
      "    .then((text) => { order.push('fetched:' + text); console.log('parent fetch job'); });",
      "  const child = runScript(script);",
      "  order.push('returned');",
      "  await settled;",
      "  results.push({ script, ok: child.ok, stdout: child.stdout, order });",
      "}",
      "console.log(JSON.stringify(results));",
    ].join("\n");
    const files = {
      "/main.js": main,
      "/child.js": `const response = await fetch('${base}/slow'); console.log('child: ' + (await response.text()));`,
      // Awaited before the throw: a request abandoned at process exit can
      // crash its still-running worker.
      "/failing.js": `await fetch('${base}/slow'); throw new Error('child failed');`,
    };
    const expected = [
      { script: "/child.js", ok: true, stdout: "child: slow\n", order: ["returned", "fetched:fast"] },
      { script: "/failing.js", ok: false, stdout: "", order: ["returned", "fetched:fast"] },
      { script: "/child.js", ok: true, stdout: "child: slow\n", order: ["returned", "thenable", "fetched:fast"] },
    ];
    const run = await runNestedFetchSandbox(files, []);
    if (run.timedOut || run.exitCode !== 0)
      throw new Error(`the parent should finish (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
    const lines = run.stdout.split("\n");
    let results: { script: string; ok: boolean; stdout: string; order: string[] }[];
    try {
      results = JSON.parse(lines[lines.length - 1]);
    } catch {
      throw new Error(`the parent should end with its results, got:\n${run.combined}`);
    }
    // The child's stdout uses the platform's line ending.
    const observed = results.map((result) => ({ ...result, stdout: normalizeLineEndings(result.stdout) }));
    if (JSON.stringify(observed) !== JSON.stringify(expected))
      throw new Error(`the parent's fetch jobs should run in the parent after each child returns, got: ${JSON.stringify(results)}`);
  } finally {
    server.stop(true);
  }
});

await section("Runner: a fetch awaited after a top-level await that settles at once still completes (#1559)...", async () => {
  // The entry's first await settles at once, so the rest of its body runs as
  // a job inside the run's final idle wait. A fetch started there used to be
  // left in flight when that wait returned: the run printed `a` and exited 0.
  // Every path that runs the entry as an async module — sandbox mode, and
  // host mode while the interpreter existed — dropped it.
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    async fetch() {
      // Never already answered when the run first looks for pending work.
      await Bun.sleep(50);
      return new Response("hello", { status: 200 });
    },
  });
  const url = `http://127.0.0.1:${server.port}/`;
  const fetchTail = [
    "console.log('a');",
    `const response = await fetch('${url}');`,
    "console.log('b ' + response.status + ' ' + (await response.text()));",
    "console.log('c');",
  ];
  const completes = ["a", "b 200 hello", "c"];
  const variants: { name: string; main: string; expected: string[]; hostToo: boolean }[] = [
    { name: "await Promise.resolve()", main: ["await Promise.resolve();", ...fetchTail].join("\n"), expected: completes, hostToo: true },
    { name: "await import('./j.js')", main: ["const j = (await import('./j.js')).default;", "console.log('j ' + j);", ...fetchTail].join("\n"), expected: ["j 42", ...completes], hostToo: true },
    { name: "await import('fs')", main: ["const fs = (await import('fs')).default;", "console.log('fs ' + typeof fs.readFileSync);", ...fetchTail].join("\n"), expected: ["fs function", ...completes], hostToo: false },
    {
      name: "await main()",
      main: ["const main = async () => {", "  await Promise.resolve();", ...fetchTail.map((line) => "  " + line), "};", "await main();"].join("\n"),
      expected: completes,
      hostToo: true,
    },
    {
      name: "fetch().then() after await Promise.resolve()",
      main: [
        "await Promise.resolve();",
        "console.log('a');",
        `fetch('${url}').then((response) => console.log('b ' + response.status));`,
        "console.log('c');",
      ].join("\n"),
      expected: ["a", "c", "b 200"],
      hostToo: true,
    },
  ];
  // Async spawns, so this process's event loop stays free to answer.
  const spawnRunner = async (args: string[]) => {
    const proc = Bun.spawn([RUNNER, ...args], { stdout: "pipe", stderr: "pipe" });
    let timedOut = false;
    const timer = setTimeout(() => {
      timedOut = true;
      proc.kill();
    }, 20_000);
    try {
      const [exitCode, stdout, stderr] = await Promise.all([
        proc.exited,
        new Response(proc.stdout).text(),
        new Response(proc.stderr).text(),
      ]);
      return { exitCode, stdout: normalizeLineEndings(stdout), combined: stdout + stderr, timedOut };
    } finally {
      clearTimeout(timer);
    }
  };
  const runBoth = async (main: string, hostToo: boolean) => {
    const tmp = makeNativeTmp();
    try {
      const tree = writeSandboxTree(tmp, { "/main.js": main, "/j.js": "export default 42;\n" });
      const common = ["--source-type=module", "--allow-net=127.0.0.1"];
      const runs = [{ path: "sandbox", run: await spawnRunner(["--copy", `${tree}=/`, "--entry=/main.js", ...common]) }];
      if (hostToo)
        runs.push({ path: "host", run: await spawnRunner([join(tree, "main.js"), ...common]) });
      return runs;
    } finally {
      clean(tmp);
    }
  };
  // The program's own output, without the host runner's timing report.
  const programLines = (stdout: string) =>
    stdout.split("\n").filter((line) => line !== "" && !line.startsWith("Running script") && !line.startsWith("  "));
  // Every case runs, so one run names every path that drops the fetch.
  const failures: string[] = [];
  try {
    for (const variant of variants) {
      for (const { path, run } of await runBoth(variant.main, variant.hostToo)) {
        const label = `${path}, ${variant.name}`;
        const lines = programLines(run.stdout);
        if (run.timedOut || run.exitCode !== 0)
          failures.push(`${label}: should exit 0 (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
        else if (JSON.stringify(lines) !== JSON.stringify(variant.expected))
          failures.push(`${label}: should print ${JSON.stringify(variant.expected)}, got ${JSON.stringify(lines)}`);
      }
    }
    // A rejected fetch the entry awaits is still the entry's uncaught error.
    const rejected = ["await Promise.resolve();", "console.log('a');", "await fetch('http://127.0.0.1:1/');", "console.log('unreachable');"].join("\n");
    for (const { path, run } of await runBoth(rejected, true)) {
      const label = `${path}, rejected fetch`;
      const lines = programLines(run.stdout);
      if (run.timedOut || run.exitCode === 0 || run.exitCode === null)
        failures.push(`${label}: should exit non-zero (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
      else if (!run.combined.includes("TypeError: Failed to connect to 127.0.0.1:1") || lines[0] !== "a" || lines.includes("unreachable"))
        failures.push(`${label}: should print a, then fail with the fetch's TypeError, got:\n${run.combined}`);
    }
    // An entry still waiting once nothing is left to settle it failed; it
    // never reports a run that stopped partway as a success.
    const unsettled = ["await Promise.resolve();", "console.log('a');", "await new Promise(() => {});", "console.log('unreachable');"].join("\n");
    for (const { path, run } of await runBoth(unsettled, true)) {
      const label = `${path}, unsettled top-level await`;
      const lines = programLines(run.stdout);
      if (run.timedOut || run.exitCode === 0 || run.exitCode === null)
        failures.push(`${label}: should exit non-zero (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
      else if (!run.combined.includes("TypeError: await: Promise did not settle") || lines[0] !== "a" || lines.includes("unreachable"))
        failures.push(`${label}: should print a, then fail with the unsettled-await TypeError, got:\n${run.combined}`);
    }
    // The entry waits on a promise a throwing reaction never settles: the
    // rejection nothing handled is the run's error, not the unsettled await.
    // Host mode awaits synchronously and fails at the await instead, so only
    // the sandbox path runs this case.
    const thrown = [
      "await Promise.resolve();",
      "console.log('a');",
      `await new Promise(() => fetch('${url}').then(() => { throw new Error('boom'); }));`,
      "console.log('unreachable');",
    ].join("\n");
    for (const { path, run } of await runBoth(thrown, false)) {
      const label = `${path}, reaction that throws`;
      const lines = programLines(run.stdout);
      if (run.timedOut || run.exitCode === 0 || run.exitCode === null)
        failures.push(`${label}: should exit non-zero (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
      else if (!run.combined.includes("Error: boom") || run.combined.includes("did not settle") || lines[0] !== "a")
        failures.push(`${label}: should print a, then fail with the reaction's Error: boom, got:\n${run.combined}`);
    }
  } finally {
    server.stop(true);
  }
  if (failures.length > 0)
    throw new Error(`${failures.length} case(s) failed:\n${failures.join("\n")}`);
});

await section("Runner: the idle wait for an Atomics.waitAsync timeout neither delays nor is delayed by a fetch, and does not hold a nested run...", async () => {
  // The scripts time each step from inside and print whether it was prompt.
  // A waiter's timeout is what a slow fetch would have waited out, and the
  // slow endpoint is what a slow waiter would have waited for.
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    async fetch(request) {
      if (new URL(request.url).pathname === "/slow")
        await Bun.sleep(1500);
      return new Response("ok", { status: 200 });
    },
  });
  const url = `http://127.0.0.1:${server.port}/`;
  const prompt = (label: string, start: string) =>
    `console.log('${label} ' + (Date.now() - ${start} < 2000 ? 'prompt' : 'late'));`;
  // A job starts a fetch while a timed waiter is pending: the fetch's response
  // is waited for first, not after the waiter's timeout, and the waiter still
  // times out on time.
  const fetchFirst = [
    "const view = new Int32Array(new SharedArrayBuffer(4));",
    "await Promise.resolve();",
    "const waitStart = Date.now();",
    "const waited = Atomics.waitAsync(view, 0, 0, 3000).value;",
    "const fetchStart = Date.now();",
    `await fetch('${url}');`,
    prompt("fetch", "fetchStart"),
    "const outcome = await waited;",
    "console.log('waiter ' + outcome + ' ' + (Date.now() - waitStart < 4500 ? 'on time' : 'late'));",
  ].join("\n");
  // A waiter that falls due while a slow fetch is in flight settles then, not
  // after the response, so it wins the race.
  const waiterFirst = [
    "const view = new Int32Array(new SharedArrayBuffer(4));",
    "await Promise.resolve();",
    "const raceStart = Date.now();",
    "const winner = await Promise.race([",
    "  Atomics.waitAsync(view, 0, 0, 100).value.then(() => 'waiter'),",
    `  fetch('${url}slow').then(() => 'fetch'),`,
    "]);",
    "console.log('winner ' + winner + ' ' + (Date.now() - raceStart < 1000 ? 'prompt' : 'late'));",
  ].join("\n");
  // A nested run has no waiter of its own and ends without waiting out its
  // caller's.
  const nested = [
    "import { runScript } from 'goccia';",
    "const view = new Int32Array(new SharedArrayBuffer(4));",
    "const waited = Atomics.waitAsync(view, 0, 0, 5000).value;",
    "const childStart = Date.now();",
    "const child = runScript('/child.js');",
    prompt("child", "childStart"),
    "console.log('child ok ' + child.ok);",
    "console.log('waiter ' + (await waited));",
  ].join("\n");
  const failures: string[] = [];
  try {
    for (const [name, files, expected] of [
      ["fetch during a waiter", { "/main.js": fetchFirst }, ["fetch prompt", "waiter timed-out on time"]],
      ["waiter during a slow fetch", { "/main.js": waiterFirst }, ["winner waiter prompt"]],
      ["nested run during a waiter", { "/main.js": nested, "/child.js": "console.log('child ran');\n" }, ["child prompt", "child ok true", "waiter timed-out"]],
    ] as const) {
      const run = await runNestedFetchSandbox({ ...files }, []);
      const label = `sandbox, ${name}`;
      const lines = run.stdout.split("\n").filter((line) => line !== "");
      if (run.timedOut || run.exitCode !== 0)
        failures.push(`${label}: should exit 0 (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
      else if (JSON.stringify(lines) !== JSON.stringify(expected))
        failures.push(`${label}: should print ${JSON.stringify(expected)}, got ${JSON.stringify(lines)}`);
    }
  } finally {
    server.stop(true);
  }
  if (failures.length > 0)
    throw new Error(`${failures.length} case(s) failed:\n${failures.join("\n")}`);
});

await section("Runner: a deadline that elapses while a fetch is pending ends the run, not the fetch...", async () => {
  // A request's socket gives up when the run's deadline does. That used to
  // reach the script as a catchable `TypeError: Invalid HTTP response: no
  // header terminator`, so a script waiting on the network could catch the
  // deadline and run past it, and the process exited 0.
  const tmp = makeNativeTmp();
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    async fetch(request) {
      // `/soon` answers just inside a 500 ms deadline; everything else long
      // after it.
      await Bun.sleep(new URL(request.url).pathname === "/soon" ? 400 : 5000);
      return new Response("late", { status: 200 });
    },
  });
  const spawn = async (command: string[]): Promise<{ exitCode: number | null; output: string }> => {
    const proc = Bun.spawn(command, { stdout: "pipe", stderr: "pipe" });
    const timer = setTimeout(() => proc.kill(), 20_000);
    try {
      const [exitCode, stdout, stderr] = await Promise.all([
        proc.exited,
        new Response(proc.stdout).text(),
        new Response(proc.stderr).text(),
      ]);
      return { exitCode, output: normalizeLineEndings(stdout + stderr) };
    } finally {
      clearTimeout(timer);
    }
  };
  try {
    const url = `http://127.0.0.1:${server.port}/`;
    const awaited = join(tmp, "awaited.mjs");
    writeFileSync(
      awaited,
      [
        "try {",
        `  await fetch("${url}");`,
        '  console.log("fetched");',
        "} catch (error) {",
        '  console.log("caught " + error.name);',
        "}",
        'console.log("ran past the deadline");',
        "",
      ].join("\n"),
    );
    const unawaited = join(tmp, "unawaited.mjs");
    writeFileSync(
      unawaited,
      [`fetch("${url}").catch((error) => console.log("caught " + error.name));`, 'console.log("end of script");', ""].join("\n"),
    );
    // One response arrives inside the deadline and its reaction is slow
    // enough to carry the run across it. The request still pending then must
    // not be handed over as a rejection in the same pump.
    const crossed = join(tmp, "crossed.mjs");
    writeFileSync(
      crossed,
      [
        `fetch("${url}soon").then(() => {`,
        "  // Native calls that do not poll the deadline.",
        '  const blocks = ["a", "b", "c", "d", "e", "f"].map((character) => character.repeat(40000000).length);',
        '  console.log("reaction done " + blocks.length);',
        "});",
        "try {",
        `  await fetch("${url}");`,
        "} catch (error) {",
        '  console.log("caught " + error.name);',
        "}",
        'console.log("ran past the deadline");',
        "",
      ].join("\n"),
    );
    // The request's own deadline is still the request's: it rejects with the
    // signal's reason and the run goes on.
    const signalled = join(tmp, "signalled.mjs");
    writeFileSync(
      signalled,
      [
        "try {",
        `  await fetch("${url}", { signal: AbortSignal.timeout(200) });`,
        "} catch (error) {",
        '  console.log("caught " + error.name);',
        "}",
        'console.log("continued");',
        "",
      ].join("\n"),
    );
    const tree = writeSandboxTree(tmp, [
      {
        path: "/main.js",
        text: [
          'import { runScript } from "goccia";',
          'const child = runScript("/child.js");',
          "console.log(JSON.stringify({ ok: child.ok, failureKind: child.failureKind, stdout: child.stdout }));",
        ].join("\n"),
      },
      {
        path: "/child.js",
        text: `try { await fetch("${url}"); } catch (error) { console.log("caught " + error.name); }\nconsole.log("ran past the deadline");`,
      },
    ]);
    const suite = join(tmp, "deadline.test.js");
    writeFileSync(
      suite,
      [
        'describe("deadlines", () => {',
        '  test("is still waiting on a fetch", async () => {',
        `    try { await fetch("${url}"); } catch (error) { globalThis.caught = error.name; }`,
        "    globalThis.ranPast = true;",
        "  });",
        '  test("runs next", () => { expect([globalThis.caught, globalThis.ranPast]).toEqual([undefined, undefined]); });',
        "});",
        "",
      ].join("\n"),
    );

    const base = ["--source-type=module", "--allow-net=127.0.0.1"];
    for (const [name, file] of [["awaited", awaited], ["unawaited", unawaited], ["crossed", crossed]]) {
      const run = await spawn([RUNNER, file, "--timeout=500", ...base]);
      if (run.exitCode !== 1 || !run.output.includes("file timed out after 500ms") || /caught|ran past|Invalid HTTP response/.test(run.output))
        throw new Error(`Runner (${name}) should end with the timeout, got exit ${run.exitCode}: ${run.output}`);
    }

    const json = await spawn([RUNNER, awaited, "--timeout=500", "--output=json", ...base]);
    const envelope = JSON.parse(json.output);
    if (json.exitCode !== 1 || envelope.ok !== false || envelope.error?.type !== "TimeoutError")
      throw new Error(`Runner should report a TimeoutError in the JSON envelope, got exit ${json.exitCode}: ${JSON.stringify(envelope.error)}`);

    const signal = await spawn([RUNNER, signalled, "--timeout=10000", ...base]);
    if (signal.exitCode !== 0 || !signal.output.includes("caught TimeoutError\ncontinued"))
      throw new Error(`Runner should reject a request at its own signal's deadline and go on, got exit ${signal.exitCode}: ${signal.output}`);

    // A child that is waiting on a fetch when the deadline elapses fails
    // as a timeout, the same result a CPU-bound child gets.
    const sandbox = await spawn([RUNNER, "--copy", `${tree}=/`, "--entry=/main.js", "--timeout=500", ...base]);
    if (!sandbox.output.includes('{"ok":false,"failureKind":"timeout","stdout":""}'))
      throw new Error(`Sandbox child should fail with failureKind "timeout", got exit ${sandbox.exitCode}: ${sandbox.output}`);

    const tests = await spawn([resolve(TESTRUNNER), "-P", suite, "--allow-net=127.0.0.1", "--test-timeout=500", "--no-progress", "--output=json"]);
    const report = JSON.parse(tests.output).files[0];
    if (report.passed !== 1 || report.failed !== 1 || !String(report.failedTests[0]).includes("TIMEOUT after 500ms"))
      throw new Error(`TestRunner should time the waiting test out and run the next one, got ${JSON.stringify({ passed: report.passed, failed: report.failed, failures: report.failedTests })}`);
  } finally {
    server.stop(true);
    clean(tmp);
  }
});

await section("Runner and TestRunner: a timeout that interrupts a blocking Atomics.wait ends the file like any other timeout...", async () => {
  // The interrupted wait freed its waiter but left it in the process-wide
  // waiter list (#1769). The runner then faulted when it shut its thread
  // down, and the test runner's worker cleanup turned the timeout into an
  // integrity fault that skipped every remaining file.
  const tmp = makeTmp();
  try {
    const blocking = [
      "const view = new Int32Array(new SharedArrayBuffer(4));",
      "Atomics.wait(view, 0, 0, 25000);",
      'console.log("ran past the " + "deadline");',
      "",
    ].join("\n");
    const script = join(tmp, "wait.js");
    writeFileSync(script, blocking);
    const run = Bun.spawnSync([resolve(RUNNER), script, "--timeout=300"], { stdout: "pipe", stderr: "pipe", timeout: 60_000 });
    const runOutput = run.stdout.toString() + run.stderr.toString();
    if (run.exitCode !== 1 || !runOutput.includes("file timed out after 300ms") || /Access violation|ran past the deadline/.test(runOutput))
      throw new Error(`Runner should end the blocked wait with the timeout, got exit ${run.exitCode}: ${runOutput}`);

    const json = Bun.spawnSync([resolve(RUNNER), script, "--timeout=300", "--output=json"], { stdout: "pipe", stderr: "pipe", timeout: 60_000 });
    const envelope = JSON.parse(json.stdout.toString());
    if (json.exitCode !== 1 || envelope.ok !== false || envelope.error?.type !== "TimeoutError")
      throw new Error(`Runner should report a TimeoutError in the JSON envelope, got exit ${json.exitCode}: ${json.stdout.toString()}${json.stderr.toString()}`);

    const dir = join(tmp, "suite");
    mkdirSync(dir);
    writeFileSync(
      join(dir, "a-wait.test.js"),
      [
        'describe("atomics wait", () => {',
        '  test("blocks past the file timeout", () => {',
        "    const view = new Int32Array(new SharedArrayBuffer(4));",
        "    Atomics.wait(view, 0, 0, 25000);",
        "  });",
        "});",
        "",
      ].join("\n"),
    );
    writeFileSync(
      join(dir, "b-next.test.js"),
      'describe("next file", () => { test("runs", () => { expect(1 + 1).toBe(2); }); });\n',
    );
    for (const jobs of ["1", "2"]) {
      const proc = Bun.spawnSync(
        [resolve(TESTRUNNER), "-P", dir, `--jobs=${jobs}`, "--timeout=300ms", "--no-progress", "--output=json"],
        { stdout: "pipe", stderr: "pipe", timeout: 60_000 },
      );
      const output = proc.stdout.toString() + proc.stderr.toString();
      const label = `TestRunner (--jobs=${jobs})`;
      if (proc.exitCode !== 1 || output.includes("Integrity fault"))
        throw new Error(`${label} should fail only the waiting file, got exit ${proc.exitCode}: ${output.slice(0, 600)}`);
      const files = JSON.parse(proc.stdout.toString())
        .files.map((file: any) => ({
          file: String(file.fileName).replace(/\\/g, "/").split("/").pop(),
          ok: file.ok,
          passed: file.passed,
          timedOut: String(file.errorMessage ?? "").includes("file timed out after 300ms"),
        }))
        .sort((a: any, b: any) => a.file.localeCompare(b.file));
      const expected = [
        { file: "a-wait.test.js", ok: false, passed: 0, timedOut: true },
        { file: "b-next.test.js", ok: true, passed: 1, timedOut: false },
      ];
      if (JSON.stringify(files) !== JSON.stringify(expected))
        throw new Error(`${label} should time the waiting file out and run the next one, got ${JSON.stringify(files)}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: a parent's fetch timeout that expires during a nested runScript aborts in the parent's realm...", async () => {
  // The parent's AbortSignal.timeout expires while the child runs. It aborts
  // from the parent's own timer task once the parent yields (DOM § 3.2, ADR
  // 0258), not while the child runs, and the TimeoutError it creates must
  // belong to the parent's realm: made in the child's, it failed instanceof in
  // the parent and its constructor ran against the freed child realm.
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    async fetch() {
      await Bun.sleep(3_000);
      return new Response("late", { status: 200 });
    },
  });
  try {
    const url = `http://127.0.0.1:${server.port}/`;
    // A busy wait long enough for the parent's 50 ms timeout to expire while
    // the child runs. An iterator, because while and for(;;) are compat-only.
    const child = [
      "const start = Date.now();",
      "const spin = { [Symbol.iterator]() {",
      "  return { next: () => ({ done: Date.now() - start >= 300, value: 0 }) };",
      "} };",
      "for (const _ of spin) {}",
      "console.log('child waited');",
    ].join("\n");
    const main = [
      "import { runScript } from 'goccia';",
      "const signal = AbortSignal.timeout(50);",
      `const pending = fetch('${url}', { signal });`,
      "const child = runScript('/child.js');",
      "console.log('child ok ' + child.ok + ', parent signal aborted ' + signal.aborted);",
      "try {",
      "  await pending;",
      "  console.log('parent:no-error');",
      "} catch (error) {",
      "  console.log('parent:' + error.name + ' ' + (error instanceof DOMException));",
      "  const again = new (Object.getPrototypeOf(error).constructor)('again');",
      "  console.log('again:' + (again instanceof DOMException));",
      "}",
    ].join("\n");
    const run = await runNestedFetchSandbox(
      { "/main.js": main, "/child.js": child },
      [],
    );
    if (run.timedOut || run.exitCode !== 0)
      throw new Error(`the parent should finish (timed out: ${run.timedOut}, exit ${run.exitCode}):\n${run.combined}`);
    // The first line proves the child's run did not abort the parent's signal:
    // no task of the parent's runs until the parent's script yields.
    for (const expected of ["child ok true, parent signal aborted false", "parent:TimeoutError true", "again:true"])
      if (!run.stdout.includes(expected))
        throw new Error(`the parent's timeout should abort in its own realm, expected ${JSON.stringify(expected)}, got:\n${run.combined}`);
  } finally {
    server.stop(true);
  }
});

// ── Sandbox run failure taxonomy (WP-5) ────────────────────────────────
//
// `runScript` reports why a nested run ended alongside the message that says
// it in prose, so a host orchestrating children can tell a bug from a
// ceiling without matching on text. The property worth pinning is not that
// the field exists: it is that the guest cannot talk its way into
// "host-error". Everything the child steers — its own throw, a path it
// named, a ceiling it ran into — must classify as its own fault or as the
// limit it hit, or the distinction the field exists to draw is gone.

const runSandboxKinds = (
  tree: string,
  extraArgs: string[] = [],
): { stdout: string; exitCode: number | null; combined: string } => {
  const proc = Bun.spawnSync(
    [
      RUNNER,
      "--copy",
      `${tree}=/`,
      "--entry=/main.js",
      "--source-type=module",
      ...extraArgs,
    ],
    { stdout: "pipe", stderr: "pipe" },
  );
  return {
    stdout: normalizeLineEndings(proc.stdout.toString()).trim(),
    exitCode: proc.exitCode,
    combined: proc.stdout.toString() + proc.stderr.toString(),
  };
};

await section("Runner sandbox mode: guest-reachable failures never classify as host faults...", async () => {
  const tmp = makeNativeTmp();
  try {
    const tree = writeSandboxTree(tmp, {
      "/main.js": [
        'import { runScript } from "goccia";',
        'const ok = runScript("/ok.js");',
        'console.log("success:" + ok.failureKind + ":" + ok.ok);',
        'const thrown = runScript("/throw.js");',
        'console.log("throw:" + thrown.failureKind + ":" + thrown.ok);',
        // An entry path the guest picked, which the VFS does not have.
        'const missing = runScript("/absent.js");',
        'console.log("missing:" + missing.failureKind);',
        // A child copy source the guest picked, which the VFS does not have.
        'const badCopy = runScript("/ok.js", { sandbox: true, copy: ["/ok.js", "/absent.txt"] });',
        'console.log("copy:" + badCopy.failureKind);',
        // The nesting ceiling, observed from the frame one level above it.
        'console.log("nesting:" + runScript("/deep.js").stdout.trim());',
      ].join("\n"),
      "/ok.js": 'console.log("child ran");\n',
      "/throw.js": 'throw new Error("boom");\n',
      "/deep.js": [
        'import { runScript } from "goccia";',
        'const child = runScript("/deep.js");',
        "if (child.ok) console.log(child.stdout.trim());",
        'else console.log(child.failureKind);',
      ].join("\n"),
    });

    const expected = [
      "success:none:true",
      "throw:script-error:false",
      "missing:script-error",
      "copy:script-error",
      "nesting:resource-limit",
    ].join("\n");
    const run = runSandboxKinds(tree);
    if (run.exitCode !== 0)
      throw new Error(`Sandbox mode failure-kind run should exit 0, got ${run.exitCode}:\n${run.combined}`);
    if (run.stdout !== expected)
      throw new Error(`Sandbox mode failure kinds should be ${JSON.stringify(expected)}, got:\n${run.stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner sandbox mode: every host-set ceiling reports itself as one...", async () => {
  const tmp = makeNativeTmp();
  try {
    const memoryTree = writeSandboxTree(tmp, {
      "/main.js": [
        'import { runScript } from "goccia";',
        'const child = runScript("/hog.js");',
        'console.log("memory:" + child.failureKind + ":" + child.ok);',
      ].join("\n"),
      "/hog.js": "const a = new Array(4000000); console.log(a.length);\n",
    }, "memory-tree");

    const timeoutTree = writeSandboxTree(tmp, {
      "/main.js": [
        'import { runScript } from "goccia";',
        'const child = runScript("/spin.js");',
        'console.log("timeout:" + child.failureKind + ":" + child.ok);',
      ].join("\n"),
      "/spin.js": "while (true) {}\n",
    }, "timeout-tree");

    // The child sandbox inherits what the parent VFS has left, so a parent
    // that has spent its node quota cannot fill one at all. That refusal
    // raises out of the nested call rather than returning a result, so it is
    // classified by the frame that called it — here, /filler.js.
    const quotaTree = writeSandboxTree(tmp, {
      "/main.js": [
        'import { runScript } from "goccia";',
        'const filler = runScript("/filler.js");',
        'console.log("quota:" + filler.failureKind + ":" + filler.ok);',
        'console.log("filler:" + filler.stdout.trim());',
      ].join("\n"),
      "/filler.js": [
        'import fs from "fs";',
        'import { runScript } from "goccia";',
        'let code = "";',
        'for (const name of Array.from({ length: 200 }, (_, i) => "/f" + i + ".txt")) {',
        '  try { fs.writeFileSync(name, "x"); } catch (error) { code = error.code; }',
        "}",
        'console.log("filled:" + code);',
        'runScript("/ok.js", { sandbox: true, copy: ["/ok.js"] });',
        'console.log("unreachable");',
      ].join("\n"),
      "/ok.js": 'console.log("child ran");\n',
    }, "quota-tree");

    const memory = runSandboxKinds(memoryTree, ["--max-memory=8388608"]);
    if (memory.stdout !== "memory:resource-limit:false")
      throw new Error(`Sandbox mode memory ceiling should classify as a resource limit, got:\n${memory.combined}`);

    // The parent shares the deadline it hands the child, so it may be out
    // of time itself once the child is refused. Its output is captured
    // either way; the exit code is not the assertion.
    const timeout = runSandboxKinds(timeoutTree, [
      "--compat-while-loops",
      "--timeout=300",
    ]);
    if (!containsLine(timeout.stdout, "timeout:timeout:false"))
      throw new Error(`Sandbox mode deadline should classify as a timeout, got:\n${timeout.combined}`);

    const quota = runSandboxKinds(quotaTree, ["--max-fs-nodes=32"]);
    const expectedQuota = ["quota:resource-limit:false", "filler:filled:ENOSPC"].join("\n");
    if (quota.stdout !== expectedQuota)
      throw new Error(`Sandbox mode filesystem quota should classify as a resource limit, got:\n${quota.combined}`);
  } finally {
    clean(tmp);
  }
});

await section("Loader: an imported module's parse warnings never precede a JSON envelope...", async () => {
  const tmp = makeTmp();
  try {
    // JSX in a .js file adds a parse warning ("JSX syntax found in source
    // with a non-JSX extension"). The loader prints it for an imported module
    // on standard output, so a JSON envelope has to be protected from it the
    // way the entry file's own warnings already are.
    writeFileSync(join(tmp, "comp.js"), "const createElement = () => 1;\nexport const a = <div/>;\n");
    const main = join(tmp, "main.mjs");
    writeFileSync(main, 'import { a } from "./comp.js";\nconsole.log(typeof a);\n');
    const entry = join(tmp, "entry.mjs");
    writeFileSync(entry, "console.log(1);\n");
    const source = join(tmp, "source.mjs");
    writeFileSync(source, 'import source m from "./comp.js";\nconsole.log(typeof m);\n');
    const test = join(tmp, "imports.test.js");
    writeFileSync(test, 'import { a } from "./comp.js";\ntest("imports", () => { expect(a).toBe(1); });\n');
    // Setup loads: a JavaScript modules manifest and a globals module that
    // import the warning module before any script runs.
    const manifest = join(tmp, "manifest.js");
    writeFileSync(manifest, 'import { a } from "./comp.js";\nexport default { "virtual:x": { content: "export const y = 1;" } };\n');
    const globals = join(tmp, "globals.js");
    writeFileSync(globals, 'import { a } from "./comp.js";\nexport const g = a;\n');
    const plainTest = join(tmp, "plain.test.js");
    writeFileSync(plainTest, 'test("plain", () => { expect(1).toBe(1); });\n');
    const run = (binary: string, args: string[]) => {
      const proc = Bun.spawnSync([binary, ...args], { stdout: "pipe", stderr: "pipe" });
      return proc.stdout.toString();
    };
    const warning = "Warning: JSX syntax found in source with a non-JSX extension";

    // Control: a plain run prints the warning, for both import forms, so the
    // cases below prove the mute and not an absent warning.
    if (!run(RUNNER, [main]).includes(warning))
      throw new Error("A plain run should print the imported module's warning");
    if (!run(RUNNER, [source, "--experimental-js-module-source"]).includes(warning))
      throw new Error("A plain source-phase import should print the imported module's warning");

    if (!run(RUNNER, [entry, "--modules", manifest]).includes(warning))
      throw new Error("A plain run should print the manifest's imported warning");
    // A config file names the modules, which load through an isolated engine.
    const configGlobals = join(tmp, "globals.config.json");
    writeFileSync(configGlobals, JSON.stringify({ globals: "./globals.js" }));
    const configModules = join(tmp, "modules.config.json");
    writeFileSync(configModules, JSON.stringify({ modules: "./manifest.js" }));
    for (const config of [configGlobals, configModules]) {
      if (!run(RUNNER, [entry, `--config=${config}`]).includes(warning))
        throw new Error(`A plain run with ${config} should print the imported warning`);
    }
    // --deny-read loads the manifest through a loader of its own.
    if (!run(RUNNER, [entry, "--modules", manifest, "--deny-read"]).includes(warning))
      throw new Error("A plain --deny-read run should print the manifest's imported warning");
    if (!run(RUNNER, [entry, "--globals", globals]).includes(warning))
      throw new Error("A plain run should print the globals module's imported warning");

    // A worker thread never prints the warning, in text mode too: the loader's
    // own guard, apart from the JSON-mode mute. One thread runs the same
    // directory with the warnings printed, so the silence is the workers'.
    const dir = join(tmp, "dir");
    mkdirSync(dir);
    for (const name of ["comp.js", "a.mjs", "b.mjs", "c.mjs"])
      writeFileSync(join(dir, name), name === "comp.js" ? readFileSync(join(tmp, "comp.js")) : 'import { a } from "./comp.js";\n');
    const serial = Bun.spawnSync([RUNNER, dir, "--jobs=1"], { stdout: "pipe", stderr: "pipe" });
    if (!serial.stdout.toString().includes(warning))
      throw new Error("A one-thread directory run should print the imported module's warning");
    const parallel = Bun.spawnSync([RUNNER, dir, "--jobs=2"], { stdout: "pipe", stderr: "pipe" });
    const parallelOut = parallel.stdout.toString();
    if (!/with 2 workers/.test(parallelOut) || parallel.exitCode !== 0)
      throw new Error(`A two-job directory run should use workers and succeed, got exit ${parallel.exitCode}:\n${parallelOut.slice(0, 400)}`);
    if (parallelOut.includes(warning))
      throw new Error("A worker thread should not print the imported module's warning");

    const cases: [string, string, string[]][] = [
      ["GocciaRunner --modules manifest --output=json", RUNNER, [entry, "--modules", manifest, "--output=json"]],
      ["GocciaRunner --modules manifest --deny-read --output=json", RUNNER, [entry, "--modules", manifest, "--deny-read", "--output=json"]],
      ["GocciaRunner config globals --output=json", RUNNER, [entry, `--config=${configGlobals}`, "--output=json"]],
      ["GocciaRunner config modules --output=json", RUNNER, [entry, `--config=${configModules}`, "--output=json"]],
      ["GocciaRunner --globals module --output=json", RUNNER, [entry, "--globals", globals, "--output=json"]],
      ["GocciaTestRunner --globals module --output=json", TESTRUNNER, ["-P", plainTest, "--globals", globals, "--output=json"]],
      ["GocciaRunner --output=json", RUNNER, [main, "--output=json"]],
      ["GocciaRunner --output=compact-json", RUNNER, [main, "--output=compact-json"]],
      ["GocciaRunner --output=json --jobs=2", RUNNER, [main, entry, "--output=json", "--jobs=2"]],
      ["GocciaRunner source-phase import --output=json", RUNNER, [source, "--experimental-js-module-source", "--output=json"]],
      ["GocciaTestRunner --output=json", TESTRUNNER, ["-P", test, "--output=json"]],
    ];
    for (const [label, binary, args] of cases) {
      const stdout = run(binary, args);
      let envelope: { ok?: boolean };
      try {
        envelope = JSON.parse(stdout);
      } catch {
        throw new Error(`${label}: stdout should be the JSON envelope alone, got:\n${stdout.slice(0, 400)}`);
      }
      // The fixtures run: an error envelope would also parse.
      if (envelope.ok !== true)
        throw new Error(`${label}: the run should succeed, got:\n${stdout.slice(0, 400)}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Loader: --output=json and --silent mute the goccia:test reporter...", async () => {
  const tmp = makeTmp();
  try {
    // The loader installs goccia:test module-only, so the reporter's
    // assertions object does not exist until this import resolves. The host's
    // mute must still reach it. Failing, todo and skipped tests write the
    // per-test markers; the results block is left on (no showTestResults).
    const source = [
      'import { test, expect, runTests } from "goccia:test";',
      'console.log("from console");',
      'test("fails", () => { expect(1).toBe(2); });',
      'test.todo("later");',
      'test.skip("skipped", () => {});',
      "const result = await runTests();",
      "result.failed;",
      "",
    ].join("\n");
    const first = join(tmp, "first.js");
    const second = join(tmp, "second.js");
    writeFileSync(first, source);
    writeFileSync(second, source);
    const reporterMarkers = ["❌", "📝", "⏸️", "Test Results"];
    const run = (args: string[]) => {
      const proc = Bun.spawnSync([RUNNER, ...args], { stdout: "pipe", stderr: "pipe" });
      return { exitCode: proc.exitCode, stdout: proc.stdout.toString(), stderr: proc.stderr.toString() };
    };

    // Control: the unmuted reporter does write to stdout, so the cases below
    // prove the mute rather than an absent reporter.
    const unmuted = run([first]);
    for (const marker of reporterMarkers) {
      if (!unmuted.stdout.includes(marker))
        throw new Error(`Unmuted goccia:test reporter should print ${marker}, got:\n${unmuted.stdout}`);
    }

    for (const format of ["json", "compact-json"]) {
      for (const files of [[first], [first, second]]) {
        const label = `--output=${format} with ${files.length} file(s)`;
        const muted = run([...files, `--output=${format}`, "--jobs=2"]);
        let json: any;
        try {
          json = JSON.parse(muted.stdout);
        } catch {
          throw new Error(`${label} stdout should be the JSON envelope alone, got:\n${muted.stdout}`);
        }
        if (!json.output.includes("from console"))
          throw new Error(`${label} should still capture console output, got ${json.output}`);
        if (json.files.length !== files.length || json.files.some((file: { result: number }) => file.result !== 1))
          throw new Error(`${label} should still report one failed test for each file, got ${JSON.stringify(json.files.map((file: { result: number }) => file.result))}`);
      }
    }

    const silent = run([first, "--silent"]);
    // A failing guest test does not fail the runner, so a run that stops
    // before runTests() would otherwise pass the checks below untested.
    if (silent.exitCode !== 0)
      throw new Error(`--silent should exit 0, got ${silent.exitCode}:\n${silent.stderr}`);
    for (const marker of reporterMarkers) {
      if (silent.stdout.includes(marker))
        throw new Error(`--silent should mute the goccia:test reporter (${marker}), got:\n${silent.stdout}`);
    }
    if (silent.stdout.includes("from console"))
      throw new Error(`--silent should still mute the console, got:\n${silent.stdout}`);

    // Sandbox mode configures its engines separately.
    const sandboxSilent = run(["--sandbox", first, "--silent"]);
    if (sandboxSilent.exitCode !== 0)
      throw new Error(`--sandbox --silent should exit 0, got ${sandboxSilent.exitCode}:\n${sandboxSilent.stderr}`);
    for (const marker of reporterMarkers) {
      if (sandboxSilent.stdout.includes(marker))
        throw new Error(`--sandbox --silent should mute the goccia:test reporter (${marker}), got:\n${sandboxSilent.stdout}`);
    }
  } finally {
    clean(tmp);
  }
});

await section("Runner: a Symbol completion value is a JSON string, and --print still fails on it...", async () => {
  const tmp = makeTmp();
  try {
    writeFileSync(join(tmp, "symbol.js"), 'Symbol("x");\n');
    const json = Bun.spawnSync([resolve(RUNNER), "symbol.js", "--output=json"], { cwd: tmp, stdout: "pipe", stderr: "pipe" });
    const report = JSON.parse(json.stdout.toString());
    if (json.exitCode !== 0 || report.ok !== true || report.files?.[0]?.result !== "Symbol(x)")
      throw new Error(`--output=json of a Symbol should report result "Symbol(x)", got (exit ${json.exitCode}):\n${json.stdout}${json.stderr}`);
    const print = Bun.spawnSync([resolve(RUNNER), "symbol.js", "--print"], { cwd: tmp, stdout: "pipe", stderr: "pipe" });
    if (print.exitCode !== 1 || !(print.stdout.toString() + print.stderr.toString()).includes("TypeError: Cannot convert a Symbol value to a string"))
      throw new Error(`--print of a Symbol should fail with the TypeError, got (exit ${print.exitCode}):\n${print.stdout}${print.stderr}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner: a globals module and a host-environment provider run under the run's limits...", async () => {
  const tmp = makeTmp();
  try {
    const spin = "const it = { [Symbol.iterator]() { return { next: () => ({ done: false }) }; } };\nfor (const _ of it) {}\n";
    writeFileSync(join(tmp, "globals.js"), spin + "export const a = 1;\n");
    writeFileSync(join(tmp, "env.js"), spin + [
      "export const epochNanoseconds = () => 0n;",
      "export const monotonicNanoseconds = () => 0n;",
      'export const timeZoneIdentifier = () => "UTC";',
      "export const random = () => 0.5;",
      "",
    ].join("\n"));
    writeFileSync(join(tmp, "main.js"), "console.log(1);\n");
    const cases: Array<[string, string[], string]> = [
      ["--globals under --timeout", ["--globals=globals.js", "--timeout=300"], "file timed out after 300ms"],
      ["--globals under --max-instructions", ["--globals=globals.js", "--max-instructions=100000"], "instruction limit"],
      ["--host-environment under --timeout", ["--host-environment=env.js", "--timeout=300"], "timed out"],
    ];
    for (const [label, args, expected] of cases) {
      const started = Date.now();
      const run = Bun.spawnSync([resolve(RUNNER), "main.js", ...args], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 30000 });
      const out = run.stdout.toString() + run.stderr.toString();
      if (run.exitCode !== 1 || !out.includes(expected) || out.includes("\n1\n") || Date.now() - started > 20000)
        throw new Error(`${label} should stop the set-up module with "${expected}", got (exit ${run.exitCode}):\n${out}`);
    }
    // reported as the entry's own timeout is: a TimeoutError in the JSON report
    const json = Bun.spawnSync([resolve(RUNNER), "main.js", "--globals=globals.js", "--timeout=300", "--output=json"], { cwd: tmp, stdout: "pipe", stderr: "pipe", timeout: 30000 });
    const envelope = JSON.parse(json.stdout.toString());
    const error = envelope.files?.[0]?.error ?? envelope.error;
    if (envelope.ok !== false || error?.type !== "TimeoutError")
      throw new Error(`a --globals module that times out should report a TimeoutError, got ${JSON.stringify(error)}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: a test that meets the instruction limit inside a promise job reports the limit...", async () => {
  const tmp = makeTmp();
  try {
    const spin = "const it = { [Symbol.iterator]() { return { next: () => ({ done: false }) }; } };";
    writeFileSync(
      join(tmp, "spin.test.js"),
      `${spin}\ntest("spins after an await", async () => { await Promise.resolve(); for (const _ of it) {} });\n`,
    );
    const run = Bun.spawnSync([resolve(TESTRUNNER), "spin.test.js", "-P", "--max-instructions=100000", "--no-progress"], {
      cwd: tmp,
      stdout: "pipe",
      stderr: "pipe",
      timeout: 30000,
    });
    const out = normalizeLineEndings(run.stdout.toString() + run.stderr.toString());
    if (run.exitCode === 0 || !out.includes("Execution exceeded instruction limit of 100000") || out.includes(": undefined"))
      throw new Error(`the test runner should report the instruction limit, got (exit ${run.exitCode}):\n${out}`);
  } finally {
    clean(tmp);
  }
});

await section("TestRunner: --test-timeout stops every test that runs past it, not only the first...", async () => {
  const tmp = makeTmp();
  try {
    const file = join(tmp, "rearm.test.js");
    writeFileSync(file, [
      "const spin = () => { const it = { [Symbol.iterator]() { return { next: () => ({ done: false }) }; } }; for (const _ of it) {} };",
      'test("first spins", () => { spin(); });',
      'test("second spins", () => { spin(); });',
      'test("third passes", () => { expect(1).toBe(1); });',
      "",
    ].join("\n"));
    const reportPath = join(tmp, "rearm.json");
    const proc = Bun.spawnSync(
      [resolve(TESTRUNNER), file, "-P", "--test-timeout=300", "--no-progress", `--output=${reportPath}`],
      { stdout: "pipe", stderr: "pipe", timeout: 30000 },
    );
    const json = JSON.parse(readFileSync(reportPath, "utf-8"));
    const failures: string[] = json.files?.[0]?.failedTests ?? [];
    if (json.passed !== 1 || json.failed !== 2 || failures.filter((f) => f.includes("TIMEOUT")).length !== 2)
      throw new Error(`expected both spinning tests to time out and the third to pass, got ${json.passed}/${json.failed}: ${failures.join(", ")}\n${proc.stdout}`);
    if (proc.stdout.toString().includes("Unhandled promise rejection"))
      throw new Error(`a timed-out test should fail once, not again as an unhandled rejection:\n${proc.stdout}`);
  } finally {
    clean(tmp);
  }
});

await section("Runner and TestRunner: a cancelled fetch frees its worker slot once its worker finishes...", async () => {
  // A request whose signal aborted, or that a timed-out test left, used to keep one of the 16 worker slots for the
  // rest of the run, so later requests could never start.
  const tmp = makeNativeTmp();
  const server = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    async fetch(request) {
      const path = new URL(request.url).pathname;
      await Bun.sleep(path.startsWith("/slow") ? 300 : path === "/later" ? 900 : 0);
      return new Response("ok");
    },
  });
  try {
    const url = `http://127.0.0.1:${server.port}`;
    const script = join(tmp, "aborted.mjs");
    writeFileSync(script, [
      "const pending = [];",
      "for (const i of Array.from({ length: 15 }, (_, k) => k)) {",
      "  const controller = new AbortController();",
      `  pending.push(fetch("${url}/slow" + i, { signal: controller.signal }).catch(() => "aborted"));`,
      "  controller.abort();",
      "}",
      "await Promise.all(pending);",
      `console.log("later", (await fetch("${url}/later")).status);`,
      `const both = await Promise.allSettled([fetch("${url}/fast"), fetch("${url}/fast")]);`,
      'console.log(both.map((r) => r.status + ":" + (r.value ? r.value.status : String(r.reason))).join(" "));',
      "",
    ].join("\n"));
    // spawned asynchronously: the server answers from this process's event loop
    const run = Bun.spawn([resolve(RUNNER), script, "--allow-net=127.0.0.1"], { stdout: "pipe", stderr: "pipe", timeout: 30000 });
    const out = (await new Response(run.stdout).text()) + (await new Response(run.stderr).text());
    await run.exited;
    if (run.exitCode !== 0 || !out.includes("later 200") || !out.includes("fulfilled:200 fulfilled:200"))
      throw new Error(`fetches after 15 aborted ones should all get a slot, got (exit ${run.exitCode}):\n${out}`);

    const suite = join(tmp, "slots.test.js");
    const lines = ['describe("slots", () => {'];
    for (const i of Array.from({ length: 17 }, (_, k) => k))
      lines.push(`  test("waits ${i}", async () => { await fetch("${url}/slow${i}"); });`);
    // by now the earlier tests' workers have finished (300 ms each, 100 ms per test): their slots are free again
    lines.push(`  test("still fetches", async () => { expect((await fetch("${url}/fast")).status).toBe(200); });`);
    lines.push("});", "");
    writeFileSync(suite, lines.join("\n"));
    const reportPath = join(tmp, "slots.json");
    const tests = Bun.spawn(
      [resolve(TESTRUNNER), suite, "-P", "--allow-net=127.0.0.1", "--test-timeout=100", "--no-progress", `--output=${reportPath}`],
      { stdout: "pipe", stderr: "pipe", timeout: 60000 },
    );
    await new Response(tests.stdout).text();
    await tests.exited;
    const report = JSON.parse(readFileSync(reportPath, "utf-8"));
    const failures: string[] = report.files?.[0]?.failedTests ?? [];
    if (report.failed !== 17 || report.passed !== 1)
      throw new Error(`17 timed-out fetches should leave the last test a slot, got ${report.passed}/${report.failed}: ${failures.join(", ")}`);
  } finally {
    server.stop(true);
    clean(tmp);
  }
});

await section("Runner and TestRunner: throws after super() in a lone process do not fault (#2715)...", async () => {
  // Once any file creates a second realm, FastLoop's opRet hands every return to Execute for the rest of the
  // process, so a run of the whole suite never takes FastLoop's super() return. Each check below runs in a
  // process of its own, with one realm. Every check runs before the section fails, so one run names them all.
  const failures: string[] = [];
  const loneTestFiles = [
    "tests/language/modules/import-defer-symbol-like-keys.js",
    "tests/language/failed-property-write-messages.js",
    "tests/language/classes/derived-super-return-throws.js",
  ];
  for (const file of loneTestFiles) {
    const proc = Bun.spawnSync([resolve(TESTRUNNER), "-P", "--jobs=1", "--no-progress", file], {
      stdout: "pipe",
      stderr: "pipe",
      timeout: 30000,
    });
    const out = normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString());
    if (proc.exitCode !== 0 || out.includes("Engine fault:"))
      failures.push(`lone TestRunner run of ${file} should pass without faulting, got (exit ${proc.exitCode}):\n${out}`);
  }

  const tmp = makeTmp();
  try {
    const script = join(tmp, "super-throw.mjs");
    writeFileSync(
      script,
      [
        "const frozen = Object.freeze({});",
        "class Base { constructor() { return frozen; } }",
        "class Derived extends Base { [Symbol()] = 10; }",
        "let caught = '';",
        "try { new Derived(); } catch (e) { caught = e.name; }",
        "console.log('caught:' + caught);",
        "",
      ].join("\n"),
    );
    const proc = Bun.spawnSync([resolve(RUNNER), script], {
      stdout: "pipe",
      stderr: "pipe",
      timeout: 30000,
    });
    const out = normalizeLineEndings(proc.stdout.toString() + proc.stderr.toString());
    if (proc.exitCode !== 0 || out.includes("Engine fault:") || !out.includes("caught:TypeError"))
      failures.push(`lone Runner script with throw after super() should catch TypeError, got (exit ${proc.exitCode}):\n${out}`);
  } finally {
    clean(tmp);
  }
  if (failures.length > 0) throw new Error(failures.join("\n\n"));
});

process.exit(sections.finish("test-cli-apps.ts"));
