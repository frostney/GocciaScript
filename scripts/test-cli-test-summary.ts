#!/usr/bin/env bun
/** Human-readable test summaries must not coerce realm-less report arrays. */
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "fs";
import { join, resolve } from "path";
import { RUNNER, TESTRUNNER } from "./test-cli/binaries";
import { containsLine, normalizeLineEndings } from "./test-cli/assertions";
import { clean, mkdtemp } from "./test-cli/tmpdir";
import { spawnSync } from "./test-cli/spawn";

export function verifyTestSummary(binary = TESTRUNNER): void {
  const tmp = mkdtemp("goccia-test-summary-");
  try {
    const first = join(tmp, "first.js");
    const second = join(tmp, "second.js");
    for (const jobs of [1, 2]) {
      for (const failing of [false, true]) {
        writeFileSync(first, `test("first result", () => { expect(1).toBe(${failing ? 2 : 1}); });\n`);
        writeFileSync(second, `test("second result", () => { expect(2).toBe(${failing ? 3 : 2}); });\n`);
        const proc = spawnSync([resolve(binary), "-P", "--no-progress", `--jobs=${jobs}`, first, second], {
          stdout: "pipe", stderr: "pipe",
        });
        const output = normalizeLineEndings(proc.stdout.toString());
        const summary = failing ? 'Test "first result": Expected 1 to be 2,Test "second result": Expected 2 to be 3' : "";
        if (proc.exitCode !== (failing ? 1 : 0) ||
            !containsLine(output, `Test Results Failed Tests: ${summary}`) ||
            !containsLine(output, `Test Results Failed: ${failing ? "2 (100.00%)" : "0 (0.00%)"}`) ||
            !containsLine(output, `Test Results Passed: ${failing ? "0 (0.00%)" : "2 (100.00%)"}`)) {
          throw new Error(`Summary mismatch (jobs=${jobs}, failing=${failing}, exit=${proc.exitCode}):\n${output}${proc.stderr.toString()}`);
        }
      }
    }
    const helper = join(tmp, "helper.js");
    writeFileSync(helper, 'export const match = value => expect(value).toMatchInlineSnapshot();\n');
    writeFileSync(first, 'import { match } from "./helper.js"; test("left", () => match("left"));\n');
    writeFileSync(second, 'import { match } from "./helper.js"; test("right", () => match("right"));\n');
    for (const attributed of [false, true]) {
      const paths = attributed ? [first, second, helper] : [first, second];
      const proc = spawnSync([resolve(binary), "-P", "--no-progress", "--update-snapshots", "--jobs=2", ...paths], {
        stdout: "pipe", stderr: "pipe",
      });
      const output = normalizeLineEndings(proc.stdout.toString());
      const summary = output.split("\n").find(line => line.startsWith("Test Results Failed Tests: ")) ?? "";
      if (proc.exitCode !== 1 ||
          summary.split("Conflicting inline snapshots").length !== 2 ||
          !summary.includes("helper.js")) {
        throw new Error(`Finalization summary mismatch (attributed=${attributed}):\n${output}${proc.stderr.toString()}`);
      }
    }
    verifyFailureReasons(binary, tmp);
    verifyMemoryRefusalReasons(binary, tmp);
    verifyLimitReasons(binary, tmp);
    verifyStoppedRunDiagnostics(binary, tmp);
    verifyTodoSuites(binary, tmp);
    verifyStalledTests(binary, tmp);
    verifySoftPromiseMatchers(binary, tmp);
    verifyWaitingIntervals(binary, tmp);
    verifyAbortedSnapshots(binary, tmp);
    verifySoftMessage(binary, tmp);
    verifyMockLocations(binary, tmp);
    verifyAsyncSuites(binary, tmp);
  } finally {
    clean(tmp);
  }
}

/**
 * A file that fails outside a test names its reason in the text summary as the JSON report's failedTests names it,
 * whether or not any test ran (#3545): a describe that throws or times out, a rejected top-level await, a file that
 * does not parse, an import that fails, alone, together and beside a passing file. A file with no test and no failure
 * adds nothing.
 */
function verifyFailureReasons(binary: string, tmp: string): void {
  const files: Record<string, string> = {
    "throws.js": 'describe("broken", () => { throw new Error("in the describe"); });\n',
    "slow.js": 'describe("slow", () => {\n' +
      "  const end = Date.now() + 2000;\n" +
      "  for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: Date.now() > end }) }) }) {}\n" +
      '  test("never collected", () => {});\n' +
      "});\n",
    "rejects.js": 'await Promise.reject(new Error("at the top level"));\ntest("never collected", () => {});\n',
    "unparsed.js": 'test("t", () => { expect(1).toBe(1);\n',
    "imports.js": 'import { x } from "./missing.js";\ntest("t", () => { expect(x).toBe(1); });\n',
    "empty.js": "const nothing = 1;\n",
    "passes.js": 'test("passes", () => { expect(1).toBe(1); });\n',
  };
  for (const [name, source] of Object.entries(files)) writeFileSync(join(tmp, name), source);
  const cases: { files: string[]; reasons: string[] }[] = [
    { files: ["throws.js"], reasons: ['Describe "broken": Error: in the describe'] },
    { files: ["slow.js"], reasons: ['Describe "slow": describe timed out after 100ms'] },
    { files: ["rejects.js"], reasons: ["rejects.js: Error: at the top level"] },
    { files: ["unparsed.js"], reasons: ['unparsed.js: Expected "}" after function body'] },
    { files: ["imports.js"], reasons: ['imports.js: Error: Module not found: "./missing.js"'] },
    { files: ["empty.js"], reasons: [] },
    { files: ["throws.js", "slow.js", "empty.js"],
      reasons: ['Describe "broken": Error: in the describe', 'Describe "slow": describe timed out after 100ms'] },
    { files: ["throws.js", "passes.js"], reasons: ['Describe "broken": Error: in the describe'] },
    { files: ["rejects.js", "throws.js", "passes.js"],
      reasons: ["rejects.js: Error: at the top level", 'Describe "broken": Error: in the describe'] },
  ];
  for (const { files: names, reasons } of cases) {
    for (const jobs of [1, 2]) {
      const args = [resolve(binary), "-P", "--no-progress", "--describe-timeout=100", `--jobs=${jobs}`, ...names];
      const text = spawnSync(args, { stdout: "pipe", stderr: "pipe", cwd: tmp });
      const json = spawnSync([...args, "--output=compact-json"], { stdout: "pipe", stderr: "pipe", cwd: tmp });
      const output = normalizeLineEndings(text.stdout.toString());
      const report = JSON.parse(json.stdout.toString()) as { files: { failedTests: string[] }[] };
      const named = report.files.flatMap(file => file.failedTests);
      const summary = output.split("\n").filter(line => line.startsWith("Test Results Failed Tests:"));
      const expectedExit = reasons.length > 0 ? 1 : 0;
      const expectedSummary = reasons.length > 0 ? [`Test Results Failed Tests: ${reasons.join(",")}`] : [];
      if (text.exitCode !== expectedExit || json.exitCode !== expectedExit ||
          JSON.stringify(named) !== JSON.stringify(reasons) ||
          JSON.stringify(summary) !== JSON.stringify(expectedSummary)) {
        throw new Error(`Failure reasons mismatch (${names.join(" ")}, jobs=${jobs}, text exit=${text.exitCode}, ` +
          `json exit=${json.exitCode}):\nJSON failedTests: ${JSON.stringify(named)}\n${output}${text.stderr.toString()}`);
      }
    }
  }
}

/**
 * A limit that ends a file is named by its own text wherever in the file it was spent (#3579): the file's top level, a
 * describe body, a test, or the globals module or manifest the file is run with (#3624, #3625). The text summary, the
 * JSON report's failedTests, the file's errorMessage and its error object's message agree, with no "Error: " or
 * "RangeError: " that no script threw, and the error object carries the limit's type and names the file that spent
 * it: the test file, or the globals module or manifest.
 * The loop never ends, so the timeout cases do not depend on the machine's speed.
 */
function verifyLimitReasons(binary: string, tmp: string): void {
  const loop = "for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: false }) }) }) {}";
  // keep is read last, so it holds its blocks while the 1 MiB requests are refused, in a function too (ADR 0394)
  const memory = "const keep = []; for (const _ of Array(100000).keys()) { try { keep.push(new Uint8Array(65536)); } " +
    "catch (e) { break; } } for (const _ of Array(100).keys()) { try { new Uint8Array(1048576); } catch (e) {} } keep.length;";
  const place = (body: string): Record<string, string> => ({
    top: `${body}\ntest("never run", () => {});\n`,
    describe: `describe("d", () => { ${body} test("never run", () => {}); });\n`,
    test: `test("t", () => { ${body} });\n`,
  });
  const limits: { flag: string; type: string; text: string; body: string }[] = [
    { flag: "--timeout=300", type: "TimeoutError", text: "file timed out after 300ms", body: loop },
    { flag: "--max-instructions=100000", type: "InstructionLimitError",
      text: "Execution exceeded instruction limit of 100000", body: loop },
    { flag: "--max-memory=16777216", type: "MemoryLimitError", body: memory,
      text: "An allocation of 1048576 bytes does not fit under the memory limit of 16777216 bytes" },
  ];
  type Report = { files: { errorMessage: string; failedTests: string[];
    error: { type: string; message: string; fileName: string | null } | null }[] };
  for (const { flag, type, text, body } of limits) {
    const runs: { name: string; extra: string[]; spent: string }[] = [];
    for (const [where, source] of Object.entries(place(body))) {
      const name = `limit-${where}.js`;
      writeFileSync(join(tmp, name), source);
      runs.push({ name, extra: [], spent: name });
    }
    writeFileSync(join(tmp, "limit-globals.js"), `${body}\nexport const x = 1;\n`);
    writeFileSync(join(tmp, "limit-manifest.js"), `${body}\nexport default {};\n`);
    writeFileSync(join(tmp, "limit-passes.js"), 'test("passes", () => { expect(1).toBe(1); });\n');
    runs.push({ name: "limit-passes.js", extra: ["--globals=limit-globals.js"], spent: "limit-globals.js" });
    // a manifest reaches the same report through another set-up call: one limit shows its file is named there too
    if (flag === limits[0].flag)
      runs.push({ name: "limit-passes.js", extra: ["--modules=limit-manifest.js"], spent: "limit-manifest.js" });
    for (const { name, extra, spent } of runs) {
      const args = [resolve(binary), "-P", "--no-progress", flag, ...extra, name];
      // the loop never ends: a limit that fails to stop it fails the check at the run's own timeout, not hangs it
      const textRun = spawnSync(args, { stdout: "pipe", stderr: "pipe", cwd: tmp, timeout: 60_000 });
      const jsonRun = spawnSync([...args, "--output=compact-json"], { stdout: "pipe", stderr: "pipe", cwd: tmp,
        timeout: 60_000 });
      if (textRun.exitCode === null || jsonRun.exitCode === null)
        throw new Error(`${flag} ${extra.join(" ")} ${name} did not end at its limit within 60 s`);
      const output = normalizeLineEndings(textRun.stdout.toString());
      const entry = (JSON.parse(jsonRun.stdout.toString()) as Report).files[0];
      const reason = `${name}: ${text}`;
      if (textRun.exitCode !== 1 || jsonRun.exitCode !== 1 ||
          !containsLine(output, `Test Results Failed Tests: ${reason}`) ||
          JSON.stringify(entry.failedTests) !== JSON.stringify([reason]) ||
          entry.errorMessage !== text || entry.error?.message !== text || entry.error.type !== type ||
          !(entry.error.fileName ?? "").endsWith(spent)) {
        throw new Error(`Limit reason mismatch (${flag} ${extra.join(" ")} ${name}, text exit=${textRun.exitCode}, ` +
          `json exit=${jsonRun.exitCode}; want ${type} ${JSON.stringify(text)}):\n${JSON.stringify(entry)}\n${output}` +
          textRun.stderr.toString());
      }
    }
  }
}

/**
 * A parallel text run keeps each file's set-up failure to print in file order once the files are done; a run that a
 * file it cannot read stops early prints the failures its files found on stderr all the same, beside the read error
 * on stdout. With two jobs the first two files finish before the third is read, so each names the instruction limit
 * its globals module spent.
 */
function verifyStoppedRunDiagnostics(binary: string, tmp: string): void {
  const loop = "for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: false }) }) }) {}";
  writeFileSync(join(tmp, "stopped-globals.js"), `${loop}\nexport const x = 1;\n`);
  for (const name of ["stopped-a.js", "stopped-b.js"])
    writeFileSync(join(tmp, name), 'test("t", () => {});\n');
  writeFileSync(join(tmp, "stopped-unreadable.js"), Buffer.from([0xff, 0xfe, 0x41, 0x0a]));
  const proc = spawnSync([resolve(binary), "-P", "--no-progress", "--jobs=2", "--max-instructions=100000",
    "--globals=stopped-globals.js", "stopped-a.js", "stopped-b.js", "stopped-unreadable.js"],
    { stdout: "pipe", stderr: "pipe", cwd: tmp });
  const stderr = normalizeLineEndings(proc.stderr.toString());
  const limit = "Fatal error: Execution exceeded instruction limit of 100000";
  const reports = stderr.split(limit).length - 1;
  const stdout = proc.stdout.toString();
  if (proc.exitCode !== 1 || reports !== 2 || !stdout.includes('Invalid UTF-8 at byte 0 in file "stopped-unreadable.js"')) {
    throw new Error(`Stopped run diagnostics mismatch (exit=${proc.exitCode}, ${reports} limit reports on stderr; ` +
      `want 2, and the read error on stdout):\nstderr: ${stderr}\nstdout: ${stdout}`);
  }
}

/**
 * A todo suite's function is called and each test in it is reported todo (#3647): a 📝 line each, counted with the
 * skipped tests in the summary and the JSON report, and an error its function throws fails the file as a describe's
 * does.
 */
function verifyTodoSuites(binary: string, tmp: string): void {
  const file = join(tmp, "todo-suite.js");
  writeFileSync(file, [
    'describe.todo("T", () => {',
    '  test("inner", () => { throw new Error("ran"); });',
    '  describe("n", () => { test("deep", () => { throw new Error("ran"); }); });',
    '});',
    'test.todo("tf", () => { throw new Error("ran"); });',
    'test("after", () => {});',
    '',
  ].join("\n"));
  const proc = spawnSync([resolve(binary), "-P", "--no-progress", file], { stdout: "pipe", stderr: "pipe" });
  const output = normalizeLineEndings(proc.stdout.toString());
  for (const line of ["    📝 inner in T: TODO", "    📝 deep in T > n: TODO", "    📝 tf: TODO",
    "Test Results Run Tests: 4", "Test Results Passed: 1 (25.00%)", "Test Results Skipped: 3 (75.00%)"]) {
    if (proc.exitCode !== 0 || !containsLine(output, line))
      throw new Error(`Todo suite summary mismatch (exit=${proc.exitCode}, want "${line}"):\n${output}${proc.stderr.toString()}`);
  }
  const json = spawnSync([resolve(binary), "-P", "--no-progress", "--output=compact-json", file], { stdout: "pipe", stderr: "pipe" });
  const report = JSON.parse(json.stdout.toString()) as { totalTests: number; passed: number; skipped: number; failed: number };
  if (`${report.totalTests}/${report.passed}/${report.skipped}/${report.failed}` !== "4/1/3/0")
    throw new Error(`Todo suite JSON mismatch: ${json.stdout.toString()}`);
  // a test with a mode of its own keeps it in a todo suite, and so does a nested suite's, whose tests are skipped and
  // its todo tests todo; an only inside a todo suite does not run, though it still skips the rest of the file
  const modes = (only: boolean) => [
    'describe.todo("T", () => {',
    '  test.skip("s", () => {});',
    '  test("t", () => {});',
    '  describe.skip("k", () => { test("ks", () => {}); test.todo("kt"); });',
    ...(only ? ['  describe.only("o", () => { test("ot", () => {}); });'] : []),
    '});',
    'test("after", () => {});',
    '',
  ].join("\n");
  for (const [only, lines] of [
    [false, ["    \u23F8\uFE0F s in T: SKIPPED", "    \u{1F4DD} t in T: TODO", "    \u23F8\uFE0F ks in T > k: SKIPPED",
      "    \u{1F4DD} kt in T > k: TODO", "Test Results Run Tests: 5", "Test Results Passed: 1 (20.00%)"]],
    [true, ["    \u23F8\uFE0F s in T: SKIPPED", "    \u{1F4DD} t in T: TODO", "    \u23F8\uFE0F ks in T > k: SKIPPED",
      "    \u{1F4DD} kt in T > k: TODO", "    \u23F8\uFE0F ot in T > o: SKIPPED", "    \u23F8\uFE0F after: SKIPPED",
      "Test Results Run Tests: 6", "Test Results Passed: 0 (0.00%)"]],
  ] as [boolean, string[]][]) {
    const modesFile = join(tmp, `todo-modes-${only}.js`);
    writeFileSync(modesFile, modes(only));
    const run = spawnSync([resolve(binary), "-P", "--no-progress", modesFile], { stdout: "pipe", stderr: "pipe" });
    const text = normalizeLineEndings(run.stdout.toString());
    for (const line of lines) {
      if (run.exitCode !== 0 || !containsLine(text, line))
        throw new Error(`Todo suite modes mismatch (only=${only}, exit=${run.exitCode}, want "${line}"):\n${text}${run.stderr.toString()}`);
    }
  }
  // a todo suite's function runs under --describe-timeout as any describe's does
  const slow = join(tmp, "todo-slow.js");
  writeFileSync(slow, [
    'describe.todo("T", () => {',
    "  const end = Date.now() + 2000;",
    "  for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: Date.now() > end }) }) }) {}",
    '  test("x", () => {});',
    "});",
    'test("y", () => {});',
    "",
  ].join("\n"));
  const slowRun = spawnSync([resolve(binary), "-P", "--no-progress", "--describe-timeout=100", slow], { stdout: "pipe", stderr: "pipe" });
  const slowText = normalizeLineEndings(slowRun.stdout.toString());
  if (slowRun.exitCode !== 1 || !containsLine(slowText, 'Test Results Failed Tests: Describe "T": describe timed out after 100ms'))
    throw new Error(`Todo suite under --describe-timeout mismatch (exit=${slowRun.exitCode}):\n${slowText}${slowRun.stderr.toString()}`);
  // a second runTests() decides the modes again from what was registered, and gives the same result
  const twice = join(tmp, "todo-twice.mjs");
  writeFileSync(twice, [
    'import * as g from "goccia:test";',
    'g.describe.todo("T", () => { g.test("t1", () => {}); });',
    'g.describe("D", () => { g.test.only("o", () => {}); g.test("r", () => {}); });',
    'g.test("u", () => {});',
    "const counts = (r) => JSON.stringify([r.totalTests, r.passed, r.skipped, r.failed]);",
    "const a = g.runTests({ showTestResults: false });",
    "const b = g.runTests({ showTestResults: false });",
    'console.log(counts(a) + " " + counts(b));',
    "",
  ].join("\n"));
  const twiceRun = spawnSync([resolve(RUNNER), twice], { stdout: "pipe", stderr: "pipe" });
  if (twiceRun.exitCode !== 0 || !normalizeLineEndings(twiceRun.stdout.toString()).split("\n").includes("[4,1,3,0] [4,1,3,0]"))
    throw new Error(`Todo suite under two runTests mismatch (exit=${twiceRun.exitCode}):\n` +
      `${twiceRun.stdout.toString()}${twiceRun.stderr.toString()}`);
  const throwing = join(tmp, "todo-throws.js");
  writeFileSync(throwing, 'describe.todo("T", () => { throw new Error("boom"); });\ntest("x", () => {});\n');
  const thrown = spawnSync([resolve(binary), "-P", "--no-progress", throwing], { stdout: "pipe", stderr: "pipe" });
  const thrownOutput = normalizeLineEndings(thrown.stdout.toString());
  if (thrown.exitCode !== 1 || !containsLine(thrownOutput, 'Test Results Failed Tests: Describe "T": Error: boom'))
    throw new Error(`Todo suite that throws mismatch (exit=${thrown.exitCode}):\n${thrownOutput}${thrown.stderr.toString()}`);
}

/**
 * A test whose promise nothing can settle fails alone once the event loop has nothing left: the test reports that and
 * its soft failure, its afterEach hook and onTestFinished callback run, and the next test runs (#3675).
 * Under GocciaTestRunner with one file, with two files in two workers and under --test-timeout, whose deadline the
 * test does not reach, and under GocciaRunner's module-only runTests.
 */
function verifyStalledTests(binary: string, tmp: string): void {
  const body = (t: string) => [
    'const log = [];',
    '~afterEach(() => { log.push("afterEach"); });',
    '~test("a", () => { log.push("a"); });',
    '~test("never", async () => {',
    '  ~onTestFinished(() => { log.push("finished"); });',
    '  ~expect.soft(1).toBe(2);',
    '  await new Promise(() => {});',
    '});',
    '~test("b", () => { ~expect(log).toEqual(["a", "afterEach", "afterEach", "finished"]); });',
    '',
  ].join("\n").replaceAll("~", t);
  const stalled = 'Test "never": Expected 1 to be 2,Test "never": Test did not finish: it waits on work that never comes';
  const first = join(tmp, "stalled-first.js");
  const second = join(tmp, "stalled-second.js");
  writeFileSync(first, body(""));
  writeFileSync(second, body(""));
  for (const [files, options] of [[[first], []], [[first, second], []], [[first], ["--test-timeout=60000"]]]) {
    const proc = spawnSync([resolve(binary), "-P", "--no-progress", `--jobs=${files.length}`, ...options, ...files],
      { stdout: "pipe", stderr: "pipe" });
    const output = normalizeLineEndings(proc.stdout.toString());
    const n = files.length;
    if (proc.exitCode !== 1 ||
        !containsLine(output, `Test Results Failed Tests: ${Array(n).fill(stalled).join(",")}`) ||
        !containsLine(output, `Test Results Passed: ${2 * n} (66.67%)`) ||
        !containsLine(output, `Test Results Failed: ${n} (33.33%)`)) {
      throw new Error(`Stalled test mismatch (${n} files, ${options.join(" ")} exit=${proc.exitCode}):\n` +
        `${output}${proc.stderr.toString()}`);
    }
  }
  // a beforeEach that throws ends the beforeEach hooks, so one after it that would stall is not called; a timer that
  // threw before the test stalled is reported first; an afterAll that stalls fails alone (ADR 0418)
  const hooks = join(tmp, "stalled-hooks.js");
  writeFileSync(hooks, [
    'describe("S", () => {',
    '  beforeEach(() => { throw new Error("FIRST"); });',
    '  beforeEach(() => new Promise(() => {}));',
    '  test("hooked", () => {});',
    '});',
    'test("timer", async () => {',
    '  await new Promise((r) => { setTimeout(() => { throw new Error("boom"); r(); }, 1); });',
    '});',
    'test("after", () => {});',
    '',
  ].join("\n"));
  const hooked = spawnSync([resolve(binary), "-P", "--no-progress", hooks], { stdout: "pipe", stderr: "pipe" });
  const hookedText = normalizeLineEndings(hooked.stdout.toString());
  const never = "Test did not finish: it waits on work that never comes";
  // (the report lists a test's first failure, the console each)
  for (const line of [
    "    \u274C hooked in S: Callback threw an exception: Error: FIRST",
    "    \u274C timer: Uncaught exception in a timer callback: Error: boom", `    \u274C timer: ${never}`,
    'Test Results Failed Tests: Test "hooked" in suite "S": Callback threw an exception: Error: FIRST,' +
      'Test "timer": uncaught exception in a timer callback: Error: boom',
    "Test Results Passed: 1 (33.33%)",
  ]) {
    if (hooked.exitCode !== 1 || !containsLine(hookedText, line))
      throw new Error(`Stalled hooks and timers mismatch (exit=${hooked.exitCode}, want "${line}"):\n${hookedText}${hooked.stderr.toString()}`);
  }
  if (containsLine(hookedText, `    \u274C hooked in S: ${never}`))
    throw new Error(`A beforeEach hook ran after one that threw:\n${hookedText}`);
  // a test whose deadline expired in its beforeEach, and whose hook settles while the next test runs, starts nothing
  // more: the next test still fails alone when it stalls, and the one after it runs. (The wait keeps the event loop
  // busy from A's deadline, at 1 s, to 1.5 s, half way to B's)
  const late = join(tmp, "stalled-after-timeout.js");
  writeFileSync(late, [
    "const ia = new Int32Array(new SharedArrayBuffer(8));",
    "let n = 0, release;",
    "beforeEach(() => {",
    "  if (n++ === 0) { Atomics.waitAsync(ia, 0, 0, 1500); return new Promise((r) => { release = r; }); }",
    "});",
    'test("A", () => new Promise(() => {}));',
    'test("B", async () => { release(); await null; await new Promise(() => {}); });',
    'test("C", () => {});',
    "",
  ].join("\n"));
  const lateRun = spawnSync([resolve(binary), "-P", "--no-progress", "--test-timeout=1000", late], { stdout: "pipe", stderr: "pipe" });
  const lateText = normalizeLineEndings(lateRun.stdout.toString());
  for (const line of [`Test Results Failed Tests: Test "A": TIMEOUT after 1000ms,Test "B": ${never}`, "Test Results Passed: 1 (33.33%)"]) {
    if (lateRun.exitCode !== 1 || !containsLine(lateText, line))
      throw new Error(`Stalled test after a timeout mismatch (exit=${lateRun.exitCode}, want "${line}"):\n${lateText}${lateRun.stderr.toString()}`);
  }
  // ... and so does one whose beforeEach rejects late: the test running then keeps its timers and its stall wait, and
  // the late error is reported on the test that timed out
  const lateRejects = (body: string[]) => [
    "const late = (ms) => Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ms).value;",
    ...body,
    "",
  ].join("\n");
  for (const { name, source, want } of [
    { name: "stalled-after-late-throw.js", want: ["Test Results Passed: 1 (33.33%)",
      'Test Results Failed Tests: Test "A": TIMEOUT after 1000ms,Test "A": Callback threw an exception: Error: setup failed,' +
        `Test "B": ${never}`],
      source: lateRejects([
        "let n = 0;",
        'beforeEach(async () => { if (n++ === 0) { await late(1200); throw new Error("setup failed"); } });',
        "beforeEach(async () => {});",
        'test("A", () => {});',
        'test("B", () => new Promise(() => { late(600); }));',
        'test("C", () => {});',
      ]) },
    { name: "stalled-after-late-reject.js", want: ["Test Results Passed: 2 (66.67%)",
      'Test Results Failed Tests: Test "A": TIMEOUT after 1000ms,Test "A": Callback threw an exception: Error: late'],
      source: lateRejects([
        "let n = 0, reject;",
        "beforeEach(() => { if (n++ === 0) { late(1250); return new Promise((_, j) => { reject = j; }); } });",
        'test("A", () => {});',
        'test("B", async () => {',
        "  let hit = 0;",
        "  setTimeout(() => { hit++; }, 5);",
        '  reject(new Error("late"));',
        "  await new Promise((r) => setTimeout(r, 10));",
        "  expect(hit).toBe(1);",
        "});",
        'test("C", () => {});',
      ]) },
  ]) {
    const file = join(tmp, name);
    writeFileSync(file, source);
    const run = spawnSync([resolve(binary), "-P", "--no-progress", "--test-timeout=1000", file], { stdout: "pipe", stderr: "pipe" });
    const text = normalizeLineEndings(run.stdout.toString());
    for (const line of want) {
      if (run.exitCode !== 1 || !containsLine(text, line))
        throw new Error(`Late beforeEach rejection mismatch (${name}, exit=${run.exitCode}, want "${line}"):\n${text}${run.stderr.toString()}`);
    }
  }
  const afterAllFile = join(tmp, "stalled-after-all.js");
  writeFileSync(afterAllFile, 'afterAll(() => new Promise(() => {}));\ntest("a", () => {});\n');
  const afterAllRun = spawnSync([resolve(binary), "-P", "--no-progress", afterAllFile], { stdout: "pipe", stderr: "pipe" });
  const afterAllText = normalizeLineEndings(afterAllRun.stdout.toString());
  if (afterAllRun.exitCode !== 1 || !containsLine(afterAllText, "Test Results Passed: 1 (100.00%)") ||
      !containsLine(afterAllText, 'Test Results Failed Tests: Hook "afterAll" in suite "" failed: Callback threw an exception: Error: Hook did not finish: it waits on work that never comes'))
    throw new Error(`Stalled afterAll mismatch (exit=${afterAllRun.exitCode}):\n${afterAllText}${afterAllRun.stderr.toString()}`);
  const script = join(tmp, "stalled-module.mjs");
  writeFileSync(script, 'import * as g from "goccia:test";\n' + body("g.") +
    'const r = g.runTests({ showTestResults: false });\nconsole.log(JSON.stringify([r.passed, r.failed, r.failedTests]));\n');
  const proc = spawnSync([resolve(RUNNER), script], { stdout: "pipe", stderr: "pipe" });
  const want = JSON.stringify([2, 1, stalled.split(",")]);
  // the runner prints its timing around the script's own line
  if (proc.exitCode !== 0 || !normalizeLineEndings(proc.stdout.toString()).split("\n").includes(want))
    throw new Error(`Stalled test under runTests mismatch (exit=${proc.exitCode}, want ${want}):\n` +
      `${proc.stdout.toString()}${proc.stderr.toString()}`);
}

/**
 * A test that waits while an interval keeps the event loop busy fails alone with the timer limit's error, with and
 * without --test-timeout, and the file goes on (#3694): the interval the test started goes with it, the one the file's
 * own code started keeps ticking in the next test, and a test that finishes while its interval runs passes. A
 * beforeEach hook that waits the same way fails its test alone too.
 */
function verifyWaitingIntervals(binary: string, tmp: string): void {
  const limit = "Error: Timer limit reached: 10000 timers started or repeated since the run's first timer fired have " +
    "run, and another is due.";
  const cases: { name: string; source: string[]; failed: string; passed: string }[] = [
    { name: "interval-waits.js", failed: "s", passed: "2 (66.67%)", source: [
      'test("a", () => {});',
      'test("s", async () => { setInterval(() => {}, 10); await new Promise(() => {}); });',
      'test("b", () => {});',
    ] },
    { name: "interval-file.js", failed: "waits", passed: "2 (66.67%)", source: [
      "let fileTicks = 0, testTicks = 0;",
      "setInterval(() => { fileTicks++; }, 10);",
      'test("waits", async () => { setInterval(() => { testTicks++; }, 5); await new Promise(() => {}); });',
      'test("the file\'s interval ticks, the test\'s is gone", async () => {',
      "  const own = testTicks, file = fileTicks;",
      "  await new Promise((r) => setTimeout(r, 50));",
      "  expect(testTicks).toBe(own);",
      "  expect(fileTicks).toBeGreaterThan(file);",
      "});",
      'test("finishes while its interval runs", async () => {',
      "  let n = 0;",
      "  await new Promise((r) => { const i = setInterval(() => { if (++n === 3) { clearInterval(i); r(); } }, 1); });",
      "  expect(n).toBe(3);",
      "});",
    ] },
    // a beforeEach hook that waits out the limit fails its test alone, whose afterEach hook still runs
    { name: "interval-hook.js", failed: "one", passed: "2 (66.67%)", source: [
      "let n = 0, after = 0;",
      "beforeEach(async () => { if (n++ === 0) { setInterval(() => {}, 10); await new Promise(() => {}); } });",
      "afterEach(() => { after++; });",
      'test("one", () => {});',
      'test("two", () => { expect(after).toBe(1); });',
      'test("three", () => { expect(after).toBe(2); });',
    ] },
  ];
  for (const { name, source, failed, passed } of cases) {
    const file = join(tmp, name);
    writeFileSync(file, source.join("\n") + "\n");
    for (const options of [[], ["--test-timeout=300"]]) {
      const run = spawnSync([resolve(binary), "-P", "--no-progress", ...options, file], { stdout: "pipe", stderr: "pipe" });
      const text = normalizeLineEndings(run.stdout.toString());
      const summary = text.split("\n").find(line => line.startsWith("Test Results Failed Tests: ")) ?? "";
      if (run.exitCode !== 1 || !containsLine(text, `Test Results Passed: ${passed}`) ||
          !containsLine(text, "Test Results Failed: 1 (33.33%)") ||
          !summary.startsWith(`Test Results Failed Tests: Test "${failed}": ${limit}`))
        throw new Error(`Waiting interval mismatch (${name} ${options.join(" ")}, exit=${run.exitCode}):\n` +
          `${text}${run.stderr.toString()}`);
    }
  }
}

/**
 * A describe callback runs once the file's own code has, and an async one is awaited before the next is collected
 * (#3673). One that never settles, or that --describe-timeout ends, is a suite error and the rest of the file runs, as
 * --help says (#1278); one that throws after an await fails the file, as Vitest fails it. Under GocciaRunner's
 * module-only API, runTests({ showTestResults: false }) prints none of its report (#1278).
 */
function verifyAsyncSuites(binary: string, tmp: string): void {
  const LIMIT = "Error: Timer limit reached: 10000 timers started or repeated since the run's first timer fired have run, and another is due. No real time passes between timers, so timers that keep starting timers would never let the run end";
  const loop = "for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: false }) }) }) {}";
  const cases: { name: string; source: string[]; options: string[]; summary: string; passed: string }[] = [
    { name: "suite-order.js", options: [], summary: "", passed: "3 (100.00%)", source: [
      "const order = [];",
      'describe("C", async () => {',
      '  test("t1", () => { order.push("t1"); });',
      "  await null;",
      '  test("t2", () => { order.push("t2"); });',
      "});",
      'test("after", () => { expect(order).toEqual(["t1", "t2"]); });',
    ] },
    { name: "suite-never.js", options: [], passed: "1 (100.00%)",
      summary: 'Describe "N": describe did not finish: it waits on work that never comes', source: [
        'describe("N", async () => { test("in N", () => {}); await new Promise(() => {}); });',
        'test("after", () => {});',
      ] },
    { name: "suite-timeout.js", options: ["--describe-timeout=50"], passed: "1 (100.00%)",
      summary: 'Describe "slow": describe timed out after 50ms', source: [
        `describe("slow", () => { ${loop} });`,
        'test("later", () => {});',
      ] },
    { name: "suite-rejects.js", options: [], passed: "", summary: 'Describe "R": Error: late', source: [
      'describe("R", async () => { await null; throw new Error("late"); });',
      'test("after", () => {});',
    ] },
    // a suite the work a callback left registers is collected in turn, and its tests run; one a job registers while
    // its callback's suite is current is that suite's, as in Vitest
    { name: "suite-late.js", options: [], passed: "1 (33.33%)",
      summary: 'Test "fails 1" in suite "A > case 1": Expected 1 to be 0,Test "fails 2" in suite "A > case 2": Expected 2 to be 0', source: [
        'describe("A", () => {',
        "  Promise.resolve([1, 2]).then((xs) => {",
        '    for (const x of xs) describe("case " + x, () => { test("fails " + x, () => { expect(x).toBe(0); }); });',
        "  });",
        "});",
        'test("t", () => {});',
      ] },
    { name: "suite-late-timer.js", options: [], passed: "2 (66.67%)", summary: 'Test "inner" in suite "late": Expected 1 to be 2',
      source: [
        'describe("A", () => {',
        '  setTimeout(() => describe("late", () => { test("inner", () => { expect(1).toBe(2); }); describe("deeper", () => { test("deep", () => {}); }); }), 0);',
        "});",
        'test("t", () => {});',
      ] },
    // a suite whose wait spends the timer limit aborts alone, the next suite with the whole limit, with or without
    // --describe-timeout (60 s wherever the limit must come first: 10,000 timers take real time on a busy machine)
    { name: "suite-limit.js", options: [], passed: "2 (100.00%)", summary: `Describe "A": ${LIMIT}`, source: [
      'describe("A", async () => { setInterval(() => {}, 1); await new Promise(() => {}); });',
      'describe("B", async () => { await new Promise((resolve) => setTimeout(resolve, 5)); test("b", () => {}); });',
      'test("t", () => {});',
    ] },
    { name: "suite-limit-deadline.js", options: ["--describe-timeout=60000"], passed: "1 (100.00%)", summary: `Describe "A": ${LIMIT}`,
      source: [
        'describe("A", async () => { const again = () => setTimeout(again, 0); again(); await new Promise(() => {}); });',
        'test("t", () => {});',
      ] },
    // under --describe-timeout the limit ends only a callback still waiting on its timers: a chain of timers a
    // synchronous callback or the file's code started leaves the suites as it does without the option, a callback
    // that throws still fails the file, and an exception a timer threw first is still reported
    { name: "suite-limit-sync-deadline.js", options: ["--describe-timeout=60000"], passed: "2 (100.00%)", summary: "", source: [
      "const again = () => setTimeout(again, 0);",
      'describe("chain", () => { again(); test("a", () => {}); });',
      'test("t", () => {});',
    ] },
    { name: "suite-limit-load-deadline.js", options: ["--describe-timeout=60000"], passed: "2 (100.00%)", summary: "", source: [
      "const again = () => setTimeout(again, 0);",
      "again();",
      'describe("ok", () => { test("a", () => {}); });',
      'test("t", () => {});',
    ] },
    { name: "suite-limit-throws-deadline.js", options: ["--describe-timeout=60000"], passed: "", summary: 'Describe "throws": Error: thrown',
      source: [
        "const again = () => setTimeout(again, 0);",
        "again();",
        'describe("throws", () => { test("a", () => {}); throw new Error("thrown"); });',
        'test("t", () => {});',
      ] },
    { name: "suite-limit-timer-throws-deadline.js", options: ["--describe-timeout=60000"], passed: "1 (100.00%)",
      summary: `Describe "boom": Uncaught exception in a timer callback: Error: boom,Describe "boom": ${LIMIT}`, source: [
        'describe("boom", async () => {',
        '  test("a", () => {});',
        '  setTimeout(() => { throw new Error("boom"); }, 0);',
        "  const again = () => setTimeout(again, 0);",
        "  again();",
        "  await new Promise(() => {});",
        "});",
        'test("t", () => {});',
      ] },
    // what the jobs a synchronous callback queued register is its suite's, with or without --describe-timeout, as
    // Vitest awaits what the callback returned
    ...[[], ["--describe-timeout=60000"]].map((options) => ({ name: "suite-jobs.js", options, passed: "3 (100.00%)", summary: "",
      source: [
        "const log = [];",
        'describe("db", () => {',
        '  (async () => { await null; beforeEach(() => { log.push("reset"); }); test("db", () => { log.push("db"); }); })();',
        "});",
        'describe("b", () => { test("r b", () => { log.push("r b"); }); });',
        'test("order", () => { expect(log.join(",")).toBe("reset,db,r b"); });',
      ] })),
    // an exception a suite's timer threw is no later suite's
    { name: "suite-timer-owner.js", options: [], passed: "2 (100.00%)",
      summary: 'Describe "B": describe did not finish: it waits on work that never comes,Uncaught exception outside a test: Error: from A',
      source: [
        'describe("A", async () => { setTimeout(() => { throw new Error("from A"); }, 0); test("a", () => {}); });',
        'describe("B", async () => { test("b", () => {}); await new Promise(() => {}); });',
        'test("t", () => {});',
      ] },
    // two runs the file starts at once run one after the other
    { name: "suite-two-runs.js", options: [], passed: "1 (100.00%)", summary: "", source: [
      'describe("A", async () => { await null; test("in A", () => {}); });',
      "await Promise.all([runTests(), runTests()]);",
    ] },
    // timers that keep registering suites spend one limit for the whole collection, which then ends; the one left
    // queued calls describe while the test waits, which refuses it as Vitest does
    { name: "suite-chain.js", options: [], passed: "1 (100.00%)",
      summary: "Uncaught exception outside a test: Error: Calling the suite function inside test function is not allowed. It can be only called at the top level or inside another suite function.", source: [
      "let n = 0;",
      'const make = () => { n++; describe("d" + n, () => { setTimeout(make, 1); }); };',
      "make();",
      'test("x", async () => { expect(n).toBeGreaterThan(1); expect(n).toBeLessThan(10010); await new Promise((r) => setTimeout(r, 5)); });',
    ] },
    // a file that awaits its own runTests() as it loads: a suite or a test that waits on what nothing can settle fails
    // alone and the file goes on, as in the runner's own pass; one that awaits an interval's tick gets it
    ...[[], ["--describe-timeout=100"]].map((options) => ({ name: "suite-own-run.js", options, passed: "1 (100.00%)",
      summary: 'Describe "s": describe did not finish: it waits on work that never comes', source: [
        'describe("s", async () => { await new Promise(() => {}); });',
        'test("y", () => {});',
        "await runTests();",
      ] })),
    { name: "test-own-run.js", options: [], passed: "1 (50.00%)",
      summary: 'Test "w": Test did not finish: it waits on work that never comes', source: [
        'test("w", async () => { await new Promise(() => {}); });',
        'test("y", () => {});',
        "await runTests();",
      ] },
    { name: "suite-own-run-interval.js", options: [], passed: "2 (100.00%)", summary: "", source: [
      'describe("s", async () => {',
      "  await new Promise((r) => { const i = setInterval(() => { clearInterval(i); r(); }, 5); });",
      '  test("in s", () => {});',
      "});",
      'test("y", () => {});',
      "await runTests();",
    ] },
    // an async callback its deadline ends is reported once
    { name: "suite-timeout-async.js", options: ["--describe-timeout=50"], passed: "1 (100.00%)",
      summary: 'Describe "slow": describe timed out after 50ms', source: [
        `describe("slow", async () => { await null; ${loop} });`,
        'test("later", () => {});',
      ] },
    // an exception a timer of an aborted suite threw is reported before the abort
    { name: "suite-timer-throws.js", options: [], passed: "1 (100.00%)",
      summary: 'Describe "B": Uncaught exception in a timer callback: Error: B root cause,Describe "B": describe did not finish: it waits on work that never comes',
      source: [
        'describe("B", async () => { setTimeout(() => { throw new Error("B root cause"); }, 0); await new Promise(() => {}); });',
        'test("t", () => {});',
      ] },
    // the runner's own pass reports an aborted suite after the file's runTests() did
    { name: "suite-rerun.js", options: ["--describe-timeout=50"], passed: "1 (100.00%)",
      summary: 'Describe "slow": describe timed out after 50ms', source: [
        `describe("slow", () => { ${loop} });`,
        'test("later", () => {});',
        "await runTests();",
      ] },
    // a data: URL's response a callback asked for comes before the first test, with no timer pending
    { name: "suite-fetch.js", options: [], passed: "1 (100.00%)", summary: "", source: [
      "const seen = [];",
      'describe("A", () => { fetch("data:,hi").then((r) => seen.push(r.status)); });',
      'test("first", () => { expect(seen).toEqual([200]); });',
    ] },
  ];
  for (const { name, source, options, summary, passed } of cases) {
    const file = join(tmp, name);
    writeFileSync(file, source.join("\n") + "\n");
    const run = spawnSync([resolve(binary), "-P", "--no-progress", ...options, file], { stdout: "pipe", stderr: "pipe" });
    const text = normalizeLineEndings(run.stdout.toString());
    if (run.exitCode !== (summary === "" ? 0 : 1) || !containsLine(text, `Test Results Failed Tests: ${summary}`) ||
        (passed !== "" && !containsLine(text, `Test Results Passed: ${passed}`)) ||
        (passed === "" && !containsLine(text, "Test Results Run Tests: 0")))
      throw new Error(`Async suite mismatch (${name}, exit=${run.exitCode}):\n${text}${run.stderr.toString()}`);
  }
  const script = join(tmp, "quiet-module.mjs");
  writeFileSync(script, [
    'import * as g from "goccia:test";',
    'g.test("fails", () => { g.expect(1).toBe(2); });',
    'g.test("passes", () => {});',
    "const r = g.runTests({ showTestResults: false });",
    "console.log(JSON.stringify([r.passed, r.failed, r.failedTests]));",
    "",
  ].join("\n"));
  const proc = spawnSync([resolve(RUNNER), script], { stdout: "pipe", stderr: "pipe" });
  const out = normalizeLineEndings(proc.stdout.toString());
  const want = JSON.stringify([1, 1, ['Test "fails": Expected 1 to be 2']]);
  if (proc.exitCode !== 0 || !out.split("\n").includes(want) || out.includes("\u274C"))
    throw new Error(`Quiet runTests mismatch (exit=${proc.exitCode}, want ${want} and no failure line):\n` +
      `${out}${proc.stderr.toString()}`);
  // a suite registered after a run that aborted one is collected by the next run
  const again = join(tmp, "again-module.mjs");
  writeFileSync(again, [
    'import * as g from "goccia:test";',
    'g.describe("stuck", async () => { await new Promise(() => {}); });',
    'g.describe("a", () => { g.test("in a", () => {}); });',
    "const r1 = g.runTests({ showTestResults: false });",
    'g.describe("b", () => { g.test("in b", () => {}); });',
    "const r2 = g.runTests({ showTestResults: false });",
    "console.log(JSON.stringify([r1.passed, r1.suiteErrors, r2.passed, r2.suiteErrors]));",
    "",
  ].join("\n"));
  const rerun = spawnSync([resolve(RUNNER), again], { stdout: "pipe", stderr: "pipe" });
  const rerunOut = normalizeLineEndings(rerun.stdout.toString());
  if (rerun.exitCode !== 0 || !rerunOut.split("\n").includes("[1,1,2,1]"))
    throw new Error(`runTests after an aborted suite mismatch (exit=${rerun.exitCode}, want [1,1,2,1]):\n` +
      `${rerunOut}${rerun.stderr.toString()}`);
}

/**
 * A vi.mock module's error and coverage are located in the test file where the call and its factory were written
 * (#1278): a factory over several lines, an automock the shim refuses, a factory on the first line, and a factory
 * after a JSX element whose children the transform moved; the generated code adds no line of its own.
 */
function verifyMockLocations(binary: string, tmp: string): void {
  // the temporary directory as the system names it, an 8.3 short name on GitHub's Windows runners: a mock applies there
  const dir = join(tmp, "mock-locations");
  mkdirSync(dir, { recursive: true });
  writeFileSync(join(dir, "dep.js"), "export const v = 1;\n");
  const vi = 'import { vi } from "vitest";';
  const thrower = 'v: (() => { throw new Error("boom"); })()';
  const cases: { name: string; source: string[]; at: string }[] = [
    { name: "lines.test.js", at: "lines.test.js:4:21",
      source: ['import { v } from "./dep.js";', vi, 'vi.mock("./dep.js", () => ({', `  ${thrower},`, "}));", 'test("t", () => {});'] },
    { name: "automock.test.js", at: "automock.test.js:3:6",
      source: ['import * as dep from "./dep.js";', vi, '  vi.mock("./dep.js");', 'test("t", () => { expect(dep.v).toBe(1); });'] },
    { name: "first.test.js", at: "first.test.js:1:107",
      source: [`import { v } from "./dep.js"; ${vi} vi.mock("./dep.js", () => ({ ${thrower} }));`, 'test("t", () => {});'] },
    { name: "jsx.test.jsx", at: "jsx.test.jsx:9:21",
      source: ['import { v } from "./dep.js";', vi, "const el = (", "  <div>", "    <span>a</span>", "  </div>", ");",
        'vi.mock("./dep.js", () => ({', `  ${thrower},`, "}));", 'test("t", () => {});'] },
  ];
  for (const { name, source, at } of cases) {
    writeFileSync(join(dir, name), source.join("\n") + "\n");
    const run = spawnSync([resolve(binary), "-P", "--no-progress", name], { cwd: dir, stdout: "pipe", stderr: "pipe" });
    const text = normalizeLineEndings(run.stdout.toString() + run.stderr.toString());
    if (run.exitCode !== 1 || !containsLine(text, `  --> ${at}`))
      throw new Error(`vi.mock location mismatch (${name}, want ${at}, exit=${run.exitCode}):\n${text}`);
  }
  // coverage counts only the lines written in the file, as main does: a factory that exports _ (its result's binding
  // is another name) and an automock the shim refuses before line 3 runs
  writeFileSync(join(dir, "cover.test.js"), ['import { v, _ } from "./dep.js";', vi,
    'vi.mock("./dep.js", () => ({', "  v: 2, _: 3,", "}));", 'test("t", () => { expect([v, _]).toEqual([2, 3]); });', ""].join("\n"));
  writeFileSync(join(dir, "uncovered.test.js"), ['import * as dep from "./dep.js";', vi, "const x = 1;",
    '  vi.mock("./dep.js");', 'test("t", () => { expect(x).toBe(1); });', ""].join("\n"));
  for (const [name, exit, want] of [["cover", 0, "3,1 6,1"], ["uncovered", 1, "3,0 4,0 5,0"]] as const) {
    const lcov = join(dir, `${name}.lcov`);
    const cover = spawnSync([resolve(binary), "-P", "--no-progress", "--coverage", "--coverage-format=lcov",
      `--coverage-output=${lcov}`, `${name}.test.js`], { cwd: dir, stdout: "pipe", stderr: "pipe" });
    const record = existsSync(lcov) ?
      readFileSync(lcov, "utf8").split("end_of_record").find((r) => r.includes(`${name}.test.js`)) ?? "" : "";
    const lines = [...record.matchAll(/^DA:(\d+,\d+)/gm)].map((m) => m[1]).join(" ");
    if (cover.exitCode !== exit || lines !== want)
      throw new Error(`vi.mock coverage mismatch (${name}, exit=${cover.exitCode}, DA ${lines}, want ${want}):\n` +
        `${cover.stdout.toString()}${record}`);
  }
}

/**
 * expect.soft(actual, message): each failure the test records starts with its message, as Vitest 4.1.10's does
 * (#1560).
 */
function verifySoftMessage(binary: string, tmp: string): void {
  const file = join(tmp, "soft-message.js");
  writeFileSync(file, 'test("soft", () => { expect.soft(1, "first").toBe(2); expect.soft(2, "second").toBe(3); });\n');
  const run = spawnSync([resolve(binary), "-P", "--no-progress", file], { stdout: "pipe", stderr: "pipe" });
  const text = normalizeLineEndings(run.stdout.toString());
  if (run.exitCode !== 1 || !containsLine(text, "    \u274C soft: first: Expected 1 to be 2") ||
      !containsLine(text, "    \u274C soft: second: Expected 2 to be 3"))
    throw new Error(`Soft message mismatch (exit=${run.exitCode}):\n${text}${run.stderr.toString()}`);
}

/**
 * A suite --describe-timeout aborts keeps its stored snapshots under --update-snapshots, as a skipped test's are kept,
 * and the rest of the file's are written as before. The set-up run updates too: with CI set, the runner writes no
 * missing snapshot otherwise.
 */
function verifyAbortedSnapshots(binary: string, tmp: string): void {
  const dir = join(tmp, "aborted-snapshots");
  mkdirSync(dir, { recursive: true });
  const file = join(dir, "snap.test.js");
  const body = (slow: string, later: string) => [
    `describe("slow", () => { ${slow}test("one", () => { expect("a").toMatchSnapshot(); }); });`,
    `test("later", () => { expect("${later}").toMatchSnapshot(); });`,
    "",
  ].join("\n");
  writeFileSync(file, body("", "before"));
  const first = spawnSync([resolve(binary), "-P", "--no-progress", "--update-snapshots", "snap.test.js"],
    { cwd: dir, stdout: "pipe", stderr: "pipe" });
  const snap = join(dir, "__snapshots__", "snap.test.js.snap");
  if (first.exitCode !== 0 || !existsSync(snap) || !readFileSync(snap, "utf8").includes("slow > one 1"))
    throw new Error(`Snapshot set-up failed (exit=${first.exitCode}):\n${first.stdout.toString()}${first.stderr.toString()}`);
  writeFileSync(file, body("for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: false }) }) }) {} ", "after"));
  const run = spawnSync([resolve(binary), "-P", "--no-progress", "--describe-timeout=50", "--update-snapshots", "snap.test.js"],
    { cwd: dir, stdout: "pipe", stderr: "pipe" });
  const stored = readFileSync(snap, "utf8");
  if (run.exitCode !== 1 || !stored.includes("slow > one 1") || !stored.includes("later 1") ||
      !stored.includes("after") || stored.includes("before"))
    throw new Error(`An aborted suite's snapshots should be kept (exit=${run.exitCode}):\n${stored}\n${run.stdout.toString()}`);
}

/**
 * A soft .resolves or .rejects that settles the other way records Vitest's message and the test goes on; the reason
 * .resolves cuts at 40 characters is printed whole on the line after when it is an object with a name, as Vitest's
 * reporter prints the cause (#3648).
 */
function verifySoftPromiseMatchers(binary: string, tmp: string): void {
  const file = join(tmp, "soft-promise.js");
  writeFileSync(file, [
    'test("soft", async () => {',
    '  await expect.soft(Promise.reject(new TypeError("Cannot read properties of undefined (reading: customerAddress)"))).resolves.toBe(1);',
    '  await expect.soft(Promise.resolve(2)).rejects.toThrow();',
    '});',
    '',
  ].join("\n"));
  const proc = spawnSync([resolve(binary), "-P", "--no-progress", file], { stdout: "pipe", stderr: "pipe" });
  const output = normalizeLineEndings(proc.stdout.toString());
  const want = [
    '    \u274C soft: promise rejected "TypeError: Cannot read properties of unde\u2026" instead of resolving',
    "      Caused by: TypeError: Cannot read properties of undefined (reading: customerAddress)",
    '    \u274C soft: promise resolved "2" instead of rejecting',
  ];
  const at = output.indexOf(want.join("\n"));
  if (proc.exitCode !== 1 || at < 0)
    throw new Error(`Soft promise matcher mismatch (exit=${proc.exitCode}):\n${output}${proc.stderr.toString()}`);
  // a reason whose class's name getter throws is still a failure, soft or not, and keeps its plain name; a cause
  // that is no object with a name has no line, as in Vitest's reporter
  const causes = join(tmp, "soft-promise-causes.js");
  writeFileSync(causes, [
    'class BadName extends Error { static get name() { throw new RangeError("ctorname"); } }',
    'test("soft", async () => { await expect.soft(Promise.reject(new BadName("real reason"))).resolves.toBe(1).catch(() => {}); });',
    'test("plain", async () => { await expect(Promise.reject(new BadName("real reason"))).resolves.toBe(1); });',
    'test("undef", async () => { await expect(Promise.reject(undefined)).resolves.toBe(1); });',
    'test("str", async () => { await expect(Promise.reject("str")).resolves.toBe(1); });',
    'test("obj", async () => { await expect(Promise.reject({ code: 404 })).resolves.toBe(1); });',
    'test("after", () => {});',
    "",
  ].join("\n"));
  const causeRun = spawnSync([resolve(binary), "-P", "--no-progress", causes], { stdout: "pipe", stderr: "pipe" });
  const causeText = normalizeLineEndings(causeRun.stdout.toString());
  const failures = causeText.split("\n").filter(line => line.startsWith("    \u274C ") || line.startsWith("      Caused by:"));
  const wantFailures = [
    '    \u274C soft: promise rejected "Error: real reason" instead of resolving', "      Caused by: Error: real reason",
    '    \u274C plain: promise rejected "Error: real reason" instead of resolving', "      Caused by: Error: real reason",
    '    \u274C undef: promise rejected "undefined" instead of resolving',
    "    \u274C str: promise rejected \"'str'\" instead of resolving",
    '    \u274C obj: promise rejected "{ code: 404 }" instead of resolving',
  ];
  if (causeRun.exitCode !== 1 || JSON.stringify(failures) !== JSON.stringify(wantFailures) ||
      !containsLine(causeText, "Test Results Passed: 1 (16.67%)"))
    throw new Error(`Promise matcher cause lines mismatch (exit=${causeRun.exitCode}):\n${causeText}${causeRun.stderr.toString()}`);
}

/**
 * Every --max-memory from the one the set-up does not fit under to the one the file runs under (#3557): a refused file
 * names the limit's RangeError, never an empty reason or "the test suites did not finish", and a file the report
 * counts ran whole, or failed its test with that RangeError. Where those limits lie depends on the build, so a coarse pass finds the lowest limit the file
 * reports under and a fine pass sweeps the 20 KB below it, where the suites are refused (about 12 KB on Linux
 * x86-64); a coarse pass whose first limit already reports starts above the refusals and fails. A refusal that came
 * through Engine.RunTests (RunTestsEntered), in the suites, carries its text and no type, which tells it from one in
 * the file's top level; a sweep that meets none has missed the suites and fails.
 */
function verifyMemoryRefusalReasons(binary: string, tmp: string): void {
  const refusal = "RangeError: Allocation failed: GC heap size exceeds the configured memory limit";
  const files: { name: string; source: string; counts: string; failedTests: string[] }[] = [
    { name: "memory-passes.js", source: 'test("t", () => { expect(1).toBe(1); });\n', counts: "1/1/0/0", failedTests: [] },
    { name: "memory-describe.js", source: 'describe("broken", () => { throw new Error("in the describe"); });\n',
      counts: "0/0/0/1", failedTests: ['Describe "broken": Error: in the describe'] },
  ];
  type Report = { ok: boolean; totalTests: number; passed: number; failed: number; suiteErrors: number;
    files: { errorMessage: string; failedTests: string[]; error: { type: string } | null }[] };
  const run = (name: string, limit: number) => {
    const proc = spawnSync([resolve(binary), "-P", "--no-progress", `--max-memory=${limit}`, "--output=compact-json", name],
      { stdout: "pipe", stderr: "pipe", cwd: tmp });
    const report = JSON.parse(proc.stdout.toString()) as Report;
    return { exitCode: proc.exitCode, report, counts: `${report.totalTests}/${report.passed}/${report.failed}/${report.suiteErrors}` };
  };
  for (const file of files) {
    writeFileSync(join(tmp, file.name), file.source);
    const ranWhole = (r: ReturnType<typeof run>) =>
      r.counts === file.counts && r.report.files[0].errorMessage === "" &&
      JSON.stringify(r.report.files[0].failedTests) === JSON.stringify(file.failedTests);
    const coarseStart = 200_000;
    let reports = 0;
    for (let limit = coarseStart; limit <= 8_000_000 && reports === 0; limit += 10_000)
      if (ranWhole(run(file.name, limit))) reports = limit;
    if (reports === 0) throw new Error(`No --max-memory up to 8000000 runs ${file.name}`);
    if (reports === coarseStart)
      throw new Error(`--max-memory=${coarseStart} already runs ${file.name}: the sweep starts above the refusals`);
    let refusedInSuites = 0;
    for (let limit = reports - 20_000; limit <= reports + 2_500; limit += 250) {
      const r = run(file.name, limit);
      const entry = r.report.files[0];
      const refused = r.report.ok === false && entry.errorMessage === refusal &&
        JSON.stringify(entry.failedTests) === JSON.stringify([`${file.name}: ${refusal}`]);
      if (refused && entry.error?.type === "") refusedInSuites++;
      // a refusal that comes while the test runs is a catchable RangeError at its next call (docs/errors.md), which
      // fails that test alone. Whether the test's own allocations lie in this window depends on the build: on i386
      // Windows one limit in it refuses inside the test, and on every build a test that allocates a few KB more does
      const refusedInTest = file.counts === "1/1/0/0" && r.counts === "1/0/1/0" && entry.errorMessage === "" &&
        entry.failedTests.length === 1 && entry.failedTests[0].startsWith(`Test "t": ${refusal}`);
      const expectedExit = file.counts === "1/1/0/0" && ranWhole(r) ? 0 : 1;
      if (!(ranWhole(r) || refused || refusedInTest) || r.exitCode !== expectedExit)
        throw new Error(`--max-memory=${limit} ${file.name}: exit ${r.exitCode}, ${JSON.stringify(r.report.files[0])} ` +
          `(counts ${r.counts}; want the whole file's report, or the limit's ${refusal} for the file or its test)`);
    }
    if (refusedInSuites === 0)
      throw new Error(`No --max-memory from ${reports - 20_000} to ${reports + 2_500} refused ${file.name} in its suites`);
  }
}

if (import.meta.main) {
  verifyTestSummary(process.argv[2] ?? TESTRUNNER);
  console.log("Test summary checks passed");
}
