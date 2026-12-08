#!/usr/bin/env bun
/** Raw UTF-8 output checks: decoding stdout first would hide malformed bytes. */
import { readFileSync, writeFileSync } from "fs";
import { join } from "path";
import { clean, mkdtemp } from "./test-cli/tmpdir";
import { BARE, BENCHRUNNER, BUNDLER, REPL, RUNNER, TEST262RUNNER, TESTRUNNER } from "./test-cli/binaries";

export function verifyOutputEncoding(runner = RUNNER): void {
  const cases = [
    ["empty", '""', ""],
    ["NUL", '"a\\u0000b"', "a\0b"],
    ["ASCII", '"plain ?"', "plain ?"],
    ["valid pair", '"\\uD83D\\uDE00"', "😀"],
    ["lead", '"\\uD800"', "�"],
    ["trail", '"\\uDC00"', "�"],
    ["reversed", '"\\uDC00\\uD800"', "��"],
    ["mixed", '"a\\uD800b\\uDC00é\\uD83D\\uDE00"', "a�b�é😀"],
  ] as const;
  let failures = 0;
  for (const [label, expression, expected] of cases) {
    // warn and error write to stderr, the others to stdout (as in Node).
    for (const [method, prefix, toStderr] of [["log", "", false], ["info", "Info: ", false], ["debug", "Debug: ", false], ["warn", "Warning: ", true], ["error", "Error: ", true]] as const) {
      const result = Bun.spawnSync([runner, "-"], {
        stdin: Buffer.from(`console.${method}(${expression});`),
        stdout: "pipe", stderr: "pipe",
      });
      const bytes = Buffer.from(prefix + expected + (process.platform === "win32" ? "\r\n" : "\n"));
      const firstStdoutLine = result.stdout.subarray(0, result.stdout.indexOf(10) + 1);
      const ok = toStderr
        ? result.stderr.equals(bytes) && !firstStdoutLine.equals(bytes)
        : firstStdoutLine.equals(bytes) && result.stderr.length === 0;
      if (result.exitCode !== 0 || !ok) {
        console.error(`${method} ${label}: expected ${bytes.toString("hex")}, got ${result.stdout.toString("hex")} stderr=${result.stderr.toString("hex")}`);
        failures++;
      }
    }
    // Only the first line is script output; the runner adds its timing banner.
    // JSON capture crosses the RTL's string list before JSON escaping. A host
    // callback itself still receives UTF-16; these captured lines are UTF-8 text.
    const json = Bun.spawnSync([runner, "--output=json", "-"], {
      stdin: Buffer.from(`console.log(${expression});`), stdout: "pipe", stderr: "pipe",
    });
    const captured = JSON.parse(new TextDecoder("utf-8", { fatal: true }).decode(json.stdout)).output;
    if (json.exitCode !== 0 || captured.length !== 1 || captured[0] !== expected) {
      console.error(`JSON ${label}: ${JSON.stringify(captured)}`);
      failures++;
    }
    // The explicit log-file encoder is an already-passing control.
    const tmp = mkdtemp("goccia-output-encoding-");
    try {
      const path = join(tmp, "console.log");
      const logged = Bun.spawnSync([runner, `--log=${path}`, "-"], {
        stdin: Buffer.from(`console.log(${expression});`), stdout: "pipe", stderr: "pipe",
      });
      const expectedLog = Buffer.from(`[log] ${expected}` + (process.platform === "win32" ? "\r\n" : "\n"));
      if (logged.exitCode !== 0 || !readFileSync(path).equals(expectedLog)) {
        console.error(`log file ${label} differs`);
        failures++;
      }
    } finally { clean(tmp); }
    console.log(`checked ${label}`);
  }
  if (failures) throw new Error(`${failures} output encoding failures`);
  console.log("Output encoding checks passed.");
}

/** An uncaught error's report writes its name and message as console output does, each unpaired surrogate as U+FFFD:
 * GocciaRunner's text and JSON reports, a runScript child's error and stderr, and GocciaTestRunner's reports (a file's
 * uncaught error, and a queued job's, which reaches it through the suite report's JSON). */
export function verifyErrorReportEncoding(runner = RUNNER, testRunner: string | null = TESTRUNNER): void {
  const cases = [
    ["valid pair", '"a\\uD83D\\uDE00b"', "a😀b"],
    ["lead", '"a\\uD800b"', "a�b"],
    ["trail", '"a\\uDC00b"', "a�b"],
    ["reversed", '"\\uDC00\\uD800"', "��"],
    ["mixed", '"a\\uD800\\uDC00\\uDC00\\uD800b"', "a𐀀��b"],
  ] as const;
  const eol = process.platform === "win32" ? "\r\n" : "\n";
  const utf8 = new TextDecoder("utf-8", { fatal: true });
  let failures = 0;
  for (const [label, expression, expected] of cases) {
    const tmp = mkdtemp("goccia-error-encoding-");
    try {
      const path = join(tmp, "throw.js");
      // the name carries the same code units, so the JSON report's type is checked too
      writeFileSync(path, `const error = new Error(${expression});\nerror.name = "E" + ${expression};\nthrow error;\n`);
      const text = Bun.spawnSync([runner, path], { stdout: "pipe", stderr: "pipe" });
      const output = Buffer.concat([text.stdout, text.stderr]);
      const json = Bun.spawnSync([runner, "--output=json", path], { stdout: "pipe", stderr: "pipe" });
      let error: { type?: unknown; message?: unknown } = {};
      try { error = JSON.parse(utf8.decode(json.stdout)).error ?? {}; } catch { error = {}; }
      const child = join(tmp, "parent.js");
      writeFileSync(
        child,
        `import fs from "fs";\nimport { runScript } from "goccia";\n` +
          `fs.writeFileSync("/child.js", ${JSON.stringify(`throw new Error(${expression});`)});\n` +
          `const run = runScript("/child.js");\nconsole.log(JSON.stringify([run.error, run.stderr]));\n`,
      );
      const nested = Bun.spawnSync([runner, "--sandbox", child], { stdout: "pipe", stderr: "pipe" });
      let reports: unknown = [];
      try { reports = JSON.parse(utf8.decode(nested.stdout).split("\n")[0] ?? ""); } catch { reports = []; }
      // the test runner (skipped for a runner-only build): its diagnostic on stderr and the error object and flat
      // message its JSON report gives, each checked on its own
      let testOk = true;
      let testDetail = "";
      if (testRunner) {
        const testFile = join(tmp, "throw.test.js");
        writeFileSync(testFile, `throw new Error(${expression});\n`);
        const tested = Bun.spawnSync([testRunner, testFile], { stdout: "pipe", stderr: "pipe" });
        const testJson = Bun.spawnSync([testRunner, "--output=json", testFile], { stdout: "pipe", stderr: "pipe" });
        let testEntry: { error?: { type?: unknown; message?: unknown }; errorMessage?: unknown } | undefined;
        try { testEntry = JSON.parse(utf8.decode(testJson.stdout)).files?.[0]; } catch { testEntry = undefined; }
        // a queued job's throw outside a test reaches the runner through the suite report's JSON, not the file's error
        const queuedFile = join(tmp, "queued.test.js");
        writeFileSync(queuedFile, `queueMicrotask(() => { throw new Error(${expression}); });\ntest("runs", () => {});\n`);
        const queued = Bun.spawnSync([testRunner, queuedFile], { stdout: "pipe", stderr: "pipe" });
        const queuedJson = Bun.spawnSync([testRunner, "--output=json", queuedFile], { stdout: "pipe", stderr: "pipe" });
        let listed: unknown;
        try { listed = JSON.parse(utf8.decode(queuedJson.stdout)).files?.[0]?.failedTests; } catch { listed = undefined; }
        const suiteError = `Uncaught exception outside a test: Error: ${expected}`;
        testOk = tested.exitCode === 1 && tested.stderr.includes(Buffer.from(`Error: ${expected}${eol}`)) &&
          testJson.exitCode === 1 && testEntry?.error?.type === "Error" && testEntry?.error?.message === expected &&
          testEntry?.errorMessage === `Error: ${expected}` &&
          queued.exitCode === 1 && queued.stdout.includes(Buffer.from(`${suiteError}${eol}`)) &&
          queuedJson.exitCode === 1 && Array.isArray(listed) && listed.length === 1 && listed[0] === suiteError;
        testDetail = ` test stderr ${tested.stderr.toString("hex")} entry ${JSON.stringify(testEntry?.error)} ` +
          `errorMessage ${JSON.stringify(testEntry?.errorMessage)} ` +
          `queued ${queued.stdout.toString("hex")} listed ${JSON.stringify(listed)}`;
      }
      const childLine = `Error: ${expected}${eol}`;
      const ok =
        text.exitCode === 1 && output.includes(Buffer.from(`E${expected}: ${expected}${eol}`)) &&
        json.exitCode === 1 && error.type === `E${expected}` && error.message === expected &&
        nested.exitCode === 0 && Array.isArray(reports) && reports.length === 2 &&
        reports.every((r) => typeof r === "string" && r.startsWith(childLine)) &&
        testOk;
      if (!ok) {
        console.error(
          `error report ${label}: text ${output.toString("hex")} json ${JSON.stringify(error)} ` +
            `child ${JSON.stringify(reports)}${testDetail}`,
        );
        failures++;
      }
    } finally { clean(tmp); }
  }
  if (failures) throw new Error(`${failures} error report encoding failures`);
  console.log("Error report encoding checks passed.");
}

/** Test names and failed-test details cross the reporter's string lists. */
export function verifyReporterEncoding(binary = TESTRUNNER): void {
  const tmp = mkdtemp("goccia-reporter-encoding-");
  try {
    const path = join(tmp, "report.js");
    writeFileSync(path, 'test("name\\uD800\\uDC00\\uDC00\\uD800?", () => { expect(1).toBe(2); });');
    const result = Bun.spawnSync([binary, "-P", "--no-progress", path], { stdout: "pipe", stderr: "pipe" });
    if (result.exitCode !== 1 || !result.stdout.includes(Buffer.from("name𐀀��?")) ||
        result.stdout.includes(Buffer.from("name𐀀???")))
      throw new Error(`Reporter encoding differs: ${result.stdout.toString("hex")}`);
  } finally { clean(tmp); }
  console.log("Reporter encoding checks passed.");
}

/** A string the sandbox's fs writes is UTF-8 with each unpaired surrogate as U+FFFD (TextEncoder's bytes, and what
 * Node's and Bun's fs write): writeFileSync, appendFileSync, the callback writeFile and fs.promises.writeFile. */
export function verifySandboxFileEncoding(runner = RUNNER): void {
  const cases = [
    ["valid pair", '"\\uD83D\\uDE00"', "😀"],
    ["lead", '"a\\uD800b"', "a�b"],
    ["trail", '"a\\uDC00b"', "a�b"],
    ["reversed", '"\\uDC00\\uD800"', "��"],
    ["mixed", '"a\\uD800\\uDC00\\uDC00\\uD800b"', "a𐀀��b"],
  ] as const;
  let failures = 0;
  for (const [label, expression, expected] of cases) {
    const tmp = mkdtemp("goccia-fs-encoding-");
    try {
      const path = join(tmp, "write.js");
      writeFileSync(
        path,
        `import fs from "fs";\n` +
          `const s = ${expression};\n` +
          `const hex = (b) => [...b].map((x) => x.toString(16).padStart(2, "0")).join("");\n` +
          `fs.writeFileSync("/sync.txt", s);\n` +
          `fs.writeFileSync("/append.txt", "x"); fs.appendFileSync("/append.txt", s);\n` +
          `await new Promise((done) => fs.writeFile("/callback.txt", s, done));\n` +
          `await fs.promises.writeFile("/promise.txt", s);\n` +
          `console.log(JSON.stringify({ sync: hex(fs.readFileSync("/sync.txt")), append: hex(fs.readFileSync("/append.txt")),\n` +
          `  callback: hex(fs.readFileSync("/callback.txt")), promise: hex(fs.readFileSync("/promise.txt")),\n` +
          `  encoder: hex(new TextEncoder().encode(s)) }));\n`,
      );
      const result = Bun.spawnSync([runner, "--sandbox", path], { stdout: "pipe", stderr: "pipe" });
      const line = result.stdout.toString().split("\n")[0] ?? "";
      const want = Buffer.from(expected).toString("hex");
      let got: Record<string, string> = {};
      try { got = JSON.parse(line); } catch { got = {}; }
      const ok = result.exitCode === 0 && got.sync === want && got.append === `78${want}` && got.callback === want &&
        got.promise === want && got.encoder === want;
      if (!ok) {
        console.error(`fs ${label}: expected ${want}, got ${line} stderr=${result.stderr.toString()}`);
        failures++;
      }
    } finally { clean(tmp); }
  }
  if (failures) throw new Error(`${failures} sandbox file encoding failures`);
  console.log("Sandbox file encoding checks passed.");
}

/** Source on stdin is UTF-8 whatever the locale (#2211): each binary that reads a program from stdin gets the same
 * program as from a file with the same bytes, under the C and POSIX locales (whose code page is ASCII) as under a
 * UTF-8 one. On Windows, where there is no locale variable, it is the one run as the process starts. --multifile
 * sections and the bundler's stdin input keep the text too. */
export function verifySourceInputEncoding(): void {
  const text = "\u00e9\u20ac\u{1F600}";
  const expected = "4,233,8364,128512";
  const value = `[s.length, s.codePointAt(0), s.codePointAt(1), s.codePointAt(2)].join()`;
  const program = Buffer.from(`const s = "${text}";\n${value};\n`);
  const logged = Buffer.from(`const s = "${text}";\nconsole.log(${value});\n`);
  const locales = process.platform === "win32" ? [undefined] : ["C", "POSIX", "C.UTF-8"];
  const tmp = mkdtemp("goccia-source-input-");
  let failures = 0;
  try {
    const file = join(tmp, "program.js");
    writeFileSync(file, program);
    const multifile = join(tmp, "multi.js");
    writeFileSync(multifile, Buffer.concat([logged, Buffer.from("---\r\n"), logged]));
    const testFile = Buffer.from(`const s = "${text}";\ntest("decoded", () => { expect(${value}).toBe("${expected}"); });\n`);
    const benchFile = Buffer.from(`import { bench } from "goccia:microbench";\nconst s = "${text}";\n` +
      `if (${value} !== "${expected}") throw new Error("decoded " + ${value});\nbench("b", () => 1);\n`);
    const hostFile = Buffer.from(`const s = "${text}";\nprint(${value});\n`);
    const replInput = Buffer.from(`const s = "${text}";\n${value};\n`);
    for (const locale of locales) {
      const env = locale === undefined ? process.env : { ...process.env, LC_ALL: locale };
      const label = locale ?? "default";
      const run = (command: string[], stdin?: Buffer) =>
        Bun.spawnSync(command, { stdin: stdin ?? "ignore", stdout: "pipe", stderr: "pipe", env, timeout: 60_000 });
      const lines = (result: { stdout: Buffer }) => result.stdout.toString().split(/\r?\n/);
      const check = (name: string, ok: boolean, result: { exitCode: number | null; stdout: Buffer; stderr: Buffer }) => {
        if (!ok || result.exitCode !== 0) {
          console.error(`${label} ${name}: exit ${result.exitCode} stdout ${result.stdout.toString()} stderr ${result.stderr.toString()}`);
          failures++;
        }
      };
      for (const [name, binary] of [["GocciaRunner", RUNNER], ["GocciaScriptLoaderBare", BARE]] as const) {
        const piped = run([binary, "--print", "-"], program);
        check(`${name} stdin`, lines(piped).includes(expected), piped);
        const fromFile = run([binary, "--print", file]);
        check(`${name} file`, lines(fromFile).includes(expected), fromFile);
      }
      for (const input of ["-", multifile]) {
        const sections = run([RUNNER, "--multifile", input], input === "-" ? readFileSync(multifile) : undefined);
        check(`GocciaRunner --multifile ${input === "-" ? "stdin" : "file"}`,
          lines(sections).filter((line) => line === expected).length === 2, sections);
      }
      const tested = run([TESTRUNNER, "-P", "--no-progress", "-"], testFile);
      check("GocciaTestRunner stdin", tested.stdout.toString().includes("Passed: 1"), tested);
      const benched = run([BENCHRUNNER, "--source-type=module", "--no-progress", "-"], benchFile);
      check("GocciaBenchmarkRunner stdin", !benched.stdout.toString().includes("decoded"), benched);
      const hosted = run([TEST262RUNNER, "--eval-host"], hostFile);
      check("GocciaTest262Runner --eval-host", lines(hosted).includes(expected), hosted);
      const repl = run([REPL], replInput);
      check("GocciaREPL stdin", repl.stdout.toString().includes(expected), repl);
      const bytecode = join(tmp, `stdin-${label}.gbc`);
      const bundled = run([BUNDLER, "-", `--output=${bytecode}`], logged);
      check("GocciaBundler stdin", true, bundled);
      const ranBytecode = run([RUNNER, bytecode]);
      check("GocciaBundler stdin bytecode", lines(ranBytecode).includes(expected), ranBytecode);
      // bytes that are not UTF-8 fail as a file's do, naming the input
      const invalid = run([RUNNER, "-"], Buffer.from([0x61, 0xff, 0x62]));
      const invalidOutput = invalid.stdout.toString() + invalid.stderr.toString();
      if (invalid.exitCode !== 1 || !invalidOutput.includes('Invalid UTF-8 at byte 1 in file "<stdin>"')) {
        console.error(`${label} invalid UTF-8 on stdin: exit ${invalid.exitCode} output ${invalidOutput}`);
        failures++;
      }
    }
  } finally { clean(tmp); }
  if (failures) throw new Error(`${failures} source input encoding failures`);
  console.log("Source input encoding checks passed.");
}

if (import.meta.main) {
  verifyOutputEncoding(process.argv[2] ?? RUNNER);
  // a runner given on the command line is checked alone: the test runner may be of another build
  verifyErrorReportEncoding(process.argv[2] ?? RUNNER, process.argv[2] ? null : TESTRUNNER);
  verifySandboxFileEncoding(process.argv[2] ?? RUNNER);
  if (!process.argv[2]) {
    verifyReporterEncoding();
    verifySourceInputEncoding();
  }
}
