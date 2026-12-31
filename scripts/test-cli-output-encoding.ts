#!/usr/bin/env bun
/** Raw UTF-8 output checks: decoding stdout first would hide malformed bytes. */
import { mkdirSync, readFileSync, rmSync, writeFileSync } from "fs";
import { join, resolve } from "path";
import { clean, mkdtemp } from "./test-cli/tmpdir";
import { BARE, BENCHRUNNER, BUNDLER, REPL, RUNNER, TEST262RUNNER, TESTRUNNER } from "./test-cli/binaries";
import { ASCII_LOCALE, LATIN1_LOCALE, LATIN9_LOCALE } from "./test-cli/host-paths";
import { describeUnreportedRunsSince, runsReported, spawnSync } from "./test-cli/spawn";

/**
 * Prints a failure with what the last runs returned, of those since the last
 * printed failure or, for the first, since the start: exit code, signal, the
 * byte counts of both streams and stderr (test-cli/spawn.ts).
 */
function fail(message: string): void {
  console.error(`${message}${describeUnreportedRunsSince()}`);
}

/**
 * Ends a check after fail() printed each of its failures: every run so far is
 * reported, so neither the section this runs in nor the report at exit prints
 * the runs that passed after the last failure.
 */
function failed(count: number, what: string): never {
  runsReported();
  throw new Error(`${count} ${what} failures`);
}

/** The end of a console line and of a report's line */
const EOL = process.platform === "win32" ? "\r\n" : "\n";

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
      const result = spawnSync([runner, "-"], {
        stdin: Buffer.from(`console.${method}(${expression});`),
        stdout: "pipe", stderr: "pipe",
      });
      const bytes = Buffer.from(prefix + expected + EOL);
      const firstStdoutLine = result.stdout.subarray(0, result.stdout.indexOf(10) + 1);
      const ok = toStderr
        ? result.stderr.equals(bytes) && !firstStdoutLine.equals(bytes)
        : firstStdoutLine.equals(bytes) && result.stderr.length === 0;
      if (result.exitCode !== 0 || !ok) {
        fail(`${method} ${label}: expected ${bytes.toString("hex")}, got ${result.stdout.toString("hex")} stderr=${result.stderr.toString("hex")}`);
        failures++;
      }
    }
    // Only the first line is script output; the runner adds its timing banner.
    // The JSON report's captured lines are UTF-8 text.
    const json = spawnSync([runner, "--output=json", "-"], {
      stdin: Buffer.from(`console.log(${expression});`), stdout: "pipe", stderr: "pipe",
    });
    const captured = JSON.parse(new TextDecoder("utf-8", { fatal: true }).decode(json.stdout)).output;
    if (json.exitCode !== 0 || captured.length !== 1 || captured[0] !== expected) {
      fail(`JSON ${label}: ${JSON.stringify(captured)}`);
      failures++;
    }
    // The explicit log-file encoder is an already-passing control.
    const tmp = mkdtemp("goccia-output-encoding-");
    try {
      const path = join(tmp, "console.log");
      const logged = spawnSync([runner, `--log=${path}`, "-"], {
        stdin: Buffer.from(`console.log(${expression});`), stdout: "pipe", stderr: "pipe",
      });
      const expectedLog = Buffer.from(`[log] ${expected}` + EOL);
      if (logged.exitCode !== 0 || !readFileSync(path).equals(expectedLog)) {
        fail(`log file ${label} differs`);
        failures++;
      }
    } finally { clean(tmp); }
    console.log(`checked ${label}`);
  }
  if (failures) failed(failures, "output encoding");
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
  const utf8 = new TextDecoder("utf-8", { fatal: true });
  let failures = 0;
  for (const [label, expression, expected] of cases) {
    const tmp = mkdtemp("goccia-error-encoding-");
    try {
      const path = join(tmp, "throw.js");
      // the name carries the same code units, so the JSON report's type is checked too
      writeFileSync(path, `const error = new Error(${expression});\nerror.name = "E" + ${expression};\nthrow error;\n`);
      const text = spawnSync([runner, path], { stdout: "pipe", stderr: "pipe" });
      const output = Buffer.concat([text.stdout, text.stderr]);
      const json = spawnSync([runner, "--output=json", path], { stdout: "pipe", stderr: "pipe" });
      let error: { type?: unknown; message?: unknown } = {};
      try { error = JSON.parse(utf8.decode(json.stdout)).error ?? {}; } catch { error = {}; }
      const child = join(tmp, "parent.js");
      writeFileSync(
        child,
        `import fs from "fs";\nimport { runScript } from "goccia";\n` +
          `fs.writeFileSync("/child.js", ${JSON.stringify(`throw new Error(${expression});`)});\n` +
          `const run = runScript("/child.js");\nconsole.log(JSON.stringify([run.error, run.stderr]));\n`,
      );
      const nested = spawnSync([runner, "--sandbox", child], { stdout: "pipe", stderr: "pipe" });
      let reports: unknown = [];
      try { reports = JSON.parse(utf8.decode(nested.stdout).split("\n")[0] ?? ""); } catch { reports = []; }
      // the test runner (skipped for a runner-only build): its diagnostic on stderr and the error object and flat
      // message its JSON report gives, each checked on its own
      let testOk = true;
      let testDetail = "";
      if (testRunner) {
        const testFile = join(tmp, "throw.test.js");
        writeFileSync(testFile, `throw new Error(${expression});\n`);
        const tested = spawnSync([testRunner, testFile], { stdout: "pipe", stderr: "pipe" });
        const testJson = spawnSync([testRunner, "--output=json", testFile], { stdout: "pipe", stderr: "pipe" });
        let testEntry: { error?: { type?: unknown; message?: unknown }; errorMessage?: unknown } | undefined;
        try { testEntry = JSON.parse(utf8.decode(testJson.stdout)).files?.[0]; } catch { testEntry = undefined; }
        // a queued job's throw outside a test reaches the runner through the suite report's JSON, not the file's error
        const queuedFile = join(tmp, "queued.test.js");
        writeFileSync(queuedFile, `queueMicrotask(() => { throw new Error(${expression}); });\ntest("runs", () => {});\n`);
        const queued = spawnSync([testRunner, queuedFile], { stdout: "pipe", stderr: "pipe" });
        const queuedJson = spawnSync([testRunner, "--output=json", queuedFile], { stdout: "pipe", stderr: "pipe" });
        let listed: unknown;
        try { listed = JSON.parse(utf8.decode(queuedJson.stdout)).files?.[0]?.failedTests; } catch { listed = undefined; }
        const suiteError = `Uncaught exception outside a test: Error: ${expected}`;
        testOk = tested.exitCode === 1 && tested.stderr.includes(Buffer.from(`Error: ${expected}${EOL}`)) &&
          testJson.exitCode === 1 && testEntry?.error?.type === "Error" && testEntry?.error?.message === expected &&
          testEntry?.errorMessage === `Error: ${expected}` &&
          queued.exitCode === 1 && queued.stdout.includes(Buffer.from(`${suiteError}${EOL}`)) &&
          queuedJson.exitCode === 1 && Array.isArray(listed) && listed.length === 1 && listed[0] === suiteError;
        testDetail = ` test stderr ${tested.stderr.toString("hex")} entry ${JSON.stringify(testEntry?.error)} ` +
          `errorMessage ${JSON.stringify(testEntry?.errorMessage)} ` +
          `queued ${queued.stdout.toString("hex")} listed ${JSON.stringify(listed)}`;
      }
      // a nested run's texts end their lines in a line feed on every system
      const childLine = `Error: ${expected}\n`;
      const ok =
        text.exitCode === 1 && output.includes(Buffer.from(`E${expected}: ${expected}${EOL}`)) &&
        json.exitCode === 1 && error.type === `E${expected}` && error.message === expected &&
        nested.exitCode === 0 && Array.isArray(reports) && reports.length === 2 &&
        reports.every((r) => typeof r === "string" && r.startsWith(childLine)) &&
        testOk;
      if (!ok) {
        fail(
          `error report ${label}: text ${output.toString("hex")} json ${JSON.stringify(error)} ` +
            `child ${JSON.stringify(reports)}${testDetail}`,
        );
        failures++;
      }
    } finally { clean(tmp); }
  }
  if (failures) failed(failures, "error report encoding");
  console.log("Error report encoding checks passed.");
}

/** Test names and failed-test details cross the reporter's string lists. */
export function verifyReporterEncoding(binary = TESTRUNNER): void {
  const tmp = mkdtemp("goccia-reporter-encoding-");
  try {
    const path = join(tmp, "report.js");
    writeFileSync(path, 'test("name\\uD800\\uDC00\\uDC00\\uD800?", () => { expect(1).toBe(2); });');
    const result = spawnSync([binary, "-P", "--no-progress", path], { stdout: "pipe", stderr: "pipe" });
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
      const result = spawnSync([runner, "--sandbox", path], { stdout: "pipe", stderr: "pipe" });
      const line = result.stdout.toString().split("\n")[0] ?? "";
      const want = Buffer.from(expected).toString("hex");
      let got: Record<string, string> = {};
      try { got = JSON.parse(line); } catch { got = {}; }
      const ok = result.exitCode === 0 && got.sync === want && got.append === `78${want}` && got.callback === want &&
        got.promise === want && got.encoder === want;
      if (!ok) {
        fail(`fs ${label}: expected ${want}, got ${line} stderr=${result.stderr.toString()}`);
        failures++;
      }
    } finally { clean(tmp); }
  }
  if (failures) failed(failures, "sandbox file encoding");
  console.log("Sandbox file encoding checks passed.");
}

/** Console text keeps an unpaired surrogate's place in every locale: it is written as U+FFFD is there, `EF BF BD` under
 * UTF-8 and `?` under a single-byte code page, which used to drop it and join its neighbours (#3652). Each case below
 * writes the same text to stdout or stderr, once per route: the console methods, print, --print, an uncaught error's
 * report, the REPL's echo, and the test runner's and the benchmark runner's lines. Its bytes under a UTF-8 locale are
 * compared with the text, and those under C, ISO-8859-1 and ISO-8859-15 with what each code page has for the UTF-8
 * run's characters. On Windows, where there is no locale variable and console text is UTF-8, the UTF-8 run is the only
 * one. */
export function verifyConsoleLocaleEncoding(): void {
  const text = String.raw`a\uD800b\uDC00|\u00E9|\u20AC|\u{1F600}|\uFFFD|\uDC00\uD800`;
  const shown = "a\uFFFDb\uFFFD|\u00E9|\u20AC|\u{1F600}|\uFFFD|\uFFFD\uFFFD";
  const latin9 = new Map([["\u20AC", 0xa4]]);
  // the byte each code page writes for a character of `shown`: its own, or `?`
  const locales: [string, (character: string) => number][] = process.platform === "win32" ? [] : [
    [ASCII_LOCALE.LC_ALL, (c) => (c <= "\x7f" ? c.charCodeAt(0) : 0x3f)],
    [LATIN1_LOCALE.LC_ALL, (c) => (c <= "\xff" ? c.charCodeAt(0) : 0x3f)],
    [LATIN9_LOCALE.LC_ALL, (c) => latin9.get(c) ?? (c <= "\xff" ? c.charCodeAt(0) : 0x3f)],
  ];
  // every console method that prints, console.log also with a format, and console.timeEnd also for a timer that has
  // ended, which prints a warning; only the text is compared, not the time timeLog and timeEnd add
  const calls = [
    "console.log(t)", 'console.log("%s", t)', "console.info(t)", "console.debug(t)", "console.warn(t)",
    "console.error(t)", "console.trace(t)", "console.assert(false, t)", "console.dir(t)", "console.table(t)",
    "console.count(t)", "console.group(t)", "console.groupCollapsed(t)", "console.time(t); console.timeLog(t)",
    "console.timeEnd(t)", "console.timeEnd(t)",
  ];
  const tmp = mkdtemp("goccia-console-locale-");
  let failures = 0;
  try {
    const script = join(tmp, "console.js");
    writeFileSync(script, `const t = "${text}";\n${calls.map((call) => `${call};`).join("\n")}\n`);
    const printed = join(tmp, "print.js");
    writeFileSync(printed, `"${text}";\n`);
    const thrown = join(tmp, "throw.js");
    writeFileSync(thrown, `throw new Error("${text}");\n`);
    const tested = join(tmp, "name.test.js");
    writeFileSync(tested, `test("${text}", () => { console.log("${text}"); expect(1).toBe(2); });\n`);
    const print = join(tmp, "bare.js");
    writeFileSync(print, `print("${text}");\n`);
    const benchmarked = join(tmp, "names.js");
    writeFileSync(benchmarked, 'import { bench, group } from "goccia:microbench";\n' +
      `group("${text}", () => { bench("${text}", () => 1 + 1); });\n`);
    // command, stdin, exit code, the least number of times the text is shown
    const routes: [string, string[], string, number, number][] = [
      ["GocciaRunner's console", [RUNNER, script], "", 0, calls.length],
      ["GocciaRunner --sandbox's console", [RUNNER, "--sandbox", script], "", 0, calls.length],
      ["GocciaScriptLoaderBare's print", [BARE, print], "", 0, 1],
      ["GocciaTest262Runner --eval-host's print", [TEST262RUNNER, "--eval-host"], `print("${text}");\n`, 0, 1],
      ["GocciaRunner --print", [RUNNER, "--print", printed], "", 0, 1],
      ["GocciaScriptLoaderBare --print", [BARE, "--print", printed], "", 0, 1],
      ["an uncaught error's report", [RUNNER, thrown], "", 1, 1],
      ["GocciaREPL's echo", [REPL], `"${text}";\n`, 0, 1],
      ["GocciaREPL's console", [REPL], `console.log("${text}");\n`, 0, 1],
      ["GocciaTestRunner's lines", [TESTRUNNER, "-P", "--no-progress", tested], "", 1, 3],
      ["GocciaBenchmarkRunner's lines", [BENCHRUNNER, "--profile-deterministic", benchmarked], "", 0, 4],
    ];
    const count = (bytes: Buffer, part: Buffer) => {
      let found = 0;
      for (let at = bytes.indexOf(part); at >= 0; at = bytes.indexOf(part, at + part.length)) found++;
      return found;
    };
    for (const [name, command, input, exitCode, least] of routes) {
      const run = (locale: string) => spawnSync(command, {
        env: { ...process.env, LC_ALL: locale }, stdin: Buffer.from(input), stdout: "pipe", stderr: "pipe", timeout: 60_000,
      });
      const shownBy = (locale: string, line: Buffer) => {
        const result = run(locale);
        const times = count(result.stdout, line) + count(result.stderr, line);
        if (result.exitCode !== exitCode)
          fail(`${name} under LC_ALL=${locale}: expected exit ${exitCode}, got ${result.exitCode}`);
        return result.exitCode === exitCode ? times : -1;
      };
      const times = shownBy("C.UTF-8", Buffer.from(shown));
      if (times < least) {
        fail(`${name} under LC_ALL=C.UTF-8: expected ${JSON.stringify(shown)} at least ${least} times, got ${times}`);
        failures++;
        continue;
      }
      for (const [locale, byteOf] of locales) {
        const line = Buffer.from([...shown].map(byteOf));
        const got = shownBy(locale, line);
        if (got !== times) {
          fail(`${name} under LC_ALL=${locale}: expected ${line.toString("hex")} ${times} times, got ${got}`);
          failures++;
        }
      }
    }
  } finally { clean(tmp); }
  if (failures) failed(failures, "console locale encoding");
  console.log("Console locale encoding checks passed.");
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
        spawnSync(command, { stdin: stdin ?? "ignore", stdout: "pipe", stderr: "pipe", env, timeout: 60_000 });
      const lines = (result: { stdout: Buffer }) => result.stdout.toString().split(/\r?\n/);
      const check = (name: string, ok: boolean, result: { exitCode: number | null; stdout: Buffer; stderr: Buffer }) => {
        if (!ok || result.exitCode !== 0) {
          fail(`${label} ${name}: exit ${result.exitCode} stdout ${result.stdout.toString()} stderr ${result.stderr.toString()}`);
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
        fail(`${label} invalid UTF-8 on stdin: exit ${invalid.exitCode} output ${invalidOutput}`);
        failures++;
      }
    }
  } finally { clean(tmp); }
  if (failures) failed(failures, "source input encoding");
  console.log("Source input encoding checks passed.");
}

/** Every report the programs write for another program to read is UTF-8 whatever the locale (#2893), and keeps every
 * character. The cases below are each read as strict UTF-8 under a UTF-8 locale, under C, whose code page is ASCII,
 * and under an ISO-8859-1 locale: the JSON reports on stdout (GocciaRunner's and GocciaTestRunner's --output=json and
 * compact-json, --sandbox --diff=json, GocciaBenchmarkRunner's json, compact-json and csv formats, a benchmark
 * failure's code frame from the file and from a module it imports) and the report files (the test, benchmark and
 * test262 reports, the benchmark report as text and console text, coverage as JSON and LCOV from GocciaRunner and as
 * JSON from GocciaTestRunner, the profile as JSON and as collapsed stacks, GocciaRunner's and GocciaBundler's source
 * maps, --log, --audit-log, and --diff-file as JSON and as a unified diff), and GocciaRunner's JSON envelope for a
 * config error, whose message passes through the runtime library's AnsiStrings (#3015). Its JSON error envelope for a
 * failure outside any script keeps a file name given on the command line as the locale reads it (under C, which has no
 * non-ASCII character, each byte above 0x7F as U+FFFD; not on Windows). Console text on stdout stays in the locale's code page, which a last
 * check shows. On Windows, where there is no locale variable, the default run is the only one. */
export function verifyReportEncoding(): void {
  const locales = process.platform === "win32" ? [undefined]
    : [undefined, "C.UTF-8", ASCII_LOCALE.LC_ALL, LATIN1_LOCALE.LC_ALL];
  const utf8 = new TextDecoder("utf-8", { fatal: true });
  // the environment with no locale variable but LC_ALL, when one is given
  const localeEnv = (locale?: string) => {
    const env = { ...process.env };
    delete env.LANG;
    delete env.LC_CTYPE;
    delete env.LC_ALL;
    if (locale !== undefined) env.LC_ALL = locale;
    return env;
  };
  const tmp = mkdtemp("goccia-report-encoding-");
  let failures = 0;
  try {
    const write = (name: string, text: string) => writeFileSync(join(tmp, name), text);
    write("out.js", 'console.log("café ü 中 😀");\nconsole.error("é 中");\n');
    write("err.js", 'console.log("café");\nthrow new Error("pas trouvé: 中");\n');
    write("names.test.js",
      'describe("café", () => { test("ü passes", () => { expect(1).toBe(1); });\n' +
      '  test("中 fails", () => { expect("é").toBe("ü"); }); });\n');
    write("two.js", 'import fs from "fs";\nfs.mkdirSync("/tree");\n' +
      'fs.writeFileSync("/tree/é.txt", "a");\nfs.writeFileSync("/tree/ü.txt", "b");\n');
    write("bench.js", 'import { bench, group } from "goccia:microbench";\n' +
      'group("café", () => { bench("ü and 中", () => 1 + 1); });\n');
    // enough calls for the collapsed stacks, which leave out a stack that took less than a microsecond in all
    write("calls.js", 'const café = (n) => [n, n + 1, n + 2].map((x) => x * 2).join();\n' +
      'const named = { 中ü(x) { return café(x); } };\n' +
      'for (const i of Array.from({ length: 20000 }, (_, k) => k)) named.中ü(i);\n');
    // its console line goes to stderr, out of the report on stdout, and its error's code frame keeps the source line
    write("bench-fail.js", 'console.log("café");\nthrow new Error("échec 中");\n');
    // an error in a module the benchmark imports: its code frame is that module's line
    write("failing-module.js", 'throw new Error("échec du module 中");\n');
    write("bench-import-fail.js", 'import "./failing-module.js";\nimport { bench } from "goccia:microbench";\n' +
      'bench("b", () => 1);\n');
    write("covered.test.js", 'function café() { return 1; }\ntest("ü", () => { expect(café()).toBe(1); });\n');
    // coverage names an arrow function nothing, so the fixture declares its function
    write("named.js", "function café() { return 1; }\ncafé();\n");
    write("view.jsx", 'const h = (tag, props, ...kids) => kids.join("");\nconsole.log(<p>ü 中 😀</p>);\n');
    // a config error is raised as an exception, whose message the runtime library keeps as an AnsiString (#3015)
    mkdirSync(join(tmp, "bad-jobs"));
    write("bad-jobs/goccia.json", '{"jobs": "é中"}');
    write("bad-jobs/a.js", "console.log(1);\n");
    mkdirSync(join(tmp, "bad-map"));
    write("bad-map/goccia.json", '{"import-map": "./missing-é中.json"}');
    write("bad-map/a.js", "console.log(1);\n");
    // the audit log's net.dispatch subject is the URL as the script wrote it; nothing listens on the port
    write("net.js", 'try { await fetch("http://127.0.0.1:9/café/中"); } catch { console.log("refused"); }\n');
    const suite = join(tmp, "suite");
    mkdirSync(join(suite, "harness"), { recursive: true });
    mkdirSync(join(suite, "test", "language"), { recursive: true });
    writeFileSync(join(suite, "harness", "sta.js"), "");
    writeFileSync(join(suite, "harness", "assert.js"), "");
    writeFileSync(join(suite, "test", "language", "fails.js"), '/*---\n---*/\nthrow new Error("pas trouvé: 中 😀");\n');

    type Read = { stdout?: boolean; file?: string };
    // the functions the fixture names, not the module or its unnamed callbacks
    const named = (name: string) => !name.startsWith("<") && !name.startsWith("(");
    // a benchmark failure's lines with the message, code frame gutter removed
    const failureLines = (t: string, message: string) => {
      const file = JSON.parse(t).files[0];
      const error: string = file.benchmarks?.[0]?.error ?? file.error?.message ?? "";
      return error.split(/\r?\n/).filter((line) => line.includes(message)).map((line) => line.replace(/^.*\| /, ""));
    };
    const cases: [string, string[], Read, (text: string) => unknown, unknown][] = [
      ["GocciaRunner --output=json, stdout", [RUNNER, "--output=json", "out.js"], { stdout: true },
        (t) => [JSON.parse(t).stdout, JSON.parse(t).stderr], ["café ü 中 😀" + EOL, "é 中" + EOL]],
      ["GocciaRunner --output=json, error.message", [RUNNER, "--output=json", "err.js"], { stdout: true },
        (t) => JSON.parse(t).error.message, "pas trouvé: 中"],
      ["GocciaRunner --output=compact-json, output", [RUNNER, "--output=compact-json", "err.js"], { stdout: true },
        (t) => JSON.parse(t).output, ["café"]],
      ["GocciaTestRunner --output=json, failedTests", [TESTRUNNER, "-P", "--output=json", "names.test.js"],
        { stdout: true }, (t) => JSON.parse(t).results[0].failedTests,
        ['Test "中 fails" in suite "café": Expected é to be ü']],
      ["GocciaTestRunner --output=compact-json, failedTests",
        [TESTRUNNER, "-P", "--output=compact-json", "names.test.js"], { stdout: true },
        (t) => JSON.parse(t).results[0].failedTests, ['Test "中 fails" in suite "café": Expected é to be ü']],
      ["GocciaTestRunner --output=<file>", [TESTRUNNER, "-P", "--no-progress", "--output=tests.json", "names.test.js"],
        { file: "tests.json" }, (t) => JSON.parse(t).results[0].failedTests,
        ['Test "中 fails" in suite "café": Expected é to be ü']],
      ["GocciaRunner --sandbox --diff=json", [RUNNER, "--sandbox", "--diff=json", "two.js"], { stdout: true },
        (t) => JSON.parse(t).changes.map((c: { path: string }) => c.path), ["/tree", "/tree/é.txt", "/tree/ü.txt"]],
      ["GocciaBenchmarkRunner --format json", [BENCHRUNNER, "--no-progress", "--format", "json", "bench.js"],
        { stdout: true }, (t) => [JSON.parse(t).files[0].benchmarks[0].suite, JSON.parse(t).files[0].benchmarks[0].name],
        ["café", "ü and 中"]],
      ["GocciaBenchmarkRunner --format json --output=<file>",
        [BENCHRUNNER, "--no-progress", "--format", "json", "--output=bench.json", "bench.js"], { file: "bench.json" },
        (t) => [JSON.parse(t).files[0].benchmarks[0].suite, JSON.parse(t).files[0].benchmarks[0].name],
        ["café", "ü and 中"]],
      ["GocciaBenchmarkRunner --format compact-json", [BENCHRUNNER, "--no-progress", "--format", "compact-json", "bench.js"],
        { stdout: true }, (t) => [JSON.parse(t).files[0].benchmarks[0].suite, JSON.parse(t).files[0].benchmarks[0].name],
        ["café", "ü and 中"]],
      ["GocciaBenchmarkRunner --format json, a failure's code frame",
        [BENCHRUNNER, "--no-progress", "--format", "json", "bench-fail.js"], { stdout: true },
        (t) => failureLines(t, "échec"), ["Error: échec 中", 'throw new Error("échec 中");']],
      ["GocciaBenchmarkRunner --format json, an imported module's code frame",
        [BENCHRUNNER, "--no-progress", "--format", "json", "bench-import-fail.js"], { stdout: true },
        (t) => failureLines(t, "échec"), ["Error: échec du module 中", 'throw new Error("échec du module 中");']],
      ["GocciaBenchmarkRunner --format text --output=<file>",
        [BENCHRUNNER, "--no-progress", "--format", "text", "--output=bench.txt", "bench.js"], { file: "bench.txt" },
        // its ± is not a ?
        (t) => t.split(/\r?\n/).filter((line) => line.includes(" > ")).map((line) => [line.split(":")[0], line.includes("?")]),
        [["café > ü and 中", false]]],
      // a console report keeps its ± too
      ["GocciaBenchmarkRunner --format console --output=<file>",
        [BENCHRUNNER, "--no-progress", "--format", "console", "--output=bench-console.txt", "bench.js"],
        { file: "bench-console.txt" },
        (t) => {
          const lines = t.split(/\r?\n/);
          const entries = lines.filter((line) => line.trim().startsWith("ü and 中"));
          return [lines.some((line) => line.trim() === "café"), entries.length > 0 &&
            entries.every((line) => !line.includes("?") && (line.includes("\u00b1") || !line.includes("%")))];
        },
        [true, true]],
      ["GocciaBenchmarkRunner --format csv", [BENCHRUNNER, "--no-progress", "--format", "csv", "bench.js"],
        { stdout: true }, (t) => t.split(/\r?\n/)[1]?.split(",").slice(1, 3), ["café", "ü and 中"]],
      ["GocciaRunner --coverage-format=json",
        [RUNNER, "--compat-function", "--coverage", "--coverage-format=json", "--coverage-output=cov.json", "named.js"],
        { file: "cov.json" },
        (t) => Object.values(JSON.parse(t) as Record<string, { fnMap: Record<string, { name: string }> }>)
          .flatMap((f) => Object.values(f.fnMap).map((m) => m.name)), ["café"]],
      ["GocciaRunner --coverage-format=lcov",
        [RUNNER, "--compat-function", "--coverage", "--coverage-format=lcov", "--coverage-output=cov.lcov", "named.js"],
        { file: "cov.lcov" }, (t) => t.split(/\r?\n/).filter((line) => /^FN(DA)?:/.test(line)),
        ["FN:1,café", "FNDA:1,café"]],
      ["GocciaTestRunner --coverage-format=json",
        [TESTRUNNER, "-P", "--no-progress", "--compat-function", "--coverage", "--coverage-format=json",
          "--coverage-output=tcov.json", "covered.test.js"], { file: "tcov.json" },
        (t) => Object.values(JSON.parse(t) as Record<string, { fnMap: Record<string, { name: string }> }>)
          .flatMap((f) => Object.values(f.fnMap).map((m) => m.name)).filter(named), ["café"]],
      ["GocciaRunner --profile=all --profile-output=<file>",
        [RUNNER, "--profile=all", "--profile-output=profile.json", "calls.js"], { file: "profile.json" },
        (t) => JSON.parse(t).functions.map((f: { name: string }) => f.name).filter(named).sort(),
        ["café", "中ü"]],
      ["GocciaRunner --profile=compile --profile-output=<file>",
        [RUNNER, "--profile=compile", "--profile-output=compile.json", "calls.js"], { file: "compile.json" },
        (t) => JSON.parse(t).compile.functions.map((f: { name: string }) => f.name).filter(named).sort(),
        ["café", "中ü"]],
      ["GocciaRunner --profile-format=flamegraph",
        [RUNNER, "--profile=functions", "--profile-format=flamegraph", "--profile-output=stacks.txt", "calls.js"],
        { file: "stacks.txt" },
        (t) => t.split(/\r?\n/).map((line) => line.replace(/ \d+$/, "")).filter((stack) => stack.endsWith(";café")),
        ["<module>;中ü;café"]],
      ["GocciaRunner --source-map=<file>, sourcesContent", [RUNNER, "--source-map=view.map", "view.jsx"],
        { file: "view.map" }, (t) => JSON.parse(t).sourcesContent[0].split("\n")[1], "console.log(<p>ü 中 😀</p>);"],
      ["GocciaBundler --source-map=<file>, sourcesContent",
        [BUNDLER, "--output=view.gbc", "--source-map=bundled.map", "view.jsx"], { file: "bundled.map" },
        (t) => JSON.parse(t).sourcesContent[0].split("\n")[1], "console.log(<p>ü 中 😀</p>);"],
      ["GocciaTest262Runner --output=<file>",
        [TEST262RUNNER, "--suite-dir", suite, "--categories", "language", "--jobs=1", "--output", join(tmp, "t262.json")],
        { file: "t262.json" }, (t) => [...new Set(JSON.parse(t).results.map((r: { message: string }) => r.message))],
        ["Error: pas trouvé: 中 😀"]],
      ["GocciaRunner --log=<file>", [RUNNER, "--log=console.log", "out.js"], { file: "console.log" },
        (t) => t.split(/\r?\n/).filter(Boolean), ["[log] café ü 中 😀", "[error] Error: é 中"]],
      ["GocciaRunner --audit-log=<file>, net.dispatch",
        [RUNNER, "--allow-net=127.0.0.1", "--audit-log=audit.jsonl", "net.js"], { file: "audit.jsonl" },
        (t) => t.split(/\r?\n/).filter(Boolean).map((line) => JSON.parse(line))
          .filter((event: { kind: string }) => event.kind === "net.dispatch")
          .map((event: { subject: string }) => event.subject), ["http://127.0.0.1:9/café/中"]],
      ["GocciaRunner --output=json, a config value's error", [RUNNER, "--output=json", "bad-jobs/a.js"],
        { stdout: true }, (t) => JSON.parse(t).error.message.split(": ").slice(-2).join(": "),
        "Invalid integer value for --jobs: é中"],
      ["GocciaRunner --output=json, a config path's error", [RUNNER, "--output=json", "bad-map/a.js"],
        { stdout: true }, (t) => JSON.parse(t).error.message.replace(/^(Import map not found: ).*[\\/]/, "$1"),
        "Import map not found: missing-é中.json"],
      ["GocciaRunner --sandbox --diff-file=<file>.json", [RUNNER, "--sandbox", "--diff-file=changes.json", "two.js"],
        { file: "changes.json" }, (t) => JSON.parse(t).changes.map((c: { path: string }) => c.path),
        ["/tree", "/tree/é.txt", "/tree/ü.txt"]],
      ["GocciaRunner --sandbox --diff-file=<file>.diff", [RUNNER, "--sandbox", "--diff-file=changes.diff", "two.js"],
        { file: "changes.diff" }, (t) => t.split(/\r?\n/).filter((line) => line.startsWith("+++ ")),
        ["+++ /tree/é.txt", "+++ /tree/ü.txt"]],
    ];
    for (const locale of locales) {
      const env = localeEnv(locale);
      const label = locale === undefined ? "with no locale variable" : `under LC_ALL=${locale}`;
      for (const [name, command, read, pick, expected] of cases) {
        if (read.file) rmSync(join(tmp, read.file), { force: true });
        // the fixtures are named relative to tmp, so the binary is named absolutely
        const result = spawnSync([resolve(command[0]!), ...command.slice(1)],
          { cwd: tmp, env, stdout: "pipe", stderr: "pipe", timeout: 60_000 });
        let got: unknown;
        try {
          const bytes = read.file ? readFileSync(join(tmp, read.file)) : result.stdout;
          got = pick(utf8.decode(bytes));
        } catch (error) {
          got = `unreadable (${error instanceof Error ? error.message : String(error)})`;
        }
        if (JSON.stringify(got) !== JSON.stringify(expected)) {
          fail(`${name} ${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(got)} ` +
            `(exit ${result.exitCode}, stderr ${result.stderr.toString().slice(0, 300)})`);
          failures++;
        }
      }
    }
    // A file that is not there fails outside any script, and GocciaRunner reports it in the JSON envelope. Its name
    // is a path, read from the argument's bytes as UTF-8 in every locale (ADR 0340), so é中 arrives whole under
    // ISO-8859-1 and C too.
    const envelopes: [string | undefined, string, string][] = [
      [undefined, "missing-\\303\\251\\344\\270\\255.js", "missing-é中.js"],
      ["C.UTF-8", "missing-\\303\\251\\344\\270\\255.js", "missing-é中.js"],
      [LATIN1_LOCALE.LC_ALL, "missing-\\303\\251\\344\\270\\255.js", "missing-é中.js"],
      [ASCII_LOCALE.LC_ALL, "missing-\\303\\251\\344\\270\\255.js", "missing-é中.js"],
    ];
    for (const [locale, octal, name] of process.platform === "win32" ? [] : envelopes) {
      const env = localeEnv(locale);
      // printf writes the name's bytes, which a JavaScript string argument would give as UTF-8
      const result = spawnSync(["/bin/sh", "-c", `exec "$0" --output=json "$(printf '${octal}')"`, resolve(RUNNER)],
        { cwd: tmp, env, stdout: "pipe", stderr: "pipe", timeout: 60_000 });
      let got: unknown;
      try { got = JSON.parse(utf8.decode(result.stdout)).error?.message; } catch (error) {
        got = `unreadable (${error instanceof Error ? error.message : String(error)})`;
      }
      if (result.exitCode !== 1 || got !== `Path not found: ${name}`) {
        const label = locale === undefined ? "with no locale variable" : `under LC_ALL=${locale}`;
        fail(`GocciaRunner --output=json, a missing file's envelope ${label}: ` +
          `expected ${JSON.stringify(`Path not found: ${name}`)}, got ${JSON.stringify(got)} ` +
          `(exit ${result.exitCode}, stderr ${result.stderr.toString().slice(0, 300)})`);
        failures++;
      }
    }
    // a path whose bytes are not UTF-8 (é as ISO-8859-1 types it, the byte E9) names no text: the command line is
    // refused before anything runs
    if (process.platform !== "win32") {
      const result = spawnSync(["/bin/sh", "-c", `exec "$0" --output=json "$(printf 'missing-\\351.js')"`, resolve(RUNNER)],
        { cwd: tmp, env: localeEnv(LATIN1_LOCALE.LC_ALL), stdout: "pipe", stderr: "pipe", timeout: 60_000 });
      if (result.exitCode !== 2 || !result.stderr.toString("latin1").includes("the path's bytes are not UTF-8")) {
        fail(`GocciaRunner given a path whose bytes are not UTF-8 under LC_ALL=${LATIN1_LOCALE.LC_ALL}: expected exit 2 ` +
          `with the reason, got exit ${result.exitCode}, stderr ${result.stderr.toString("latin1").slice(0, 300)}`);
        failures++;
      }
    }
    // console text, unlike a report, is written in the locale's code page: é is C3 A9 under a UTF-8 locale, ? under
    // C and E9 under ISO-8859-1, so each locale above took effect
    const consoleBytes: [string, string][] = [["C.UTF-8", "c3a9"], [ASCII_LOCALE.LC_ALL, "3f"], [LATIN1_LOCALE.LC_ALL, "e9"]];
    for (const [locale, expected] of process.platform === "win32" ? [] : consoleBytes) {
      const env = localeEnv(locale);
      const result = spawnSync([resolve(RUNNER), "out.js"], { cwd: tmp, env, stdout: "pipe", stderr: "pipe" });
      const prefix = Buffer.from("caf");
      const got = result.stdout.subarray(0, prefix.length).equals(prefix)
        ? result.stdout.subarray(prefix.length, prefix.length + expected.length / 2).toString("hex") : "";
      if (got !== expected) {
        fail(`GocciaRunner console text under LC_ALL=${locale}: expected é as ${expected}, got ` +
          `${result.stdout.subarray(0, 16).toString("hex")} (exit ${result.exitCode})`);
        failures++;
      }
    }
  } finally { clean(tmp); }
  if (failures) failed(failures, "report encoding");
  console.log("Report encoding checks passed.");
}

if (import.meta.main) {
  verifyOutputEncoding(process.argv[2] ?? RUNNER);
  // a runner given on the command line is checked alone: the test runner may be of another build
  verifyErrorReportEncoding(process.argv[2] ?? RUNNER, process.argv[2] ? null : TESTRUNNER);
  verifySandboxFileEncoding(process.argv[2] ?? RUNNER);
  if (!process.argv[2]) {
    verifyReporterEncoding();
    verifyConsoleLocaleEncoding();
    verifySourceInputEncoding();
    verifyReportEncoding();
  }
}
