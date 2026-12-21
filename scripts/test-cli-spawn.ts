#!/usr/bin/env bun
/**
 * test-cli-spawn.ts
 *
 * Checks scripts/test-cli/spawn.ts without a Goccia binary; every child is
 * this Bun running a line of JavaScript.
 *
 * - spawnSync() returns what a child wrote on both streams, whole and whatever
 *   its size, with the exit code, signal and time limit Bun reports, and hands
 *   the child regular files where the caller reads a stream.
 * - describeRun() and describeRunsSince() print exactly what a failure message
 *   needs: exit code, signal, the byte counts of both streams, the command
 *   line and stderr, bounded.
 * - recordSpawned() and `$` note runs that keep their pipes.
 * - A failed section of SectionRunner carries the section's runs.
 * - A script that ends with a failing exit code and reported no run itself
 *   gets its last runs printed as it exits; one that passes prints nothing,
 *   and neither leaves a capture file behind.
 * - No scripts/test-*.ts harness and no module of scripts/test-cli/ starts a
 *   child through Bun.spawnSync() or Bun's own `$` except spawn.ts.
 *
 * Run: bun run scripts/test-cli-spawn.ts
 */

import { readdirSync, readFileSync, writeFileSync } from "fs";
import { join, resolve } from "path";
import { SectionRunner } from "./test-cli/sections";
import { $, describeRun, describeRunsSince, recordSpawned, runMark, spawnSync, type RunFacts } from "./test-cli/spawn";
import { clean, mkdtemp } from "./test-cli/tmpdir";

let passed = 0;

function assertEqual<T>(actual: T, expected: T, message: string): void {
  if (actual !== expected)
    throw new Error(
      `Assertion failed: ${message}\n  expected: ${JSON.stringify(expected)}\n  actual:   ${JSON.stringify(actual)}`,
    );
  passed++;
}

function assertIncludes(text: string, part: string, message: string): void {
  if (!text.includes(part)) throw new Error(`Assertion failed: ${message}\n  expected to contain: ${JSON.stringify(part)}\n  got: ${JSON.stringify(text)}`);
  passed++;
}

const BUN = process.execPath;
const isWindows = process.platform === "win32";
/** A child that runs `code`. */
const js = (code: string): string[] => [BUN, "-e", code];
const facts = (overrides: Partial<RunFacts>): RunFacts => ({
  command: ["prog"],
  shellLine: false,
  exitCode: 0,
  signalCode: null,
  timedOut: false,
  stdoutBytes: 0,
  stderrBytes: 0,
  stderr: "",
  ...overrides,
});

// -- spawnSync(): what the child wrote, and the facts of the run ---------------------

console.log("spawnSync() returns both streams and the exit code...");
{
  const proc = spawnSync(js('process.stdout.write("out"); process.stderr.write("problem"); process.exit(3);'));
  assertEqual(proc.exitCode, 3, "exit code");
  assertEqual(proc.stdout.toString(), "out", "stdout");
  assertEqual(proc.stderr.toString(), "problem", "stderr");
  assertEqual(proc.success, false, "the other fields of Bun's result are kept");
  assertEqual(
    JSON.stringify({ ...proc.run, command: proc.run.command.length }),
    JSON.stringify({ command: 3, shellLine: false, exitCode: 3, signalCode: null, timedOut: false, stdoutBytes: 3, stderrBytes: 7, stderr: "problem" }),
    "the run's facts",
  );

  const named = spawnSync(js('process.stdout.write("a"); process.stderr.write("b");'), { stdout: "pipe", stderr: "pipe" });
  assertEqual(named.stdout.toString() + named.stderr.toString(), "ab", 'streams named "pipe"');
}

console.log("spawnSync() returns a megabyte on each stream whole...");
{
  const proc = spawnSync(js('process.stdout.write("o".repeat(1 << 20)); process.stderr.write("e".repeat(1 << 20));'));
  assertEqual(proc.exitCode, 0, "exit code");
  assertEqual(proc.stdout.length, 1 << 20, "stdout bytes");
  assertEqual(proc.stderr.length, 1 << 20, "stderr bytes");
  assertEqual(proc.run.stderr!.length < 2100, true, "the journal keeps a bounded stderr");
  assertIncludes(proc.run.stderr!, `... ${(1 << 20) - 2000} characters left out ...`, "and says how much it left out");
}

console.log("spawnSync() hands the child regular files where the caller reads...");
{
  const probe = 'const fs = require("fs"); process.stdout.write(JSON.stringify([fs.fstatSync(1).isFile(), fs.fstatSync(2).isFile()]));';
  assertEqual(spawnSync(js(probe)).stdout.toString(), "[true,true]", "both streams read");
  const ignored = spawnSync(js(probe), { stderr: "ignore" });
  assertEqual(ignored.stdout.toString(), "[true,false]", "stderr ignored");
  assertEqual(ignored.run.stderrBytes, null, "a stream the caller does not read has no byte count");
  assertEqual(ignored.run.stderr, null, "and no text");
  const unread = spawnSync(js("process.exit(5);"), { stdout: "ignore", stderr: "ignore" });
  assertEqual(describeRun(unread.run).startsWith("exit 5, no signal, stdout not read, stderr not read: "), true, describeRun(unread.run));
}

console.log("spawnSync() passes stdin, the working directory and the environment on...");
{
  const dir = mkdtemp("goccia-spawn-test-");
  try {
    const proc = spawnSync(js('process.stdout.write(`${require("fs").readFileSync(0, "utf8")}|${process.env.SPAWN_TEST}|${require("path").basename(process.cwd())}`);'), {
      stdin: Buffer.from("typed"),
      cwd: dir,
      env: { ...process.env, SPAWN_TEST: "set" },
    });
    assertEqual(proc.stdout.toString(), `typed|set|${dir.split(/[\\/]/).pop()}`, "stdin, env and cwd");
  } finally {
    clean(dir);
  }
}

console.log("spawnSync() reports a time limit and a signal...");
{
  const slow = spawnSync(js("setTimeout(() => {}, 60000);"), { timeout: 300 });
  assertEqual(slow.run.timedOut, true, "timedOut");
  assertIncludes(describeRun(slow.run), "(timed out)", "the description says so");
  if (!isWindows) {
    const killed = spawnSync(js('process.stdout.write("before"); process.kill(process.pid, "SIGKILL"); setTimeout(() => {}, 60000);'));
    assertEqual(killed.exitCode, null, "no exit code after a signal");
    assertEqual(killed.run.signalCode, "SIGKILL", "the signal");
    assertEqual(killed.stdout.toString(), "before", "what the child wrote before the signal");
    assertEqual(describeRun(killed.run).startsWith("no exit code, signal SIGKILL, stdout 6 bytes, stderr 0 bytes: "), true, describeRun(killed.run));
  }
}

console.log("spawnSync() refuses stdio and reports a program that does not exist...");
{
  let refused = "";
  try {
    spawnSync(js(""), { stdio: ["ignore", "pipe", "pipe"] });
  } catch (error) {
    refused = (error as Error).message;
  }
  assertIncludes(refused, "not as stdio", "stdio");
  let missing = "";
  const mark = runMark();
  try {
    spawnSync([join(import.meta.dir, "no-such-program")]);
  } catch (error) {
    missing = (error as Error).message;
  }
  assertEqual(missing !== "", true, "a missing program throws, as Bun.spawnSync() does");
  assertEqual(runMark(), mark, "and is not noted as a run");
}

// -- describeRun() -----------------------------------------------------------

console.log("describeRun() prints the exit code, signal, byte counts, command and stderr...");
{
  assertEqual(
    describeRun(facts({ command: ["build/GocciaRunner", "--check-refs"], exitCode: 2 })),
    "exit 2, no signal, stdout 0 bytes, stderr 0 bytes: build/GocciaRunner --check-refs\n  stderr: (empty)",
    "an empty run",
  );
  assertEqual(
    describeRun(facts({ command: ["prog", "two words", ""], exitCode: 1, stdoutBytes: 1, stderrBytes: 14, stderr: "first\r\nsecond\n" })),
    'exit 1, no signal, stdout 1 byte, stderr 14 bytes: prog "two words" ""\n  stderr:\n    first\n    second',
    "stderr text, an argument with a space and an empty one",
  );
  assertEqual(
    describeRun(facts({ exitCode: null, signalCode: "SIGSEGV", stdoutBytes: 12, stderrBytes: null, stderr: null })),
    "no exit code, signal SIGSEGV, stdout 12 bytes, stderr not read: prog",
    "a signal and a stream that was not read",
  );
  assertEqual(
    describeRun(facts({ command: ["echo hi | prog 2>&1"], shellLine: true, exitCode: 143, stdoutBytes: 3 })),
    "exit 143, a shell line reports no signal, stdout 3 bytes, stderr 0 bytes: $ echo hi | prog 2>&1\n  stderr: (empty)",
    "a shell line",
  );
  const long = describeRun(facts({ command: ["prog", "a".repeat(1000)] }));
  assertIncludes(long, " ... 605 characters left out ... ", "a command line of 1,005 characters is cut to 400");
  assertEqual(long.split("\n").length, 2, "and stays on one line");
}

// -- runMark() and describeRunsSince() -----------------------------------------

console.log("describeRunsSince() prints the runs since a mark, the last three at most...");
{
  const mark = runMark();
  assertEqual(describeRunsSince(mark), "", "no run since the mark");
  spawnSync(js("process.exit(7);"));
  assertEqual(
    describeRunsSince(mark),
    `\nThe run before this returned:\n  - exit 7, no signal, stdout 0 bytes, stderr 0 bytes: ${BUN} -e "process.exit(7);"\n      stderr: (empty)`,
    "one run",
  );
  for (const code of [1, 2, 3, 4]) spawnSync(js(`process.stderr.write("e${code}"); process.exit(${code});`));
  const several = describeRunsSince(mark);
  assertIncludes(several, "\nThe last 3 of the 5 runs before this returned, oldest first:\n  - exit 2, ", "the title and the oldest of three");
  assertIncludes(describeRunsSince(runMark() - 2), "\nThe 2 runs before this returned, oldest first:\n  - exit 3, ", "two runs, both printed");
  assertEqual(/exit 2, [^]*exit 3, [^]*exit 4, /.test(several) && !several.includes("exit 1,") && !several.includes("exit 7,"), true, several);
  assertIncludes(several, "\n      stderr:\n        e4", "stderr under its run");
  assertEqual(describeRunsSince(runMark()), "", "nothing after a new mark");
}

// -- Runs that keep their pipes --------------------------------------------------

console.log("recordSpawned() notes a child started with Bun.spawn()...");
{
  const mark = runMark();
  const command = js('process.stdout.write("four"); process.stderr.write("oops"); process.exit(9);');
  const child = Bun.spawn(command, { stdout: "pipe", stderr: "pipe" });
  const [stdout, stderr] = await Promise.all([new Response(child.stdout).text(), new Response(child.stderr).bytes()]);
  await child.exited;
  const run = recordSpawned(command, child, stdout, stderr);
  assertEqual(
    JSON.stringify({ ...run, command: run.command.length }),
    JSON.stringify({ command: 3, shellLine: false, exitCode: 9, signalCode: null, timedOut: false, stdoutBytes: 4, stderrBytes: 4, stderr: "oops" }),
    "the run's facts",
  );
  assertEqual(recordSpawned(command, child, null, null).stdoutBytes, null, "a stream the helper did not read");
  assertEqual(runMark(), mark + 2, "both noted");
}

console.log("$ runs a shell line as Bun's does and notes its result...");
{
  const mark = runMark();
  assertEqual(await $`${BUN} -e ${'process.stdout.write("shell")'}`.text(), "shell", "text()");
  assertEqual(runMark(), mark + 1, "noted once");

  const failing = await $`${BUN} -e ${'process.stdout.write("o"); process.stderr.write("problem"); process.exit(4)'}`.nothrow().quiet();
  assertEqual(failing.exitCode, 4, "nothrow() gives the exit code");
  assertEqual(failing.stderr.toString(), "problem", "and stderr");
  const noted = describeRunsSince(mark + 1);
  assertIncludes(noted, "exit 4, a shell line reports no signal, stdout 1 byte, stderr 7 bytes: $ ", "the failing line's facts");
  assertIncludes(noted, "\n      stderr:\n        problem", "and its stderr");

  let thrown: { exitCode?: number } = {};
  try {
    await $`${BUN} -e ${"process.exit(6)"}`.quiet();
  } catch (error) {
    thrown = error as { exitCode?: number };
  }
  assertEqual(thrown.exitCode, 6, "a failing line still throws without nothrow()");
  assertIncludes(describeRunsSince(mark + 2), "exit 6, ", "and is noted");

  const merged = await $`${BUN} -e ${'process.stderr.write("to stderr")'} 2>&1`.text();
  assertEqual(merged, "to stderr", "a redirect inside the line");
  assertIncludes(describeRunsSince(mark + 3), "stdout 9 bytes, stderr 0 bytes: $ ", "which captures stderr as stdout");

  const lines: string[] = [];
  for await (const line of $`${BUN} -e ${'process.stdout.write("one\\ntwo\\n")'}`.lines()) lines.push(line);
  assertEqual(lines.filter((line) => line !== "").join(","), "one,two", "lines()");
  assertEqual(runMark(), mark + 5, "every line noted once");
}

// -- SectionRunner ---------------------------------------------------------------

console.log("A failed section carries what its runs returned...");
{
  const out: string[] = [];
  const err: string[] = [];
  const runner = new SectionRunner({ filters: [], list: false }, (line) => out.push(line), (line) => err.push(line));
  await runner.section("earlier section", () => {
    spawnSync(js("process.exit(8);"));
  });
  await runner.section("silent child", () => {
    const proc = spawnSync(js("process.exit(1);"));
    throw new Error(`expected a message, got (exit ${proc.exitCode}):\n${proc.stdout.toString()}${proc.stderr.toString()}`);
  });
  await runner.section("no child", () => {
    throw new Error("broke by itself");
  });
  assertEqual(runner.finish("demo.ts"), 1, "the run fails");
  const report = `\nThe run before this returned:\n  - exit 1, no signal, stdout 0 bytes, stderr 0 bytes: ${BUN} -e "process.exit(1);"\n      stderr: (empty)`;
  assertIncludes(out.join("\n"), `  FAILED: expected a message, got (exit 1):\n${report}`, "where it failed");
  assertIncludes(err.join("\n"), `  - silent child\n      expected a message, got (exit 1):\n${report}`, "and in the summary");
  assertEqual(out.join("\n").includes("exit 8,"), false, "without an earlier section's runs");
  assertEqual(out.join("\n").endsWith("no child\n  FAILED: broke by itself"), true, "a section without a run adds nothing");
}

// -- The report as a script exits ---------------------------------------------------

console.log("A script that fails without reporting a run gets its last runs printed as it exits...");
{
  const dir = mkdtemp("goccia-spawn-test-");
  try {
    const module = JSON.stringify(resolve(import.meta.dir, "test-cli/spawn.ts"));
    const silent = JSON.stringify(js("process.exit(2);"));
    const scripts: Record<string, string> = {
      "throws.ts": `import { spawnSync } from ${module};\nconst proc = spawnSync(${silent});\nif (!proc.stderr.toString().includes("usage")) throw new Error("expected output to contain usage, got:\\n" + proc.stderr.toString());\n`,
      "exits.ts": `import { spawnSync } from ${module};\nspawnSync(${silent});\nconsole.error("1 failure(s)");\nprocess.exit(1);\n`,
      "sets-exit-code.ts": `import { spawnSync } from ${module};\nspawnSync(${silent});\nconsole.error("1 failure(s)");\nprocess.exitCode = 1;\n`,
      "reports.ts": `import { describeRunsSince, runMark, spawnSync } from ${module};\nconst mark = runMark();\nspawnSync(${silent});\nconsole.error("failed:" + describeRunsSince(mark));\nprocess.exit(1);\n`,
      "passes.ts": `import { spawnSync } from ${module};\nspawnSync(${silent});\n`,
      "no-run.ts": `import ${module};\nprocess.exit(1);\n`,
    };
    // Each script gets its own temporary directory, to see what it leaves there.
    const runScript = (name: string) => {
      writeFileSync(join(dir, name), scripts[name]);
      const temp = mkdtemp("goccia-spawn-test-tmp-");
      try {
        const proc = spawnSync([BUN, "run", join(dir, name)], { env: { ...process.env, TMPDIR: temp, TEMP: temp, TMP: temp } });
        return { exitCode: proc.exitCode, stderr: proc.stderr.toString().replace(/\r\n/g, "\n"), stdout: proc.stdout.toString(), left: readdirSync(temp) };
      } finally {
        clean(temp);
      }
    };
    const report = `\nThe run this script made returned:\n  - exit 2, no signal, stdout 0 bytes, stderr 0 bytes: ${BUN} -e "process.exit(2);"\n      stderr: (empty)\n`;

    const throws = runScript("throws.ts");
    assertEqual(throws.exitCode, 1, "an uncaught error exits 1");
    assertIncludes(throws.stderr, "error: expected output to contain usage, got:", "the error");
    // Bun prints the error first and its own version line last.
    assertIncludes(throws.stderr.slice(throws.stderr.indexOf("error: expected output")), report, "the runs after an uncaught error");
    assertEqual(throws.left.length, 0, `no capture left: ${throws.left}`);

    const exits = runScript("exits.ts");
    assertEqual(exits.exitCode, 1, "process.exit(1)");
    assertEqual(exits.stderr, `1 failure(s)\n${report}`, "the runs after process.exit(1)");
    assertEqual(exits.left.length, 0, `no capture left: ${exits.left}`);

    const setsExitCode = runScript("sets-exit-code.ts");
    assertEqual(setsExitCode.exitCode, 1, "process.exitCode = 1");
    assertEqual(setsExitCode.stderr, `1 failure(s)\n${report}`, "the runs after process.exitCode = 1");

    const reports = runScript("reports.ts");
    assertEqual(reports.exitCode, 1, "a script that reports its runs");
    assertEqual(reports.stderr, `failed:${report.replace("The run this script made returned:", "The run before this returned:")}`, "prints them once, itself");

    const passes = runScript("passes.ts");
    assertEqual(`${passes.exitCode}|${passes.stderr}|${passes.stdout}|${passes.left.length}`, "0|||0", "a passing script prints nothing and leaves nothing");

    const noRun = runScript("no-run.ts");
    assertEqual(`${noRun.exitCode}|${noRun.stderr}|${noRun.left.length}`, "1||0", "a failing script without a run prints nothing");
  } finally {
    clean(dir);
  }
}

// -- Every harness starts its children through spawn.ts ------------------------------

console.log("No harness starts a child through Bun.spawnSync() or Bun's own $...");
{
  const scriptsDir = import.meta.dir;
  const sources = [
    ...readdirSync(scriptsDir).filter((name) => /^test-.*\.ts$/.test(name)).map((name) => name),
    ...readdirSync(join(scriptsDir, "test-cli")).filter((name) => name.endsWith(".ts") && name !== "spawn.ts").map((name) => `test-cli/${name}`),
  ];
  assertEqual(sources.length > 20, true, `found the harnesses: ${sources.length}`);
  // A call or an import, not a mention: none of these matches its own text here.
  const direct: [string, RegExp][] = [
    ["a Bun.spawnSync call", /\bBun\.spawnSync\((?!\))/],
    ["Bun's own $", /import\s*\{[^}]*\$[^}]*\}\s*from\s*"bun"/],
    ["node's child_process", /from\s*"(node:)?child_process"/],
  ];
  const offenders = sources.flatMap((name) => {
    const text = readFileSync(join(scriptsDir, name), "utf8");
    return direct.filter(([, pattern]) => pattern.test(text)).map(([what]) => `${name}: ${what}`);
  });
  assertEqual(offenders.join("; "), "", "every child goes through scripts/test-cli/spawn.ts");
}

console.log(`\nAll ${passed} spawn helper assertions passed.`);
