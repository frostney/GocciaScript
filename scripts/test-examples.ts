#!/usr/bin/env bun
/**
 * test-examples.ts
 *
 * Runs every example under examples/ that has an example.json, with the built
 * programs, and compares what each command prints with what the file says. The
 * website shows the same files, so a page never shows an output that is not
 * real. examples/README.md describes example.json.
 *
 * An example runs in a temporary folder that has only the files it names.
 *
 * Usage: bun run scripts/test-examples.ts [folder ...]   (durable-refund)
 */

import { copyFileSync, existsSync, mkdirSync, openSync, closeSync, readFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { linesOf, words } from "./lib/example-commands";
import { EXAMPLE_FILE, type ExampleFolder, type OutputLine, readExamples, type Run } from "./lib/examples";
import { PROGRAMS } from "./test-cli/binaries";
import { describeUnreportedRunsSince, recordSpawned, spawnSync } from "./test-cli/spawn";
import { clean, mkdtemp } from "./test-cli/tmpdir";

const EXAMPLES = resolve("examples");
const TIME_LIMIT = 120_000;
/** The processor GocciaRunner is built for. The Windows checks run a 32-bit one with a 64-bit Bun. */
const ARCH = ((): string => {
  if (process.platform !== "win32") return process.arch;
  const program = readFileSync(PROGRAMS.runner.path);
  return program.readUInt16LE(program.readUInt32LE(0x3c) + 4) === 0x14c ? "ia32" : process.arch;
})();
const GOCCIA = new Map(
  Object.values(PROGRAMS).map(({ path }) => [path.match(/(\w+)(\.exe)?$/)![1], resolve(path)]),
);

function argumentsOf(command: string): string[] {
  const [program, ...rest] = words(command);
  const path = GOCCIA.get(program) ?? Bun.which(program);
  if (!path) throw new Error(`there is no program ${program}`);
  return [path, ...rest];
}

const withoutNumbers = (line: string): string => line.replace(/\d+(\.\d+)?/g, "0");
const matches = (line: string | undefined, expected: OutputLine): boolean =>
  typeof expected === "string" ? line === expected : line !== undefined && withoutNumbers(line) === withoutNumbers(expected.varies);
const agrees = (lines: string[], expected: OutputLine[]): boolean =>
  expected.length === 0
    ? lines.join("") === ""
    : lines.length === expected.length && expected.every((one, index) => matches(lines[index], one));

function compare(name: string, text: string, expected: OutputLine[]): void {
  const lines = linesOf(text);
  if (agrees(lines, expected)) return;
  const wanted = expected.map((one) => (typeof one === "string" ? one : `${one.varies}   (its numbers vary)`));
  throw new Error(`${name} is not what ${EXAMPLE_FILE} says\n--- expected\n${wanted.join("\n")}\n--- printed\n${lines.join("\n")}`);
}

function runToEnd({ command, output, errors, exitCode = 0 }: Run, cwd: string): void {
  const run = spawnSync(argumentsOf(command), { cwd, stdin: "ignore", timeout: TIME_LIMIT });
  if (run.exitCode !== exitCode) throw new Error(`exit code ${run.exitCode}, expected ${exitCode}\n${run.stdout}`);
  compare("standard output", run.stdout.toString(), output);
  if (errors) compare("standard error", run.stderr.toString(), errors);
}

/** Starts a program that runs until it is stopped, and gives the other commands while it does. */
async function runUntilStopped({ command, output, meanwhile = [], window }: Run, cwd: string): Promise<void> {
  const logs = mkdtemp("goccia-example-log-");
  const [stdout, stderr] = ["out", "err"].map((name) => join(logs, name));
  const files = [stdout, stderr].map((path) => openSync(path, "w"));
  const args = argumentsOf(command);
  const server = Bun.spawn(args, { cwd, stdin: "ignore", stdout: files[0], stderr: files[1] });
  const hasEnded = () => server.exitCode !== null || server.signalCode !== null; // A signal leaves no exit code.
  try {
    const deadline = Date.now() + 30_000;
    while (!agrees(linesOf(readFileSync(stdout, "utf8")), output)) {
      if (hasEnded() || Date.now() > deadline) {
        const errors = readFileSync(stderr, "utf8").trimEnd();
        try {
          compare("standard output", readFileSync(stdout, "utf8"), output);
        } catch (error) {
          throw errors === "" ? error : new Error(`${(error as Error).message}\n--- standard error\n${errors}`);
        }
      }
      await Bun.sleep(50);
    }
    for (const run of meanwhile) await perform(run, cwd);
    // One that dies of the last command, or of opening its window, needs a moment to end.
    await Promise.race([server.exited, Bun.sleep(window ? 3_000 : 200)]);
    if (window) compare("standard output", readFileSync(stdout, "utf8"), output); // It may have said since that there is no window.
    if (hasEnded()) throw new Error(`it ended before it was stopped, with ${server.signalCode ?? `exit code ${server.exitCode}`}`);
  } finally {
    server.kill();
    await server.exited;
    files.forEach(closeSync);
    recordSpawned(args, server, readFileSync(stdout), readFileSync(stderr));
    clean(logs);
  }
}

async function perform(run: Run, cwd: string): Promise<void> {
  try {
    await (run.meanwhile || run.window ? runUntilStopped(run, cwd) : runToEnd(run, cwd));
  } catch (error) {
    throw new Error(`$ ${run.command}\n${error instanceof Error ? error.message : error}`);
  }
}

const answers = (url: string): Promise<boolean> =>
  fetch(url, { signal: AbortSignal.timeout(15_000) }).then(
    (response) => response.ok,
    () => false,
  );

/** A file of the folder that git tracks and example.json does not name: a visitor would not get it. */
function unnamedFiles({ folder, files, page }: ExampleFolder): string[] {
  const known = [EXAMPLE_FILE, ...files, ...Object.values(page?.instead ?? {})];
  const listed = spawnSync(["git", "ls-files", "-z"], { cwd: join(EXAMPLES, folder) });
  if (listed.exitCode !== 0) throw new Error("git ls-files failed");
  return listed.stdout.toString().split("\0").filter((file) => file !== "" && !known.includes(file));
}

/** Files that several examples have a copy of, since a visitor takes one folder. The copies stay the same. */
const SHARED = ["clang.sh", "esm-sh.ts", "header.ts", "http.ts", "tcp.ts", "tcp.page.ts"];

function differingCopies(examples: ExampleFolder[]): string[] {
  return SHARED.filter((file) => {
    const copies = examples.map(({ folder }) => join(EXAMPLES, folder, file)).filter((path) => existsSync(path));
    return new Set(copies.map((path) => readFileSync(path, "utf8"))).size > 1;
  });
}

async function runAll({ folder, files, setup, runs }: ExampleFolder): Promise<void> {
  const cwd = mkdtemp("goccia-example-");
  try {
    for (const file of files) {
      mkdirSync(dirname(join(cwd, file)), { recursive: true });
      copyFileSync(join(EXAMPLES, folder, file), join(cwd, file));
    }
    if (setup) {
      const ready = spawnSync(argumentsOf(setup), { cwd, stdin: "ignore", timeout: TIME_LIMIT });
      if (ready.exitCode !== 0) throw new Error(`$ ${setup}\nexit code ${ready.exitCode}`);
    }
    for (const run of runs) await perform(run, cwd);
  } finally {
    clean(cwd);
  }
}

async function check(example: ExampleFolder): Promise<string> {
  const { folder, network, systems, runs } = example;
  const unnamed = unnamedFiles(example);
  if (unnamed.length > 0) throw new Error(`"files" leaves out ${unnamed.join(", ")}`);
  if (systems && !systems.includes(process.platform) && !systems.includes(`${process.platform}-${ARCH}`)) return `left out: it runs on ${systems.join(" and ")}`;
  if (runs.some((run) => run.window) && names.length === 0 && process.env.GITHUB_ACTIONS !== "true") return "left out: it opens a window, so name it to run it";
  if (network && !(await answers(network))) {
    if (process.env.GITHUB_ACTIONS === "true") console.log(`::warning::examples/${folder} did not run: ${network} does not answer`);
    return `left out: ${network} does not answer`;
  }

  try {
    await runAll(example);
  } catch (error) {
    if (!network) throw error;
    // A second try: one request can fail while the host answers.
    console.log(`${folder}: trying again after\n${error instanceof Error ? error.message : error}`);
    await runAll(example);
  }
  return "ok";
}

const names = process.argv.slice(2);
const examples = readExamples(EXAMPLES);
const unknown = names.filter((name) => !examples.some(({ folder }) => folder === name));
if (unknown.length > 0) throw new Error(`No example ${unknown.join(", ")}; known: ${examples.map(({ folder }) => folder).join(", ")}`);

const differing = differingCopies(examples);
if (differing.length > 0) throw new Error(`The examples' copies of ${differing.join(" and ")} differ`);

for (const example of examples.filter(({ folder }) => names.length === 0 || names.includes(folder))) {
  const started = performance.now();
  try {
    const result = await check(example);
    console.log(`${example.folder}: ${result} (${((performance.now() - started) / 1000).toFixed(1)} s)`);
  } catch (error) {
    process.exitCode = 1;
    console.error(`${example.folder}: FAILED\n${error instanceof Error ? error.message : error}${describeUnreportedRunsSince()}`);
  }
}
