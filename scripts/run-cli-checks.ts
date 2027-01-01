#!/usr/bin/env bun
/**
 * run-cli-checks.ts
 *
 * Runs the CLI behaviour checks the workflows' `cli` jobs run, several at a
 * time. Each check is its own process with its own temporary directories and
 * ephemeral ports, so they do not share state. Only test-examples.ts has fixed
 * ports, those of the example servers. A check's output is printed
 * whole once it finishes, and the run fails when any check fails.
 *
 * Usage: bun run scripts/run-cli-checks.ts [--jobs=N] [name ...]
 *
 * --jobs defaults to 3, or fewer on a machine with fewer logical CPUs. Names
 * pick checks from CHECKS; without them every check runs.
 *
 * test-cli-permissions.ts reads GOCCIA_HOSTS_FILE_FIXTURE and fetch-e2e.sh
 * reads GOCCIA_FETCH_IPV6_HOST from the environment, so the caller sets them.
 * On Windows test-cli-ffi-libraries.ts builds libraries with CC, or the gcc on
 * PATH, which has to build for the runner's processor.
 */

import { existsSync } from "node:fs";
import { availableParallelism } from "node:os";
import { APPLICATIONS, FAULT_PROGRAMS, PROGRAMS, type Program } from "./test-cli/binaries";

interface Check {
  name: string;
  command: string[];
  /** The built programs the check runs, so a run can name the missing ones first. */
  programs: readonly Program[];
  /** Skipped on Windows, where the check cannot run. */
  posixOnly?: boolean;
}

function bunScript(file: string, programs: readonly Program[]): Check {
  return { name: file, command: [process.execPath, "run", `scripts/${file}`], programs };
}

const { runner, bare, repl, testRunner, bundler, benchRunner, fuzzHarness } = PROGRAMS;
const SHIPPED = APPLICATIONS;
// test-engine-faults.ts runs every program built with the fault-injection hook
const FAULT_BUILDS = Object.values(FAULT_PROGRAMS);

// Longest first, from the macOS runners' times, so the longest check is never
// the one left running alone at the end. A new check is
// added here, not as a workflow step, with the built programs it runs (a
// GOCCIA_BIN override runs another test runner in the differential check).
const CHECKS: Check[] = [
  bunScript("test-cli-apps.ts", [...SHIPPED, fuzzHarness]),
  bunScript("test-cli.ts", SHIPPED),
  bunScript("test-cli-permissions.ts", SHIPPED),
  bunScript("test-cli-parser.ts", [runner, testRunner, bundler]),
  bunScript("test-cli-heap-snapshots.ts", [testRunner, fuzzHarness]),
  bunScript("test-engine-faults.ts", [...SHIPPED, ...FAULT_BUILDS]),
  { name: "fetch-e2e.sh", command: ["bash", "scripts/fetch-e2e.sh"], posixOnly: true, programs: [runner] },
  bunScript("test-cli-config.ts", [runner, testRunner, benchRunner, bundler, repl]),
  bunScript("test-cli-sandbox-search.ts", [runner]),
  bunScript("test-cli-lexer.ts", [runner]),
  bunScript("test-examples.ts", [runner, testRunner]),
  bunScript("test-cli-differential.ts", process.env.GOCCIA_BIN ? [] : [testRunner]),
  bunScript("test-cli-embedded-resources.ts", [runner]),
  bunScript("test-cli-ffi-callback-slots.ts", [testRunner]),
  bunScript("test-cli-ffi-libraries.ts", [runner]),
  bunScript("test-cli-ffi-library-unload.ts", [runner]),
  bunScript("test-cli-intl-taint.ts", [bare]),
  bunScript("test-cli-apps-selection.ts", []),
  bunScript("test-cli-assertions.ts", []),
  bunScript("test-cli-spawn.ts", []),
  bunScript("test-benchmark-compare.ts", []),
  bunScript("test-benchmark-ab.ts", []),
  bunScript("test-layout-ld.ts", []),
  bunScript("test-regenerate-json5-tests.ts", []),
];

interface Result {
  check: Check;
  exitCode: number;
  seconds: number;
}

function parseArgs(argv: string[]): { jobs: number; names: string[] } {
  let jobs = Math.min(3, availableParallelism());
  const names: string[] = [];
  for (const arg of argv) {
    const match = arg.match(/^--jobs=(\d+)$/);
    if (match) {
      jobs = Number(match[1]);
      if (jobs < 1) throw new Error("--jobs must be at least 1");
    } else if (arg.startsWith("--")) {
      throw new Error(`Unknown option ${arg}`);
    } else {
      names.push(arg);
    }
  }
  return { jobs, names };
}

function selectChecks(names: string[]): Check[] {
  const available = (check: Check) => !(process.platform === "win32" && check.posixOnly);
  if (names.length === 0) return CHECKS.filter(available);
  return names.map((name) => {
    const check = CHECKS.find((candidate) => candidate.name === name);
    if (!check) throw new Error(`No check named ${name}; known: ${CHECKS.map((c) => c.name).join(", ")}`);
    if (!available(check)) throw new Error(`${name} does not run on Windows`);
    return check;
  });
}

// The programs the chosen checks run that are not built, so a run names them
// and the build that writes them before it starts, instead of a check failing
// minutes in on a missing file.
function missingPrograms(checks: Check[]): Program[] {
  const needed = new Map<string, Program>();
  for (const check of checks) for (const program of check.programs) needed.set(program.path, program);
  return [...needed.values()].filter((program) => !existsSync(program.path));
}

const inActions = process.env.GITHUB_ACTIONS === "true";

function report({ check, exitCode, seconds }: Result, output: string): void {
  const status = exitCode === 0 ? "passed" : `FAILED with exit code ${exitCode}`;
  const header = `${check.name}: ${status} in ${seconds.toFixed(1)} s`;
  // A passing check's output is folded away; a failing one's stays open.
  if (inActions && exitCode === 0) {
    process.stdout.write(`::group::${header}\n${output}${output.endsWith("\n") ? "" : "\n"}::endgroup::\n`);
  } else {
    process.stdout.write(`=== ${header}\n${output}${output.endsWith("\n") ? "" : "\n"}`);
    if (inActions && exitCode !== 0) process.stdout.write(`::error::${header}\n`);
  }
}

async function collect(stream: ReadableStream<Uint8Array>, into: string[]): Promise<void> {
  const decoder = new TextDecoder();
  for await (const chunk of stream) into.push(decoder.decode(chunk, { stream: true }));
  into.push(decoder.decode());
}

async function run(check: Check): Promise<Result> {
  // Named when it starts, so a log cut short by a timeout still says which
  // checks were running.
  console.log(`started ${check.name}`);
  const started = performance.now();
  // Both streams go into one log in the order they arrive, so a check's
  // errors stay next to the output that led to them.
  const chunks: string[] = [];
  let exitCode: number;
  try {
    const child = Bun.spawn(check.command, { stdin: "ignore", stdout: "pipe", stderr: "pipe" });
    await Promise.all([collect(child.stdout, chunks), collect(child.stderr, chunks)]);
    exitCode = await child.exited;
  } catch (error) {
    // A check that cannot start fails on its own; the others still run.
    chunks.push(`could not start ${check.command.join(" ")}: ${error instanceof Error ? error.message : String(error)}\n`);
    exitCode = 127;
  }
  const result = { check, exitCode, seconds: (performance.now() - started) / 1000 };
  report(result, chunks.join(""));
  return result;
}

async function main(): Promise<number> {
  const { jobs, names } = parseArgs(process.argv.slice(2));
  const queue = selectChecks(names);
  const missing = missingPrograms(queue);
  if (missing.length > 0) {
    console.error(`These checks run programs that are not built: ${missing.map((p) => p.path).join(", ")}`);
    console.error(`Build them first, then run the checks again: lwpt build ${missing.map((p) => p.entry).join(" ")}`);
    return 2;
  }
  console.log(`Running ${queue.length} CLI checks, ${jobs} at a time`);
  const started = performance.now();
  const results: Result[] = [];
  const workers = Array.from({ length: Math.min(jobs, queue.length) }, async () => {
    for (let check = queue.shift(); check; check = queue.shift()) {
      results.push(await run(check));
    }
  });
  await Promise.all(workers);

  const failed = results.filter((result) => result.exitCode !== 0);
  console.log(`\n${results.length - failed.length} of ${results.length} CLI checks passed in ${((performance.now() - started) / 1000).toFixed(1)} s`);
  for (const result of [...results].sort((a, b) => b.seconds - a.seconds)) {
    console.log(`  ${result.exitCode === 0 ? "ok  " : "FAIL"} ${result.seconds.toFixed(1).padStart(6)} s  ${result.check.name}`);
  }
  return failed.length === 0 ? 0 : 1;
}

process.exitCode = await main();
