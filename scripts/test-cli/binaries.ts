/**
 * Build-output paths for the Goccia CLI binaries, with the `.exe` suffix
 * added on Windows. Shared across the scripts/test-cli*.ts smoke harnesses.
 */

const ext = process.platform === "win32" ? ".exe" : "";

export const RUNNER = `./build/GocciaRunner${ext}`;
export const BARE = `./build/GocciaScriptLoaderBare${ext}`;
export const REPL = `./build/GocciaREPL${ext}`;
export const TESTRUNNER = `./build/GocciaTestRunner${ext}`;
export const TEST262RUNNER = `./build/GocciaTest262Runner${ext}`;
export const BUNDLER = `./build/GocciaBundler${ext}`;
export const BENCHRUNNER = `./build/GocciaBenchmarkRunner${ext}`;
export const FUZZHARNESS = `./build/GocciaFuzzHarness${ext}`;

/** A built program and the `lwpt build` entry that writes it. */
export interface Program {
  path: string;
  entry: string;
}

/** The programs above, for scripts/run-cli-checks.ts's list of what each check runs. */
export const PROGRAMS = {
  runner: { path: RUNNER, entry: "runner" },
  bare: { path: BARE, entry: "loaderbare" },
  repl: { path: REPL, entry: "repl" },
  testRunner: { path: TESTRUNNER, entry: "testrunner" },
  test262Runner: { path: TEST262RUNNER, entry: "test262runner" },
  bundler: { path: BUNDLER, entry: "bundler" },
  benchRunner: { path: BENCHRUNNER, entry: "benchmarkrunner" },
  fuzzHarness: { path: FUZZHARNESS, entry: "fuzzharness" },
  tomlRunner: { path: `./build/GocciaTOMLComplianceRunner${ext}`, entry: "tomlcompliancerunner" },
  yamlRunner: { path: `./build/GocciaYAMLComplianceRunner${ext}`, entry: "yamlcompliancerunner" },
} as const satisfies Record<string, Program>;

/** The program lwpt.toml's `<entry>-faults` entry builds with the fault-injection hook. */
export const faultProgram = ({ path, entry }: Program): Program => ({
  path: path.replace(/(\.exe)?$/, `FaultInjection${ext}`),
  entry: `${entry}-faults`,
});

/** Each program above built with the fault-injection hook, under the same names. */
export const FAULT_PROGRAMS = Object.fromEntries(
  Object.entries(PROGRAMS).map(([name, program]) => [name, faultProgram(program)]),
) as Record<keyof typeof PROGRAMS, Program>;

/**
 * The applications the broad checks run: every program in source/app except
 * the fuzz harness and the TOML and YAML compliance runners, which a few
 * checks name on their own.
 */
export const APPLICATIONS: readonly Program[] = [
  PROGRAMS.runner,
  PROGRAMS.testRunner,
  PROGRAMS.benchRunner,
  PROGRAMS.bundler,
  PROGRAMS.repl,
  PROGRAMS.bare,
  PROGRAMS.test262Runner,
];
