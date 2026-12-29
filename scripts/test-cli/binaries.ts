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

/** The `lwpt build` entry that writes each program above. */
export const BUILD_ENTRIES: Readonly<Record<string, string>> = {
  [RUNNER]: "runner",
  [BARE]: "loaderbare",
  [REPL]: "repl",
  [TESTRUNNER]: "testrunner",
  [TEST262RUNNER]: "test262runner",
  [BUNDLER]: "bundler",
  [BENCHRUNNER]: "benchmarkrunner",
  [FUZZHARNESS]: "fuzzharness",
};
