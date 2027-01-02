#!/usr/bin/env bun
/**
 * test-cli-ffi-library-unload.ts
 *
 * When a native library a script opened is unloaded, and what C still does when
 * the process ends, checked from outside the process: what goes wrong here goes
 * wrong after the script has finished.
 *
 * The fixture library keeps a value for the script's thread, whose cleanup
 * function the C library runs when that thread ends. With the library unloaded
 * by then, the process crashes (#3971). A run of two scripts gives each a
 * thread of its own on every platform; the only script of a run has the main
 * thread on macOS, where no cleanup function runs.
 *
 * C keeps what it prints to a file or a pipe until the process ends through the
 * C library, which also runs a library's end function (#4067). The output of
 * these runs goes to a file (test-cli/spawn.ts), which C treats like a pipe.
 *
 * Needs the FFI fixture library (./fixtures/ffi/build.sh; the CI cli job
 * builds it). Run from the repository root:
 *
 *   bun run scripts/test-cli-ffi-library-unload.ts
 */

import { writeFileSync } from "fs";
import { join } from "path";

import { RUNNER } from "./test-cli/binaries";
import { clean, mkdtemp } from "./test-cli/tmpdir";
import { spawnSync } from "./test-cli/spawn";

const OPEN = `const library = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);`;
const KEEP_VALUE = `if (!library.bind("ffi_keep_thread_value", { args: [], returns: "bool" })()) throw new Error("no thread value");`;

const scratch = mkdtemp("goccia-ffi-library-unload-");

/** Runs the scripts in one process and returns the lines the check is about. */
function run(name: string, sources: string[]): string[] {
  const files = sources.map((source, index) => {
    const file = join(scratch, `${name}-${index}.js`);
    writeFileSync(file, source);
    return file;
  });
  const proc = spawnSync([RUNNER, ...files, "--allow-ffi=fixtures/ffi"], {
    stdout: "pipe",
    stderr: "pipe",
    env: { ...process.env, FFI_FIXTURE_ANNOUNCE_UNLOAD: "1" },
  });
  const output = `${proc.stdout.toString()}${proc.stderr.toString()}`;
  if (proc.exitCode !== 0) throw new Error(`${name}: exit code ${proc.exitCode}\n${output}`);
  return output.split(/\r?\n/).filter((line) => /^(fixture|script): /.test(line));
}

function expectLines(name: string, actual: string[], expected: string[]): void {
  if (actual.join("\n") !== expected.join("\n"))
    throw new Error(`${name}: got\n${actual.join("\n")}\nexpected\n${expected.join("\n")}`);
}

try {
  console.log("FFI library unloading...");
  expectLines(
    "a library in use",
    run("in-use", [`${OPEN} ${KEEP_VALUE}`, `${OPEN} ${KEEP_VALUE} library.close();`]),
    [
      "fixture: thread value cleaned up",
      "fixture: thread value cleaned up",
      "fixture: unloaded",
    ],
  );
  expectLines(
    "a closed library nothing was taken from",
    run("untouched", [`${OPEN} library.close(); console.log("script: closed");`]),
    ["fixture: unloaded", "script: closed"],
  );
  const PRINT = `if (!library.bind("ffi_print_line", { args: ["utf8string"], returns: "bool" })("fixture: printed by C")) throw new Error("not printed");`;
  // Whether C writes its buffer before or after the end function is its own choice.
  expectLines(
    "a line C printed",
    run("printed", [`${OPEN} ${PRINT}`]).sort(),
    ["fixture: printed by C", "fixture: unloaded"],
  );
} finally {
  clean(scratch);
}
console.log("FFI library unloading OK");
