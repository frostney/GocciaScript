#!/usr/bin/env bun
/**
 * test-cli-ffi-libraries.ts
 *
 * Which native library FFI.open gives a script when it opens more than one.
 *
 * A copy of the fixture library is another library with the same functions, so
 * one that is mistaken for the other shows only in where its functions are:
 * two libraries have them at different addresses, one library opened twice at
 * the same one (#3976).
 *
 * Needs the FFI fixture library (./fixtures/ffi/build.sh; the CI cli job
 * builds it). Run from the repository root:
 *
 *   bun run scripts/test-cli-ffi-libraries.ts
 */

import { copyFileSync, existsSync, writeFileSync } from "fs";
import { join } from "path";

import { RUNNER } from "./test-cli/binaries";
import { clean, mkdtemp } from "./test-cli/tmpdir";
import { spawnSync } from "./test-cli/spawn";

const suffix =
  process.platform === "win32" ? "dll" : process.platform === "darwin" ? "dylib" : "so";
const FIXTURE_LIBRARY = `fixtures/ffi/libfixture.${suffix}`;

if (!existsSync(FIXTURE_LIBRARY))
  throw new Error(
    `${FIXTURE_LIBRARY} is missing; build it with ./fixtures/ffi/build.sh before running this check`,
  );

const scratch = mkdtemp("goccia-ffi-libraries-");

try {
  console.log("FFI libraries opened side by side...");
  const copy = join(scratch, `libcopy.${suffix}`);
  copyFileSync(FIXTURE_LIBRARY, copy);
  const script = join(scratch, "two-libraries.js");
  writeFileSync(
    script,
    `const paths = ${JSON.stringify([FIXTURE_LIBRARY, copy, FIXTURE_LIBRARY, copy])};
const [first, second, firstAgain, secondAgain] = paths.map((path) => FFI.open(path).symbol("add_i32").address);
console.log("another library: " + (first !== second));
console.log("the same again: " + (first === firstAgain && second === secondAgain));
`,
  );
  const proc = spawnSync([RUNNER, script, "--allow-ffi"], { stdout: "pipe", stderr: "pipe" });
  const output = `${proc.stdout.toString()}${proc.stderr.toString()}`;
  if (
    proc.exitCode !== 0 ||
    !output.includes("another library: true") ||
    !output.includes("the same again: true")
  )
    throw new Error(`exit code ${proc.exitCode}\n${output}`);
} finally {
  clean(scratch);
}
console.log("FFI libraries opened side by side OK");
