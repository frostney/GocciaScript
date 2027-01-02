#!/usr/bin/env bun
/**
 * test-cli-ffi-libraries.ts
 *
 * Which native libraries FFI.open loads: each file a script opens as itself,
 * and what a library needs from its own directory.
 *
 * A copy of the fixture library is another library with the same functions, so
 * one that is mistaken for the other shows only in where its functions are:
 * two libraries have them at different addresses, one library opened twice at
 * the same one (#3976).
 *
 * A library built to find another one in its own directory ($ORIGIN, or
 * @loader_path on macOS) loads with it, also when only the run path of the
 * library that led there names the directory (#3977). On Windows, where a
 * library names no directory, FFI.open has its own searched.
 *
 * What the FFI keeps for a script counts against its memory limit (#4038).
 *
 * Needs the FFI fixture library (./fixtures/ffi/build.sh; the CI cli job
 * builds it) and the C compiler that built it. Run from the repository root:
 *
 *   bun run scripts/test-cli-ffi-libraries.ts
 */

import { dlopen } from "bun:ffi";
import { createHash } from "crypto";
import {
  copyFileSync,
  cpSync,
  existsSync,
  mkdirSync,
  readFileSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "fs";
import { dirname, join, resolve } from "path";

import { RUNNER } from "./test-cli/binaries";
import { assertPeakRssBelow, runWithPeakRss } from "./test-cli/rss";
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

interface RunOptions {
  /** Where the script file goes. */
  directory?: string;
  workingDirectory?: string;
  runner?: string;
  env?: Record<string, string>;
}

/** Runs a script and returns what it printed. */
function run(
  name: string,
  source: string,
  { directory = scratch, workingDirectory, runner = RUNNER, env }: RunOptions = {},
): string {
  const script = join(directory, `${name}.js`);
  writeFileSync(script, source);
  const options = ["--allow-ffi", "--allow-import=github"];
  const proc = spawnSync([resolve(runner), script, ...options], {
    stdout: "pipe",
    stderr: "pipe",
    cwd: workingDirectory,
    env: { ...process.env, ...env },
    timeout: 60_000,
  });
  const output = `${proc.stdout.toString()}${proc.stderr.toString()}`;
  if (proc.exitCode !== 0) throw new Error(`${name}: exit code ${proc.exitCode}\n${output}`);
  return output;
}

function expectOutput(name: string, output: string, expected: string[]): void {
  for (const line of expected)
    if (!output.includes(line)) throw new Error(`${name}: expected ${line}\n${output}`);
}

function checkSideBySide(): void {
  const copy = join(scratch, `libcopy.${suffix}`);
  copyFileSync(FIXTURE_LIBRARY, copy);
  const output = run(
    "two-libraries",
    `const paths = ${JSON.stringify([FIXTURE_LIBRARY, copy, FIXTURE_LIBRARY, copy])};
const [first, second, firstAgain, secondAgain] = paths.map((path) => FFI.open(path).symbol("add_i32").address);
console.log("another library: " + (first !== second));
console.log("the same again: " + (first === firstAgain && second === secondAgain));
`,
  );
  expectOutput("two libraries", output, ["another library: true", "the same again: true"]);
}

/** Compiles C source to a library called `file` that knows itself as `name`. */
function compile(file: string, name: string, source: string, options: string[]): void {
  const input = join(scratch, `${name}.c`);
  writeFileSync(input, source);
  const ownName =
    process.platform === "darwin" ? `-Wl,-install_name,@rpath/${name}` : `-Wl,-soname,${name}`;
  const proc = spawnSync(["cc", "-shared", "-fPIC", ownName, "-o", file, input, ...options], {
    stdout: "pipe",
    stderr: "pipe",
  });
  if (proc.exitCode !== 0) throw new Error(`cc ${name}: ${proc.stderr.toString()}`);
}

const loaderDirectory = process.platform === "darwin" ? "@loader_path" : "$ORIGIN";
const answer = (file: string): string =>
  `console.log("answer: " + FFI.open(${JSON.stringify(file)}).bind("answer", { args: [], returns: "i32" })());\n`;

/** A project that imports the provider package native, whose files are in `cached`; pin() writes its lockfile. */
function createProvider(name: string, index: string) {
  const project = join(scratch, name);
  const commit = "abcdefabcdefabcdefabcdefabcdefabcdefabcd";
  const key = "github:acme/native@v1.0.0";
  const cached = join(project, ".goccia", "packages", "github", "acme", "native", commit);
  mkdirSync(cached, { recursive: true });
  writeFileSync(join(cached, "index.js"), index);
  writeFileSync(join(project, "goccia.json"), JSON.stringify({ imports: { native: `${key}/index.js` } }));
  const pin = (files: string[]): void => {
    const artifacts = Object.fromEntries(
      files.map((file) => [
        file,
        { sha256: createHash("sha256").update(readFileSync(join(cached, file))).digest("hex") },
      ]),
    );
    writeFileSync(
      join(project, "goccia.lock.json"),
      JSON.stringify({ version: 1, packages: { [key]: { ref: "tag", commit, artifacts } } }),
    );
  };
  const source = `import { open } from "native";
try { console.log("answer: " + open()); } catch (error) { console.log("refused: " + error.message); }
`;
  return { project, key, cached, pin, source };
}

/** Windows: a library names no directory for what it needs, so FFI.open has the library's own searched. */
function checkWindowsNeighbours(): void {
  const directory = join(scratch, "neighbours");
  const elsewhere = join(scratch, "elsewhere");
  const program = join(scratch, "program");
  for (const each of [directory, elsewhere, program]) mkdirSync(each);
  // CI sets CC where the gcc on PATH does not fit the runner; a compiler finds its own libraries through PATH
  const compiler = process.env.CC || "gcc";
  if (process.env.CC) process.env.PATH = `${dirname(compiler)};${process.env.PATH}`;
  const build = (into: string, name: string, source: string, needs: string[] = []): string => {
    const input = join(scratch, `${name}.c`);
    const file = join(into, `${name}.dll`);
    writeFileSync(input, source);
    const proc = spawnSync([compiler, "-shared", "-o", file, input, ...needs], {
      stdout: "pipe",
      stderr: "pipe",
      env: process.env,
    });
    if (proc.exitCode !== 0) throw new Error(`${compiler} ${name}: ${proc.stderr.toString()}`);
    return file;
  };
  // outer -> middle -> base
  const base = build(directory, "base", "int base(void) { return 40; }\n");
  const middle = build(directory, "middle", "int base(void); int middle(void) { return base() + 1; }\n", [base]);
  const outer = build(directory, "outer", "int middle(void); int answer(void) { return middle() + 1; }\n", [middle]);
  const here = { workingDirectory: elsewhere };
  expectOutput("neighbours", run("neighbours", answer(outer), here), ["answer: 42"]);
  const relative = answer(join("..", "neighbours", "outer.dll"));
  expectOutput("a relative path", run("relative", relative, here), ["answer: 42"]);

  // A provider package's library gets no neighbour that nothing checked; one the package opened first is checked.
  const opened = (name: string): string => `FFI.open(new URL("./${name}.dll", import.meta.url))`;
  const call = `${opened("outer")}.bind("answer", { args: [], returns: "i32" })()`;
  const files = ["index.js", "outer.dll", "middle.dll", "base.dll"];
  const alone = createProvider("alone", `export const open = () => ${call};\n`);
  cpSync(directory, alone.cached, { recursive: true });
  alone.pin(files);
  expectOutput("a provider's neighbour", run("alone", alone.source, { directory: alone.project }), [
    "refused: Failed to load library: ",
  ]);
  const inOrder = createProvider(
    "in-order",
    `const needed = [${opened("base")}, ${opened("middle")}];\nexport const open = () => ${call};\n`,
  );
  cpSync(directory, inOrder.cached, { recursive: true });
  inOrder.pin(files);
  expectOutput("a provider's libraries in order", run("in-order", inOrder.source, { directory: inOrder.project }), [
    "answer: 42",
  ]);

  const other = build(elsewhere, "base", "int base(void) { return 7; }\n");
  expectOutput("the library's own directory first", run("own-first", answer(outer), here), ["answer: 42"]);
  rmSync(other);

  // What the library's directory lacks is found where Windows looks by itself.
  rmSync(base);
  const missing = `try { ${answer(outer).trim()} } catch (error) { console.log(error.name + ": " + error.message); }\n`;
  expectOutput("a missing library", run("missing", missing, here), [
    `TypeError: Failed to load library: ${outer} (`,
  ]);
  build(elsewhere, "base", "int base(void) { return 7; }\n");
  expectOutput("the working directory", run("working-directory", answer(outer), here), ["answer: 9"]);
  rmSync(join(elsewhere, "base.dll"));
  const runner = join(program, "GocciaRunner.exe");
  copyFileSync(RUNNER, runner);
  build(program, "base", "int base(void) { return 8; }\n");
  const inProgram = answer(middle).replace('"answer",', '"middle",');
  expectOutput("the program's directory", run("program", inProgram, { ...here, runner }), ["answer: 9"]);

  // A copy that does not fit is an error with a reason. By default Windows opens a box and waits for somebody. Bun
  // turns that off for itself, and a program it starts takes the mode over.
  const { SetErrorMode } = dlopen("kernel32.dll", { SetErrorMode: { args: ["u32"], returns: "u32" } }).symbols;
  SetErrorMode(0);
  const failed = `TypeError: Failed to load library: ${outer} (`;
  build(directory, "base", "int unrelated(void) { return 0; }\n");
  expectOutput("a copy without the function", run("no-function", missing, here), [failed]);
  writeFileSync(base, "no library");
  expectOutput("a copy that is no library", run("no-library", missing, here), [failed]);
}

/** A provider package's library loads with the neighbours its lockfile pins, and not with one it leaves out. */
function checkProvider(libraries: string): void {
  const { project, key, cached, pin, source } = createProvider(
    "project",
    `export const open = () => FFI.open(new URL("./libouter.so", import.meta.url)).bind("answer", { args: [], returns: "i32" })();\n`,
  );
  cpSync(libraries, cached, { recursive: true });
  const files = ["index.js", "libouter.so", "inner/libmiddle.so"];
  pin([...files, "inner/libbase.so"]);
  expectOutput("a provider's library", run("pinned", source, { directory: project }), ["base starts", "answer: 42"]);
  // what an unpinned neighbour names is not loaded: its start-up code would run before the refusal
  pin(["index.js", "libouter.so", "inner/libbase.so"]);
  const unpinned = run("names-not-used", source, { directory: project });
  expectOutput("what an unpinned neighbour names", unpinned, [
    `refused: Provider package file ${key}/inner/libmiddle.so is not pinned`,
  ]);
  if (unpinned.includes("base starts")) throw new Error(`an unpinned neighbour's library ran:\n${unpinned}`);
  // a link out of the package is a file of the package that has no pin
  rmSync(join(cached, "inner", "libbase.so"));
  symlinkSync(join(libraries, "inner", "libbase.so"), join(cached, "inner", "libbase.so"));
  pin(files);
  expectOutput("a provider's neighbour without a pin", run("not-pinned", source, { directory: project }), [
    `refused: Provider package file ${key}/inner/libbase.so is not pinned`,
  ]);
}

function checkNeighbours(): void {
  const directory = join(scratch, "neighbours");
  const inner = join(directory, "inner");
  mkdirSync(inner, { recursive: true });
  const library = (name: string): string => `lib${name}.${suffix}`;

  // libouter -> libmiddle -> libbase, each in the directory before it or its own.
  const base = `#include <unistd.h>
__attribute__((constructor)) static void start(void) { if (write(1, "base starts\\n", 12) < 0) return; }
int base(void) { return 40; }
`;
  compile(join(inner, library("base")), library("base"), base, []);
  const middle = "int base(void); int middle(void) { return base() + 1; }\n";
  const outer = "int middle(void); int answer(void) { return middle() + 1; }\n";
  const link = [`-L${inner}`];

  compile(join(inner, library("middle")), library("middle"), middle, [
    ...link,
    "-lbase",
    `-Wl,-rpath,${loaderDirectory}`,
  ]);
  const own = join(directory, library("outer"));
  compile(own, library("outer"), outer, [
    ...link,
    "-lmiddle",
    `-Wl,-rpath,${loaderDirectory}/inner`,
    ...(process.platform === "linux" ? [`-Wl,-rpath-link,${inner}`] : []),
  ]);
  expectOutput("a run path each", run("own-run-path", answer(own)), ["answer: 42"]);
  expectOutput(
    "a run in the neighbours' directory",
    run("beside-the-neighbours", answer(own), { workingDirectory: inner }),
    ["answer: 42"],
  );

  if (process.platform !== "linux") return;
  checkProvider(directory);
  // The loader takes a library from LD_LIBRARY_PATH before it looks in a DT_RUNPATH.
  const override = join(scratch, "override");
  mkdirSync(override);
  compile(join(override, library("middle")), library("middle"), "int middle(void) { return 9; }\n", []);
  expectOutput(
    "a library from the environment",
    run("environment", answer(own), { env: { LD_LIBRARY_PATH: override } }),
    ["answer: 10"],
  );
  // It passes over one for another processor (e_machine, at byte 18), and so must the search.
  const foreign = readFileSync(join(override, library("middle")));
  foreign.writeUInt16LE(foreign.readUInt16LE(18) === 62 ? 183 : 62, 18);
  const foreignDirectory = join(scratch, "foreign");
  mkdirSync(foreignDirectory);
  writeFileSync(join(foreignDirectory, library("middle")), foreign);
  expectOutput(
    "a library for another processor",
    run("foreign", answer(own), { env: { LD_LIBRARY_PATH: foreignDirectory } }),
    ["answer: 42"],
  );
  // An empty entry of a run path is the working directory, in its place among the others.
  const outerHere = join(directory, "libouterhere.so");
  compile(outerHere, "libouterhere.so", outer, [
    ...link,
    "-lmiddle",
    "-Wl,--enable-new-dtags,-rpath,:$ORIGIN/inner",
    `-Wl,-rpath-link,${inner}`,
  ]);
  expectOutput(
    "a library from the working directory",
    run("working-directory", answer(outerHere), { workingDirectory: override }),
    ["answer: 10"],
  );
  // DT_RPATH also counts for the libraries further down, DT_RUNPATH does not.
  compile(join(inner, library("middle")), library("middle"), middle, [...link, "-lbase"]);
  compile(own, library("outer"), outer, [
    ...link,
    "-lmiddle",
    "-Wl,--disable-new-dtags,-rpath,$ORIGIN/inner",
  ]);
  expectOutput("one run path for all", run("inherited-run-path", answer(own)), ["answer: 42"]);

  rmSync(join(inner, library("base")));
  expectOutput(
    "a missing library",
    run("missing", `try { ${answer(own).trim()} } catch (error) { console.log(error.name + ": " + error.message); }\n`),
    [`TypeError: Failed to load library: ${own} (`, "libbase.so: cannot open shared object file"],
  );
}

/** What the FFI keeps for a script counts against its memory limit: a loop of it ends near the limit (#4038). */
async function checkMemoryLimit(): Promise<void> {
  // An uncounted record of a type or a function pointer took about as much again as its counted objects: the loop
  // ended in the limit's error then too, 54 to 61 MB above a program that makes none, in place of 33 to 35.
  const most = 45 * 1024 * 1024;
  const loops: Record<string, string> = {
    bind: `lib.bind("ffi_allocate_bytes", { args: ["u32"], returns: "pointer" })`,
    struct: `FFI.struct({ a: "i32", b: "i32" })`,
    callback: `FFI.callback({ args: ["i32"], returns: "i32" })`,
    pointer: `Unary.at(symbol.offset(1000 * i + k))`,
  };
  const run = (name: string, body: string, thousands = 1000) => {
    const script = join(scratch, `limit-${name}.js`);
    writeFileSync(
      script,
      `const lib = FFI.open(${JSON.stringify(resolve(FIXTURE_LIBRARY))});
const symbol = lib.symbol("negate_i32");
const Unary = FFI.callback({ args: ["i32"], returns: "i32" });
const thousand = Array.from({ length: 1000 }, (_, i) => i);
for (const i of thousand.slice(0, ${thousands})) for (const k of thousand) ${body};
`,
    );
    return runWithPeakRss([resolve(RUNNER), script, "--allow-ffi", "--max-memory=32MiB"]);
  };
  const nothing = await run("nothing", "i + k");
  if (nothing.exitCode !== 0) throw new Error(`the empty loop failed:\n${nothing.output}`);
  for (const [name, body] of Object.entries(loops)) {
    const limited = await run(name, body);
    if (limited.exitCode === 0 || !/memory limit/.test(limited.output))
      throw new Error(`${name}: a million should not fit into 32 MiB (exit ${limited.exitCode})\n${limited.output}`);
    assertPeakRssBelow(limited, `${name} under --max-memory=32MiB`, (nothing.peakRssBytes ?? 0) + most);
  }
  // A closed callback gives its signature back, all but some 50 bytes.
  const closed = await run("closed", "Unary.create((value) => value).close()", 400);
  if (closed.exitCode !== 0) throw new Error(`400,000 closed callbacks failed:\n${closed.output}`);
  assertPeakRssBelow(closed, "closed callbacks under --max-memory=32MiB", (nothing.peakRssBytes ?? 0) + most);
}

try {
  console.log("FFI libraries...");
  checkSideBySide();
  await checkMemoryLimit();
  if (process.platform === "win32") checkWindowsNeighbours();
  else checkNeighbours();
} finally {
  clean(scratch);
}
console.log("FFI libraries OK");
