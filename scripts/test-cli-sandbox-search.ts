#!/usr/bin/env bun
/**
 * test-cli-sandbox-search.ts
 *
 * Sandbox filesystem search through GocciaRunner's sandbox mode: every case
 * in fixtures/sandbox-search/vectors.json (fs.globSync, and grep and
 * fuzzyFind from goccia:search) against its expected result, the callback
 * and async-iterator forms of fs.glob, timestamps left alone, and a
 * catastrophic pattern stopped by the RegExp step limit.
 */

import { deepStrictEqual } from "node:assert";
import { mkdirSync, readFileSync, writeFileSync } from "fs";
import { dirname, join } from "path";
import { RUNNER } from "./test-cli/binaries";
import { makeTmpFactory, clean } from "./test-cli/tmpdir";
import { describeUnreportedRunsSince, runsReported, spawnSync } from "./test-cli/spawn";

const makeTmp = makeTmpFactory("goccia-search-");

type FileSpec = string | { base64: string };
type Vectors = {
  trees: Record<string, Record<string, FileSpec>>;
  glob: { name: string; tree: string; pattern: string | string[]; options?: object; expect: unknown }[];
  fuzzyFind: { name: string; tree: string; query: string; options?: object; expect: unknown }[];
  grep: { name: string; tree: string; pattern: string; options?: object; expect: unknown }[];
  errors: { name: string; tree: string; api: "glob" | "fuzzyFind" | "grep"; args: unknown[]; error: string }[];
};

const vectors: Vectors = JSON.parse(readFileSync("fixtures/sandbox-search/vectors.json", "utf8"));
const failures: string[] = [];

/**
 * Notes a failure with what the last runs returned, of those since the last
 * noted failure or, for the first, since the start: exit code, signal, the
 * byte counts of both streams and stderr (test-cli/spawn.ts), so an empty
 * stdout shows as that.
 */
function fail(message: string): void {
  failures.push(`${message}${describeUnreportedRunsSince()}`);
}

/**
 * Writes the tree and an entry script to the host, runs the entry in
 * sandbox mode and returns its stdout. The entry removes itself before it
 * searches, so the tree is exactly the vectors' tree.
 */
function runInTree(tree: Record<string, FileSpec>, body: string, extraArgs: string[] = []): string {
  const tmp = makeTmp();
  try {
    const root = join(tmp, "tree");
    for (const [path, spec] of Object.entries(tree)) {
      const target = join(root, ...path.split("/").filter(Boolean));
      mkdirSync(dirname(target), { recursive: true });
      writeFileSync(target, typeof spec === "string" ? spec : Buffer.from(spec.base64, "base64"));
    }
    const entry = "/__search_entry__.js";
    writeFileSync(
      join(root, entry),
      [
        'import fs from "fs";',
        'import { grep, fuzzyFind } from "goccia:search";',
        `fs.rmSync(${JSON.stringify(entry)});`,
        body,
      ].join("\n"),
    );
    const proc = spawnSync(
      [RUNNER, "--copy-rw", `${root}=/`, `--entry=${entry}`, "--source-type=module", ...extraArgs],
      { stdout: "pipe", stderr: "pipe" },
    );
    const stdout = proc.stdout.toString();
    if (proc.exitCode !== 0) throw new Error(`runner exited ${proc.exitCode}:\n${stdout}${proc.stderr.toString()}`);
    return stdout;
  } finally {
    clean(tmp);
  }
}

// -- the shared vectors --------------------------------------------------------

for (const treeName of Object.keys(vectors.trees)) {
  const cases = [
    ...vectors.glob.filter((c) => c.tree === treeName).map((c) => ({ kind: "glob", name: c.name, call: [c.pattern, c.options], expect: c.expect })),
    ...vectors.fuzzyFind.filter((c) => c.tree === treeName).map((c) => ({ kind: "fuzzyFind", name: c.name, call: [c.query, c.options], expect: c.expect })),
    ...vectors.grep.filter((c) => c.tree === treeName).map((c) => ({ kind: "grep", name: c.name, call: [c.pattern, c.options], expect: c.expect })),
    ...vectors.errors.filter((c) => c.tree === treeName).map((c) => ({ kind: c.api, name: c.name, call: c.args, error: c.error })),
  ];
  const body = [
    `const cases = ${JSON.stringify(cases.map((c) => ({ kind: c.kind, call: c.call })))};`,
    "const apis = { glob: (a, b) => fs.globSync(a, b), fuzzyFind: (a, b) => fuzzyFind(a, b), grep: (a, b) => grep(a, b) };",
    "const results = cases.map((c) => {",
    "  const args = c.call.filter((value) => value !== null);",
    "  try { return { value: apis[c.kind](...args) }; }",
    "  catch (error) { return { error: error.name, message: String(error.message) }; }",
    "});",
    "console.log(JSON.stringify(results));",
  ].join("\n");
  let results: { value?: unknown; error?: string; message?: string }[];
  try {
    results = JSON.parse(runInTree(vectors.trees[treeName], body).trim());
  } catch (error) {
    fail(`tree ${treeName}: ${(error as Error).message}`);
    continue;
  }
  cases.forEach((c, index) => {
    const got = results[index];
    try {
      if ("error" in c) {
        if (got.error !== c.error) throw new Error(`expected ${c.error}, got ${JSON.stringify(got)}`);
      } else {
        if (got.error !== undefined) throw new Error(`threw ${got.error}: ${got.message}`);
        deepStrictEqual(got.value, c.expect);
      }
    } catch (error) {
      fail(`${c.kind}: ${c.name}: ${(error as Error).message}`);
    }
  });
  console.log(`vectors (${treeName}): ${cases.length} cases`);
}

// -- the callback and async-iterator forms -------------------------------------

{
  const tree = vectors.trees.project;
  const body = [
    "const sync = fs.globSync(\"**/*.ts\");",
    "const viaCallback = await new Promise((resolve, reject) =>",
    "  fs.glob(\"**/*.ts\", (error, paths) => (error ? reject(error) : resolve(paths))));",
    "const viaOptionsCallback = await new Promise((resolve) => fs.glob(\"*.ts\", { cwd: \"/src\" }, (error, paths) => resolve(paths)));",
    "const iterated = [];",
    "for await (const path of fs.promises.glob(\"**/*.ts\")) iterated.push(path);",
    "const iterator = fs.promises.glob(\"src/*\");",
    "const first = await iterator.next();",
    "const closed = await iterator.return();",
    "const after = await iterator.next();",
    "let syncThrow = '';",
    "try { fs.glob(\"a/../b\", () => {}); } catch (error) { syncThrow = error.name; }",
    "console.log(JSON.stringify({ same: JSON.stringify(sync) === JSON.stringify(viaCallback) && JSON.stringify(sync) === JSON.stringify(iterated),",
    "  viaOptionsCallback, first, closed, after, syncThrow, hasAsyncIterator: typeof iterator[Symbol.asyncIterator] }));",
  ].join("\n");
  try {
    const got = JSON.parse(runInTree(tree, body).trim());
    deepStrictEqual(got, {
      same: true,
      viaOptionsCallback: ["index.ts"],
      first: { value: "src/app.tsx", done: false },
      closed: { done: true },
      after: { done: true },
      syncThrow: "TypeError",
      hasAsyncIterator: "function",
    });
    console.log("fs.glob and fs.promises.glob: ok");
  } catch (error) {
    fail(`fs.glob forms: ${(error as Error).message}`);
  }
}

// -- searching changes no timestamp --------------------------------------------

{
  const body = [
    "const paths = fs.globSync(\"**\", { cwd: \"/\" }).map((p) => \"/\" + p);",
    "const stamp = () => paths.map((p) => { const s = fs.statSync(p); return [p, s.atimeMs, s.mtimeMs, s.ctimeMs].join(); }).join(\"\\n\");",
    "const before = stamp();",
    "grep(\"export\", { context: 2 });",
    "fuzzyFind(\"ctrl\");",
    "fs.globSync(\"**/*\");",
    "console.log(stamp() === before ? \"unchanged\" : \"changed\");",
  ].join("\n");
  try {
    const out = runInTree(vectors.trees.project, body).trim();
    if (out !== "unchanged") throw new Error(out);
    console.log("timestamps: ok");
  } catch (error) {
    fail(`timestamps: ${(error as Error).message}`);
  }
}

// -- a catastrophic pattern stops at the step limit ----------------------------

{
  const body = [
    "fs.writeFileSync(\"/long.txt\", \"a\".repeat(30000) + \"!\\n\");",
    "try { grep(\"(a+)+$\", { regex: true, glob: \"long.txt\" }); console.log(\"returned\"); }",
    "catch (error) { console.log(error.name + \": \" + /step count exceeded/.test(error.message)); }",
  ].join("\n");
  try {
    const out = runInTree({ "/readme.md": "x\n" }, body, ["--timeout=20000"]).trim();
    if (out !== "Error: true") throw new Error(out);
    console.log("step limit: ok");
  } catch (error) {
    fail(`step limit: ${(error as Error).message}`);
  }
}

// -- a search's native work counts against the instruction cap ---------------
//
// Each case runs one script over two trees that cost the same JavaScript work
// (neither finds the text): the smallest cap at which it finishes over the
// small tree must stop it over the large one with the instruction limit. The
// scan cases keep the paths and line counts and lengthen the lines; the walk
// case adds files the glob does not select.

/** "done", "limit" (the instruction limit stopped the run), or a thrown error for anything else. */
function runCapped(tree: Record<string, FileSpec>, body: string, cap: number): "done" | "limit" {
  try {
    const out = runInTree(tree, body, [`--max-instructions=${cap}`]).trim();
    if (out === "done") return "done";
    throw new Error(`unexpected output at cap ${cap}: ${out}`);
  } catch (error) {
    if (/Execution exceeded instruction limit of \d+/.test((error as Error).message)) return "limit";
    throw error;
  }
}

/** margin: the large tree must also stop at the small tree's cap plus this many units. */
function checkCap(name: string, body: string, small: Record<string, FileSpec>, large: Record<string, FileSpec>, margin = 0) {
  try {
    let low = 1;
    let high = 100000;
    if (runCapped(small, body, high) !== "done") throw new Error(`the small tree did not finish within ${high}`);
    while (low < high) {
      const middle = Math.floor((low + high) / 2);
      if (runCapped(small, body, middle) === "done") high = middle;
      else low = middle + 1;
    }
    if (runCapped(small, body, low) !== "done") throw new Error(`the small tree did not finish at ${low}`);
    if (runCapped(large, body, low + margin) !== "limit") throw new Error(`the large tree finished within ${low + margin}`);
    console.log(`${name}: ok (${low})`);
  } catch (error) {
    fail(`${name}: ${(error as Error).message}`);
  }
}

{
  const short: Record<string, FileSpec> = {};
  const long: Record<string, FileSpec> = {};
  for (let i = 0; i < 14; i++) {
    short[`/f${i}.txt`] = "a\n";
    long[`/f${i}.txt`] = "a".repeat(1024 * 1024) + "\n";
  }
  checkCap("literal scan cap", 'grep("b", { glob: "*.txt" }); console.log("done");', short, long);
  checkCap("ignoreCase scan cap", 'grep("ab", { glob: "*.txt", ignoreCase: true }); console.log("done");', short, long);
  checkCap("regex scan cap", 'grep("ab", { glob: "*.txt", regex: true }); console.log("done");', short, long);
}

// One attempt per line that does the work itself: over 1 MiB "a" lines, ^a*b
// runs a greedy loop and backtracks it in the matcher's dispatch loop, which
// 1 MiB "c" lines at the same positions (no match either) never enter. The
// margin keeps the positions' own polls from passing for the attempt's.
{
  const fewer: Record<string, FileSpec> = {};
  const more: Record<string, FileSpec> = {};
  for (let i = 0; i < 14; i++) {
    fewer[`/f${i}.txt`] = "c".repeat(1024 * 1024) + "\n";
    more[`/f${i}.txt`] = "a".repeat(1024 * 1024) + "\n";
  }
  checkCap("regex attempt cap", 'grep("^a*b", { glob: "*.txt", regex: true }); console.log("done");', fewer, more, 100);
}

// Short lookarounds that add up: ^(?:(?=a{200})a)*b over 100,000 "a"s runs a
// 200-step lookahead per character, each under the dispatch loop's poll
// interval, while the outer loop takes a few steps per character. 100,000 "c"s
// at the same positions never enter the loop.
{
  const fewer: Record<string, FileSpec> = { "/f.txt": "c".repeat(100000) + "\n" };
  const more: Record<string, FileSpec> = { "/f.txt": "a".repeat(100000) + "\n" };
  checkCap("lookaround cap", 'grep("^(?:(?=a{200})a)*b", { glob: "*.txt", regex: true }); console.log("done");', fewer, more, 100);
}

// A backreference compares its whole capture in one step: over 8,000 "a"s,
// ^(a+)\1b compares about 16 million code points that 8,000 "b"s at the same
// positions do not. Measured on Linux x86-64, the "a"s' other work costs some
// 30 units more and the comparisons some 230: a margin of 100 tells them apart.
{
  const fewer: Record<string, FileSpec> = { "/f.txt": "b".repeat(8000) + "\n" };
  const more: Record<string, FileSpec> = { "/f.txt": "a".repeat(8000) + "\n" };
  checkCap("backreference cap", 'grep("^(a+)\\\\1b", { glob: "*.txt", regex: true }); console.log("done");', fewer, more, 100);
}

{
  const few: Record<string, FileSpec> = { "/f.txt": "a\n" };
  const many: Record<string, FileSpec> = { "/f.txt": "a\n" };
  for (let i = 0; i < 3000; i++) many[`/u${i}.dat`] = "x";
  checkCap("walk cap", 'grep("b", { glob: "*.txt" }); console.log("done");', few, many);
}

// -- adversarial inputs stay cheap ---------------------------------------------

{
  const body = [
    "fs.writeFileSync(\"/long.txt\", \"a\".repeat(400000) + \"\\n\");",
    "const started = Date.now();",
    "const literal = grep(\"a\".repeat(200000) + \"b\", { glob: \"long.txt\" }).matches.length;",
    "const fuzzy = fuzzyFind(\"q\".repeat(1000000)).matches.length;",
    "let glob = \"\";",
    "try { fs.globSync(\"{a,b}\".repeat(10) + \"x\".repeat(20000)); } catch (error) { glob = error.name; }",
    "let long = \"\";",
    "try { fs.globSync(\"x\".repeat(1000000)); } catch (error) { long = error.name; }",
    "console.log(JSON.stringify({ literal, fuzzy, glob, long }));",
  ].join("\n");
  try {
    const startedAt = Date.now();
    const out = JSON.parse(runInTree({ "/readme.md": "x\n" }, body, ["--timeout=30000"]).trim());
    deepStrictEqual(out, { literal: 0, fuzzy: 0, glob: "TypeError", long: "TypeError" });
    console.log(`adversarial inputs: ok (${Date.now() - startedAt} ms)`);
  } catch (error) {
    fail(`adversarial inputs: ${(error as Error).message}`);
  }
}

// -- a deep tree is walked without native recursion --------------------------

{
  const body = [
    "const depth = 3000;",
    "fs.mkdirSync(\"/\" + Array.from({ length: depth }, () => \"d\").join(\"/\"), { recursive: true });",
    "console.log(JSON.stringify({ all: fs.globSync(\"**\").length, deepest: fs.globSync(\"**/d\").length }));",
  ].join("\n");
  try {
    const out = JSON.parse(runInTree({ "/readme.md": "x\n" }, body, ["--max-fs-nodes=8192"]).trim());
    deepStrictEqual(out, { all: 3001, deepest: 3000 });
    console.log("deep tree: ok");
  } catch (error) {
    fail(`deep tree: ${(error as Error).message}`);
  }
}

// -- a refused reservation leaves the memory ledger as it was ------------------

{
  const body = [
    "const sizes = [100000, 200000, 400000, 800000, 1600000];",
    "for (const n of sizes) fs.writeFileSync(\"/lines-\" + n + \".txt\", \"\\n\".repeat(n));",
    "const held = [];",
    "const fill = () => { let count = 0; try { for (const _ of Array.from({ length: 1000 })) { held.push(new Uint8Array(1 << 20)); count++; } } catch (error) {} return count; };",
    "const first = fill();",
    "let refused = 0;",
    // one pass: refusals in a row that free nothing end the run at the eighth (ADR 0210), and one leaking round is
    // already far past the bound below
    "for (const n of sizes) { try { grep(\"x\", { glob: \"lines-\" + n + \".txt\" }); } catch (error) { refused++; } }",
    "const second = fill();",
    "console.log(JSON.stringify({ filled: first > 0, refused: refused > 0, second }));",
  ].join("\n");
  try {
    const out = JSON.parse(runInTree({ "/readme.md": "x\n" }, body, ["--max-memory=64MiB", "--max-fs-bytes=8MiB"]).trim());
    // A charge released without being made would let the refused round
    // free room (about 25 MiB here); garbage collected on the way accounts
    // for a few MiB at most.
    if (!out.filled || !out.refused || out.second > 6) throw new Error(JSON.stringify(out));
    console.log("memory ledger after refusals: ok");
  } catch (error) {
    fail(`memory ledger: ${(error as Error).message}`);
  }
}

// -- a pattern compiles under the memory limit and gives its memory back -------

{
  // Unrolled, the refused pattern is two million instructions of four bytes,
  // and each search that fits a hundred thousand: sixty that kept their
  // 400 KB would not fit together.
  const body = [
    "let refused = \"no error\";",
    "try { grep(\"(?:a{1000}){2000}\", { regex: true }); } catch (error) { refused = error.name + \": \" + /memory limit/.test(error.message); }",
    "let done = 0;",
    "for (const _ of Array.from({ length: 60 })) { grep(\"(?:a{1000}){100}\", { regex: true }); done++; }",
    "console.log(JSON.stringify({ refused, done }));",
  ].join("\n");
  try {
    const out = JSON.parse(runInTree({ "/readme.md": "x\n" }, body, ["--max-memory=16MiB", "--timeout=20000"]).trim());
    deepStrictEqual(out, { refused: "RangeError: true", done: 60 });
    console.log("pattern memory: ok");
  } catch (error) {
    fail(`pattern memory: ${(error as Error).message}`);
  }
}

// -- result arrays ignore an index setter on Array.prototype -----------------

// The search and readdir results are new arrays, so their elements are made
// with CreateDataPropertyOrThrow (ES2026 §7.3.6), which never consults the
// prototype chain.
{
  const run = (polluted: boolean) => runInTree(vectors.trees.project, [
    "let calls = 0;",
    polluted ? 'Object.defineProperty(Array.prototype, "0", { set() { calls++; }, configurable: true });' : "",
    polluted ? 'Object.defineProperty(Array.prototype, "1", { value: "inherited", writable: false, configurable: true });' : "",
    "const glob = fs.globSync(\"**/*.ts\");",
    "const readdir = fs.readdirSync(\"/src\");",
    "const grepped = grep(\"export\", { context: 1 }).matches;",
    "const fuzzy = fuzzyFind(\"ctrl\").matches;",
    'delete Array.prototype[0]; delete Array.prototype[1];',
    "const own = (a) => Array.from({ length: a.length }, (_, i) => Object.hasOwn(a, i)).every(Boolean);",
    "console.log(JSON.stringify({ calls, glob, readdir, grepped, fuzzy,",
    "  own: [glob, readdir, grepped, grepped[0].before, grepped[0].after, fuzzy, fuzzy[0] ? fuzzy[0].positions : []].map(own) }));",
  ].join("\n")).trim();
  try {
    const clean = JSON.parse(run(false));
    const polluted = JSON.parse(run(true));
    if (clean.fuzzy.length === 0 || clean.glob.length < 2) throw new Error(`unexpected baseline ${JSON.stringify(clean)}`);
    deepStrictEqual(polluted, clean);
    console.log("result arrays under a polluted Array.prototype: ok");
  } catch (error) {
    fail(`polluted Array.prototype: ${(error as Error).message}`);
  }
}

if (failures.length > 0) {
  console.error(`\n${failures.length} failure(s):`);
  for (const failure of failures) console.error(`  - ${failure.replace(/\n/g, "\n    ")}`);
  // Each failure has its runs: the runs after the last one passed.
  runsReported();
  process.exit(1);
}
console.log("\nAll test-cli-sandbox-search.ts tests passed.");
