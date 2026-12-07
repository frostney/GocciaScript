#!/usr/bin/env bun
/**
 * test-regenerate-json5-tests.ts
 *
 * Self-contained tests for scripts/regenerate-json5-tests.js: verifies ESM test
 * loading via node:module registerHooks, value/error case serialization,
 * ignoring multi-argument parse calls (options/reviver), multi-assertion tests,
 * and loud failures for missing test files, empty/zero-case test files,
 * unsupported upstream layouts, unasserted parse calls, and revision mismatches.
 *
 * Run: bun run scripts/test-regenerate-json5-tests.ts
 */

import { execFileSync } from "node:child_process";
import { mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

const SCRIPT = resolve(import.meta.dir, "regenerate-json5-tests.js");

function runGit(cwd: string, args: string[]): string {
  return execFileSync("git", ["-C", cwd, ...args], { encoding: "utf8" }).trim();
}

function makeFakeRepo(root: string, name: string, files: Record<string, string>): { dir: string; sha: string } {
  const dir = join(root, name);
  mkdirSync(dir, { recursive: true });
  for (const [relPath, content] of Object.entries(files)) {
    const fullPath = join(dir, relPath);
    mkdirSync(resolve(fullPath, ".."), { recursive: true });
    writeFileSync(fullPath, content, "utf8");
  }
  runGit(dir, ["init", "-q"]);
  runGit(dir, ["add", "."]);
  runGit(dir, [
    "-c",
    "user.name=Test",
    "-c",
    "user.email=test@example.com",
    "commit",
    "-q",
    "-m",
    "fixture",
  ]);
  const sha = runGit(dir, ["rev-parse", "HEAD"]);
  return { dir, sha };
}

function runGenerator(repoDir: string, sha: string, outputFile: string): { exitCode: number; stdout: string; stderr: string } {
  const res = Bun.spawnSync(["node", SCRIPT, repoDir, sha, outputFile], {
    stdout: "pipe",
    stderr: "pipe",
  });
  return {
    exitCode: res.exitCode,
    stdout: new TextDecoder().decode(res.stdout),
    stderr: new TextDecoder().decode(res.stderr),
  };
}

function assert(condition: unknown, message: string): asserts condition {
  if (!condition) {
    throw new Error(`Assertion failed: ${message}`);
  }
}

const VALID_LIB_INDEX = `
export function parse(text, reviverOrOptions) {
  if (arguments.length > 1) {
    if (typeof reviverOrOptions === "function") {
      return reviverOrOptions("", text);
    }
    if (reviverOrOptions && reviverOrOptions.bigint === "bad") {
      throw new TypeError("bad option");
    }
    return 42n;
  }
  if (text === "{}") return {};
  if (text === "-0") return -0;
  if (text === "NaN") return NaN;
  if (text === "Infinity") return Infinity;
  if (text === "-Infinity") return -Infinity;
  if (text === '{"__proto__":1}') return Object.defineProperty({}, "__proto__", { value: 1, enumerable: true });
  if (text === "12345") return 12345;
  const err = new SyntaxError("JSON5: invalid input");
  err.lineNumber = 1;
  err.columnNumber = 1;
  throw err;
}
export function stringify(value) {
  return JSON.stringify(value);
}
export default { parse, stringify };
`;

const VALID_PARSE_TEST = `
import { test } from "node:test";
import assert from "node:assert";
import * as JSON5 from "../lib/index.js";

test("parse: parses empty objects", () => {
  assert.deepStrictEqual(JSON5.parse("{}"), {});
});

test("parse: parses special numbers", () => {
  assert.ok(Object.is(JSON5.parse("-0"), -0));
  assert.ok(Number.isNaN(JSON5.parse("NaN")));
  assert.strictEqual(JSON5.parse("Infinity"), Infinity);
  assert.strictEqual(JSON5.parse("-Infinity"), -Infinity);
});

test("parse: preserves __proto__ property names", () => {
  assert.strictEqual(JSON5.parse('{"__proto__":1}').__proto__, 1);
});

test("parse(text, {bigint: true}): ignored multi-arg option calls", () => {
  assert.strictEqual(JSON5.parse("12345", { bigint: true }), 42n);
  assert.throws(() => JSON5.parse("1", { bigint: "bad" }), TypeError);
});

test("parse: single-arg call after ignored multi-arg call", () => {
  JSON5.parse("1", { bigint: true });
  assert.strictEqual(JSON5.parse("12345"), 12345);
});

test("parse(text, reviver): ignored reviver calls and extra asserts", () => {
  const value = JSON5.parse("revived", (k, v) => v);
  assert.strictEqual(value, "revived");
  assert.strictEqual(typeof value, "string");
});

test("parse: async test support", async () => {
  await Promise.resolve();
  assert.strictEqual(JSON5.parse("12345"), 12345);
});
`;

const VALID_ERRORS_TEST = `
import { test } from "node:test";
import assert from "node:assert";
import * as JSON5 from "../lib/index.js";

function throwsWith(fn, { message, lineNumber, columnNumber }) {
  assert.throws(fn, (err) => {
    assert.ok(message.test(err.message));
    assert.strictEqual(err.lineNumber, lineNumber);
    assert.strictEqual(err.columnNumber, columnNumber);
    return true;
  });
}

test("parse errors: throws on empty input", () => {
  throwsWith(() => JSON5.parse(""), {
    message: /^JSON5: invalid input/,
    lineNumber: 1,
    columnNumber: 1,
  });
});

test("parse errors: throws on multiple cases in one test", () => {
  for (const input of ["bad1", "bad2"]) {
    throwsWith(() => JSON5.parse(input), {
      message: /^JSON5: invalid input/,
      lineNumber: 1,
      columnNumber: 1,
    });
  }
});

test("parse errors: validator assertions do not consume prior queued parse", () => {
  const prior = JSON5.parse("{}");
  throwsWith(() => JSON5.parse("bad3"), {
    message: /^JSON5: invalid input/,
    lineNumber: 1,
    columnNumber: 1,
  });
  assert.deepStrictEqual(prior, {});
});
`;

const tmp = mkdtempSync(join(tmpdir(), "goccia-test-json5-regen-"));

try {
  // 1. Valid ESM layout produces expected cases and ignores multi-arg calls.
  {
    const repo = makeFakeRepo(tmp, "valid-esm", {
      "package.json": JSON.stringify({ name: "json5", type: "module" }),
      "lib/index.js": VALID_LIB_INDEX,
      "test/parse.test.js": VALID_PARSE_TEST,
      "test/errors.test.js": VALID_ERRORS_TEST,
    });
    const out = join(tmp, "valid-out.js");
    const res = runGenerator(repo.dir, repo.sha, out);
    assert(res.exitCode === 0, `expected exit 0, got ${res.exitCode}: ${res.stderr}`);
    const generated = readFileSync(out, "utf8");
    assert(
      generated.includes(`// Upstream json5/json5 revision: ${repo.sha}\n`),
      "generated suite should record upstream revision",
    );
    const match = generated.match(/^const cases = (\[.*\]);$/m);
    assert(match !== null, "generated suite should contain serialized cases");
    const cases = JSON.parse(match[1]);
    assert(cases.length === 13, `expected 13 cases (9 valid + 4 invalid), got ${cases.length}`);

    const ids = cases.map((c: { id: string }) => c.id);
    assert(ids[0] === "parses empty objects", `unexpected first id: ${ids[0]}`);
    assert(ids[1] === "parses special numbers (1)", `expected disambiguated multi-case id, got: ${ids[1]}`);
    assert(ids[4] === "parses special numbers (4)", `expected 4th multi-case id, got: ${ids[4]}`);
    assert(ids[5] === "preserves __proto__ property names", `unexpected id[5]: ${ids[5]}`);
    assert(
      JSON.stringify(cases[5].expected) ===
        JSON.stringify({ type: "object", entries: [{ key: "__proto__", value: { type: "number", value: "1" } }] }),
      "should encode full parsed object for __proto__ case",
    );
    assert(ids[6] === "single-arg call after ignored multi-arg call", `unexpected id[6]: ${ids[6]}`);
    assert(ids[7] === "async test support", `unexpected id[7]: ${ids[7]}`);
    assert(ids[8] === "throws on empty input" && cases[8].valid === false && cases[8].source === "", "invalid case 1 mismatch");
    assert(ids[9] === "throws on multiple cases in one test (1)" && cases[9].source === "bad1", "invalid case 2 mismatch");
    assert(ids[10] === "throws on multiple cases in one test (2)" && cases[10].source === "bad2", "invalid case 3 mismatch");
    assert(
      ids[11] === "validator assertions do not consume prior queued parse (1)" && cases[11].valid === false && cases[11].source === "bad3",
      "invalid case 4 should be recorded before deferred valid assertion",
    );
    assert(
      ids[12] === "validator assertions do not consume prior queued parse (2)" && cases[12].valid === true && cases[12].source === "{}",
      "deferred valid assertion should be recorded after throwsWith",
    );
    console.log("ok: valid ESM layout");
  }

  // 2. Missing test file fails loudly naming what was expected.
  {
    const repo = makeFakeRepo(tmp, "missing-test", {
      "package.json": JSON.stringify({ name: "json5", type: "module" }),
      "lib/index.js": VALID_LIB_INDEX,
      "test/parse.test.js": VALID_PARSE_TEST,
    });
    const out = join(tmp, "missing-out.js");
    const res = runGenerator(repo.dir, repo.sha, out);
    assert(res.exitCode !== 0, "expected non-zero exit for missing errors.test.js");
    assert(
      res.stderr.includes("Missing expected upstream test file") && res.stderr.includes("errors.test.js"),
      `unexpected stderr for missing test file: ${res.stderr}`,
    );
    console.log("ok: missing test file fails loudly");
  }

  // 3. Test file yielding no cases fails loudly (both 0 registered tests and 0 cases).
  {
    const repoNoTests = makeFakeRepo(tmp, "no-tests", {
      "package.json": JSON.stringify({ name: "json5", type: "module" }),
      "lib/index.js": VALID_LIB_INDEX,
      "test/parse.test.js": "export const noop = true;\n",
      "test/errors.test.js": VALID_ERRORS_TEST,
    });
    const resNoTests = runGenerator(repoNoTests.dir, repoNoTests.sha, join(tmp, "no-tests-out.js"));
    assert(resNoTests.exitCode !== 0, "expected non-zero exit when file registers no tests");
    assert(
      resNoTests.stderr.includes("registered no tests") && resNoTests.stderr.includes("parse.test.js"),
      `unexpected stderr for no registered tests: ${resNoTests.stderr}`,
    );

    const repoZeroCases = makeFakeRepo(tmp, "zero-cases", {
      "package.json": JSON.stringify({ name: "json5", type: "module" }),
      "lib/index.js": VALID_LIB_INDEX,
      "test/parse.test.js": VALID_PARSE_TEST,
      "test/errors.test.js": `import { test } from "node:test"; test("noop", () => {});\n`,
    });
    const resZeroCases = runGenerator(repoZeroCases.dir, repoZeroCases.sha, join(tmp, "zero-cases-out.js"));
    assert(resZeroCases.exitCode !== 0, "expected non-zero exit when errors.test.js yields no cases");
    assert(
      resZeroCases.stderr.includes("yielded no invalid parse cases") && resZeroCases.stderr.includes("errors.test.js"),
      `unexpected stderr for zero cases: ${resZeroCases.stderr}`,
    );
    console.log("ok: zero-case test files fail loudly");
  }

  // 4. Unknown / legacy CommonJS upstream layout fails loudly naming expected ESM layout.
  {
    const repo = makeFakeRepo(tmp, "legacy-cjs", {
      "package.json": JSON.stringify({ name: "json5", main: "lib/index.js" }),
      "lib/index.js": "module.exports = { parse() {} };\n",
      "test/parse.js": "require('tap');\n",
      "test/errors.js": "require('tap');\n",
    });
    const res = runGenerator(repo.dir, repo.sha, join(tmp, "cjs-out.js"));
    assert(res.exitCode !== 0, "expected non-zero exit for non-ESM upstream layout");
    assert(
      res.stderr.includes("Unsupported upstream layout") && res.stderr.includes('"type" to be "module"'),
      `unexpected stderr for non-ESM layout: ${res.stderr}`,
    );
    console.log("ok: non-ESM upstream layout fails loudly");
  }

  // 5. Unasserted single-argument JSON5.parse call fails loudly.
  {
    const repo = makeFakeRepo(tmp, "unasserted-parse", {
      "package.json": JSON.stringify({ name: "json5", type: "module" }),
      "lib/index.js": VALID_LIB_INDEX,
      "test/parse.test.js": `
        import { test } from "node:test";
        import * as JSON5 from "../lib/index.js";
        test("parse: unasserted", () => { JSON5.parse("{}"); });
      `,
      "test/errors.test.js": VALID_ERRORS_TEST,
    });
    const res = runGenerator(repo.dir, repo.sha, join(tmp, "unasserted-out.js"));
    assert(res.exitCode !== 0, "expected non-zero exit for unasserted JSON5.parse");
    assert(
      res.stderr.includes("Unasserted single-argument JSON5.parse"),
      `unexpected stderr for unasserted parse: ${res.stderr}`,
    );
    console.log("ok: unasserted single-arg parse fails loudly");
  }

  // 6. Revision mismatch fails loudly.
  {
    const repo = makeFakeRepo(tmp, "rev-mismatch", {
      "package.json": JSON.stringify({ name: "json5", type: "module" }),
      "lib/index.js": VALID_LIB_INDEX,
      "test/parse.test.js": VALID_PARSE_TEST,
      "test/errors.test.js": VALID_ERRORS_TEST,
    });
    const res = runGenerator(repo.dir, "0".repeat(40), join(tmp, "rev-out.js"));
    assert(res.exitCode !== 0, "expected non-zero exit for revision mismatch");
    assert(
      res.stderr.includes("Suite revision mismatch"),
      `unexpected stderr for revision mismatch: ${res.stderr}`,
    );
    console.log("ok: revision mismatch fails loudly");
  }

  console.log("All regenerate-json5-tests checks passed.");
} finally {
  rmSync(tmp, { recursive: true, force: true });
}
