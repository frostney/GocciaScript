#!/usr/bin/env bun
/**
 * test-regenerate-json5-tests.ts
 *
 * Self-contained tests for scripts/regenerate-json5-tests.js: verifies ESM test
 * loading via node:module registerHooks, exact generated file text and full
 * encodeValue serialization, call-time value encoding, nested
 * describe/suite/it/test/t.test and hooks, skip/todo/only handling,
 * node:assert/strict and local test helpers, ignoring multi-argument parse
 * calls, and loud failures for unattributable parse calls, non-SyntaxError
 * parse throws, unsupported layouts, imports, node:test forms, assertions,
 * unrun tests, duplicate ids, and revision mismatches.
 *
 * Run: bun run scripts/test-regenerate-json5-tests.ts
 */

import { cpSync, existsSync, mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { recordSpawned } from "./test-cli/spawn";

const SCRIPT = resolve(import.meta.dir, "regenerate-json5-tests.js");

const tmp = mkdtempSync(join(tmpdir(), "goccia-test-json5-regen-"));
const emptyGitConfig = join(tmp, "empty.gitconfig");
writeFileSync(emptyGitConfig, "", "utf8");

function isolatedGitEnv(): Record<string, string | undefined> {
  const env: Record<string, string | undefined> = { ...process.env };
  delete env.GIT_CONFIG_PARAMETERS;
  delete env.GIT_CONFIG_COUNT;
  env.GIT_CONFIG_GLOBAL = emptyGitConfig;
  env.GIT_CONFIG_NOSYSTEM = "1";
  return env;
}

async function runProcess(
  cmd: string[],
  env?: Record<string, string | undefined>,
): Promise<{ exitCode: number; stdout: string; stderr: string }> {
  const proc = Bun.spawn(cmd, {
    stdout: "pipe",
    stderr: "pipe",
    env: env ?? process.env,
  });
  const [stdout, stderr, exitCode] = await Promise.all([
    new Response(proc.stdout).text(),
    new Response(proc.stderr).text(),
    proc.exited,
  ]);
  recordSpawned(cmd, proc, stdout, stderr);
  return { exitCode, stdout, stderr };
}

async function runGit(cwd: string, args: string[]): Promise<string> {
  const res = await runProcess(["git", "-C", cwd, ...args], isolatedGitEnv());
  if (res.exitCode !== 0) {
    throw new Error(`git ${args.join(" ")} failed (exit ${res.exitCode}): ${res.stderr}`);
  }
  return res.stdout.trim();
}

let seedRepoPromise: Promise<{ gitDir: string; sha: string }> | null = null;

function getSeedRepo(): Promise<{ gitDir: string; sha: string }> {
  if (seedRepoPromise === null) {
    seedRepoPromise = (async () => {
      const seedDir = join(tmp, "_git-seed");
      mkdirSync(seedDir, { recursive: true });
      writeFileSync(join(seedDir, ".gitkeep"), "", "utf8");
      await runGit(seedDir, ["init", "-q"]);
      await runGit(seedDir, ["add", "."]);
      await runGit(seedDir, [
        "-c",
        "user.name=Test",
        "-c",
        "user.email=test@example.com",
        "commit",
        "-q",
        "-m",
        "fixture",
      ]);
      const sha = await runGit(seedDir, ["rev-parse", "HEAD"]);
      return { gitDir: join(seedDir, ".git"), sha };
    })();
  }
  return seedRepoPromise;
}

async function makeFakeRepo(
  root: string,
  name: string,
  files: Record<string, string>,
): Promise<{ dir: string; sha: string }> {
  const seed = await getSeedRepo();
  const dir = join(root, name);
  mkdirSync(dir, { recursive: true });
  cpSync(seed.gitDir, join(dir, ".git"), { recursive: true });
  for (const [relPath, content] of Object.entries(files)) {
    const fullPath = join(dir, relPath);
    mkdirSync(resolve(fullPath, ".."), { recursive: true });
    writeFileSync(fullPath, content, "utf8");
  }
  return { dir, sha: seed.sha };
}

async function runGenerator(
  repoDir: string,
  sha: string,
  outputFile: string,
): Promise<{ exitCode: number; stdout: string; stderr: string }> {
  return runProcess(["node", SCRIPT, repoDir, sha, outputFile]);
}

function assert(condition: unknown, message: string): asserts condition {
  if (!condition) {
    throw new Error(`Assertion failed: ${message}`);
  }
}

async function runVariantsSettled<T>(
  items: T[],
  fn: (item: T) => Promise<void>,
): Promise<void> {
  const settled = await Promise.allSettled(items.map((item) => fn(item)));
  const errors = settled
    .filter((r): r is PromiseRejectedResult => r.status === "rejected")
    .map((r) => (r.reason instanceof Error ? r.reason.message : String(r.reason)));
  if (errors.length > 0) {
    throw new Error(errors.join("\n"));
  }
}

function parseGeneratedCases(outputFile: string): Array<{ id: string; valid: boolean; source: string; expected?: unknown }> {
  const generated = readFileSync(outputFile, "utf8");
  const match = generated.match(/^const cases = (\[.*\]);$/m);
  assert(match !== null, "generated suite should contain serialized cases");
  return JSON.parse(match[1]);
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
  if (text === "{a:{b:2}}") return { a: { b: 2 } };
  if (text === "[1,true,null,'s']") return [1, true, null, "s"];
  if (text === "null") return null;
  if (text === "true") return true;
  if (text === "false") return false;
  if (text === "-0") return -0;
  if (text === "NaN") return NaN;
  if (text === "Infinity") return Infinity;
  if (text === "-Infinity") return -Infinity;
  if (text === '{"__proto__":1}') return Object.defineProperty({}, "__proto__", { value: 1, enumerable: true });
  if (text === "12345") return 12345;
  if (text === '"a\\\\\\"\\\\\\\\\\\\n\\u2028\\u2029"') return 'a"\\\\\\n\\u2028\\u2029';
  if (text === '"\\u2028\\u2029"') return "\\u2028\\u2029";
  if (text === "1") return 1;
  if (text === "2") return 2;
  if (text === "3") return 3;
  if (text === "undef") return undefined;
  if (text === "range") throw new RangeError("JSON5: value out of range");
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

test("parse: escapes line and paragraph separators", () => {
  assert.strictEqual(JSON5.parse('"\\u2028\\u2029"'), "\\u2028\\u2029");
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

interface CheckSpec {
  label: string;
  run: () => Promise<void>;
}

const checks: CheckSpec[] = [
  // 1. Valid ESM layout produces expected cases and ignores multi-arg calls.
  {
    label: "valid ESM layout",
    async run() {
      const repo = await makeFakeRepo(tmp, "valid-esm", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const out = join(tmp, "valid-out.js");
      const res = await runGenerator(repo.dir, repo.sha, out);
      assert(res.exitCode === 0, `expected exit 0, got ${res.exitCode}: ${res.stderr}`);
      const generated = readFileSync(out, "utf8");
      assert(
        generated.includes(`// Upstream json5/json5 revision: ${repo.sha}\n`),
        "generated suite should record upstream revision",
      );
      assert(
        !generated.includes("\u2028") && !generated.includes("\u2029"),
        "generated suite should escape U+2028 and U+2029 line terminators",
      );
      const cases = parseGeneratedCases(out);
      assert(cases.length === 14, `expected 14 cases (10 valid + 4 invalid), got ${cases.length}`);

      const ids = cases.map((c) => c.id);
      assert(ids[0] === "parses empty objects", `unexpected first id: ${ids[0]}`);
      assert(ids[1] === "parses special numbers (1)", `expected disambiguated multi-case id, got: ${ids[1]}`);
      assert(JSON.stringify(cases[1].expected) === JSON.stringify({ type: "number", value: "-0" }), `expected -0 encoding, got: ${JSON.stringify(cases[1].expected)}`);
      assert(JSON.stringify(cases[2].expected) === JSON.stringify({ type: "number", value: "NaN" }), `expected NaN encoding, got: ${JSON.stringify(cases[2].expected)}`);
      assert(JSON.stringify(cases[3].expected) === JSON.stringify({ type: "number", value: "Infinity" }), `expected Infinity encoding, got: ${JSON.stringify(cases[3].expected)}`);
      assert(JSON.stringify(cases[4].expected) === JSON.stringify({ type: "number", value: "-Infinity" }), `expected -Infinity encoding, got: ${JSON.stringify(cases[4].expected)}`);
      assert(ids[4] === "parses special numbers (4)", `expected 4th multi-case id, got: ${ids[4]}`);
      assert(ids[5] === "preserves __proto__ property names", `unexpected id[5]: ${ids[5]}`);
      assert(
        JSON.stringify(cases[5].expected) ===
          JSON.stringify({ type: "object", entries: [{ key: "__proto__", value: { type: "number", value: "1" } }] }),
        "should encode full parsed object for __proto__ case",
      );
      assert(ids[6] === "single-arg call after ignored multi-arg call", `unexpected id[6]: ${ids[6]}`);
      assert(ids[7] === "async test support", `unexpected id[7]: ${ids[7]}`);
      assert(ids[8] === "escapes line and paragraph separators", `unexpected id[8]: ${ids[8]}`);
      assert(
        JSON.stringify(cases[8].expected) === JSON.stringify({ type: "string", value: "\u2028\u2029" }),
        `expected string case value, got: ${JSON.stringify(cases[8].expected)}`,
      );
      assert(ids[9] === "throws on empty input" && cases[9].valid === false && cases[9].source === "", "invalid case 1 mismatch");
      assert(ids[10] === "throws on multiple cases in one test (1)" && cases[10].source === "bad1", "invalid case 2 mismatch");
      assert(ids[11] === "throws on multiple cases in one test (2)" && cases[11].source === "bad2", "invalid case 3 mismatch");
      assert(
        ids[12] === "validator assertions do not consume prior queued parse (1)" && cases[12].valid === false && cases[12].source === "bad3",
        "invalid case 4 should be recorded before deferred valid assertion",
      );
      assert(
        ids[13] === "validator assertions do not consume prior queued parse (2)" && cases[13].valid === true && cases[13].source === "{}",
        "deferred valid assertion should be recorded after throwsWith",
      );
    },
  },

  // 2. Full generated file byte-for-byte comparison, every encodeValue branch, and call-time value encoding.
  {
    label: "exact generated file text, all encodeValue branches, and call-time encoding",
    async run() {
      const repo = await makeFakeRepo(tmp, "exact-output", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";

          test("parse: null", () => { assert.strictEqual(JSON5.parse("null"), null); });
          test("parse: true", () => { assert.strictEqual(JSON5.parse("true"), true); });
          test("parse: false", () => { assert.strictEqual(JSON5.parse("false"), false); });
          test("parse: finite number", () => { assert.strictEqual(JSON5.parse("12345"), 12345); });
          test("parse: negative zero", () => { assert.ok(Object.is(JSON5.parse("-0"), -0)); });
          test("parse: NaN", () => { assert.ok(Number.isNaN(JSON5.parse("NaN"))); });
          test("parse: Infinity", () => { assert.strictEqual(JSON5.parse("Infinity"), Infinity); });
          test("parse: -Infinity", () => { assert.strictEqual(JSON5.parse("-Infinity"), -Infinity); });
          test("parse: escaped string", () => {
            assert.strictEqual(
              JSON5.parse('"a\\\\\\"\\\\\\\\\\\\n\\u2028\\u2029"'),
              'a"\\\\\\n\\u2028\\u2029',
            );
          });
          test("parse: array", () => {
            assert.deepStrictEqual(JSON5.parse("[1,true,null,'s']"), [1, true, null, "s"]);
          });
          test("parse: nested object", () => {
            assert.deepStrictEqual(JSON5.parse("{a:{b:2}}"), { a: { b: 2 } });
          });
          test("parse: __proto__ key", () => {
            assert.strictEqual(JSON5.parse('{"__proto__":1}').__proto__, 1);
          });
          test("parse: mutates parsed object before assert", () => {
            const obj = JSON5.parse("{}");
            obj.mutated = 99;
            assert.strictEqual(obj.mutated, 99);
          });
        `,
        "test/errors.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";

          test("parse errors: syntax error", () => {
            assert.throws(() => JSON5.parse("bad"), SyntaxError);
          });
        `,
      });
      const out = join(tmp, "exact-out.js");
      const res = await runGenerator(repo.dir, repo.sha, out);
      assert(res.exitCode === 0, `expected exit 0, got ${res.exitCode}: ${res.stderr}`);
      const actual = readFileSync(out, "utf8");

      const expectedCases = [
        { id: "null", valid: true, source: "null", expected: { type: "null" } },
        { id: "true", valid: true, source: "true", expected: { type: "boolean", value: true } },
        { id: "false", valid: true, source: "false", expected: { type: "boolean", value: false } },
        { id: "finite number", valid: true, source: "12345", expected: { type: "number", value: "12345" } },
        { id: "negative zero", valid: true, source: "-0", expected: { type: "number", value: "-0" } },
        { id: "NaN", valid: true, source: "NaN", expected: { type: "number", value: "NaN" } },
        { id: "Infinity", valid: true, source: "Infinity", expected: { type: "number", value: "Infinity" } },
        { id: "-Infinity", valid: true, source: "-Infinity", expected: { type: "number", value: "-Infinity" } },
        {
          id: "escaped string",
          valid: true,
          source: '"a\\"\\\\\\n\u2028\u2029"',
          expected: { type: "string", value: 'a"\\\n\u2028\u2029' },
        },
        {
          id: "array",
          valid: true,
          source: "[1,true,null,'s']",
          expected: {
            type: "array",
            items: [
              { type: "number", value: "1" },
              { type: "boolean", value: true },
              { type: "null" },
              { type: "string", value: "s" },
            ],
          },
        },
        {
          id: "nested object",
          valid: true,
          source: "{a:{b:2}}",
          expected: {
            type: "object",
            entries: [
              {
                key: "a",
                value: {
                  type: "object",
                  entries: [{ key: "b", value: { type: "number", value: "2" } }],
                },
              },
            ],
          },
        },
        {
          id: "__proto__ key",
          valid: true,
          source: '{"__proto__":1}',
          expected: {
            type: "object",
            entries: [{ key: "__proto__", value: { type: "number", value: "1" } }],
          },
        },
        {
          id: "mutates parsed object before assert",
          valid: true,
          source: "{}",
          expected: { type: "object", entries: [] },
        },
        { id: "syntax error", valid: false, source: "bad" },
      ];
      const expectedSerialized = JSON.stringify(expectedCases)
        .replaceAll("\u2028", "\\u2028")
        .replaceAll("\u2029", "\\u2029");
      const expectedFile = `// Generated by scripts/regenerate-json5-tests.js.
// Upstream json5/json5 revision: ${repo.sha}
import * as JSON5 from "goccia:json5";

const cases = ${expectedSerialized};

const encode = (value) => {
  if (value === null) return { type: "null" };
  if (typeof value === "boolean") return { type: "boolean", value };
  if (typeof value === "string") return { type: "string", value };
  if (typeof value === "number") {
    if (Number.isNaN(value)) return { type: "number", value: "NaN" };
    if (value === Infinity) return { type: "number", value: "Infinity" };
    if (value === -Infinity) return { type: "number", value: "-Infinity" };
    if (Object.is(value, -0)) return { type: "number", value: "-0" };
    return { type: "number", value: String(value) };
  }
  if (Array.isArray(value)) {
    return { type: "array", items: value.map((item) => encode(item)) };
  }
  return {
    type: "object",
    entries: Object.getOwnPropertyNames(value).map((key) => ({
      key,
      value: encode(value[key]),
    })),
  };
};

for (const testCase of cases) {
  test(testCase.id, () => {
    if (!testCase.valid) {
      expect(() => JSON5.parse(testCase.source)).toThrow(SyntaxError);
      return;
    }
    const actual = JSON5.parse(testCase.source);
    expect(JSON.stringify(encode(actual))).toBe(
      JSON.stringify(testCase.expected),
    );
  });
}
`;
      assert(
        actual === expectedFile,
        `generated file text mismatch:\n--- actual ---\n${actual}\n--- expected ---\n${expectedFile}`,
      );

      // Unsupported value type returned by single-argument parse fails loudly.
      const repoUndef = await makeFakeRepo(tmp, "encode-unsupported", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          test("parse: unsupported return type", () => {
            assert.strictEqual(JSON5.parse("undef"), undefined);
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resUndef = await runGenerator(repoUndef.dir, repoUndef.sha, join(tmp, "encode-undef-out.js"));
      assert(resUndef.exitCode !== 0, "expected non-zero exit for unsupported expected value type");
      assert(
        resUndef.stderr.includes("Unsupported expected value type: undefined"),
        `unexpected stderr for unsupported value type: ${resUndef.stderr}`,
      );
    },
  },

  // 3. Nested describe/suite/it/test/t.test, hooks, node:assert/strict, bare assert, t.assert, and local test helper.
  {
    label: "nested describe/suite/it/test, hooks, assert/strict, and local test helper",
    async run() {
      const repo = await makeFakeRepo(tmp, "nested-and-strict", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/helper.js": `
          import assert from "node:assert/strict";
          import * as JSON5 from "../lib/index.js";
          export function checkOne() {
            assert.equal(JSON5.parse("1"), 1);
          }
        `,
        "test/parse.test.js": `
          import { describe, suite, it, test, before, after, beforeEach, afterEach } from "node:test";
          import strictAssert, { equal } from "node:assert/strict";
          import bareAssert from "assert";
          import * as JSON5 from "../lib/index.js";
          import { checkOne } from "./helper.js";

          const events = [];

          describe("parse: grouped", () => {
            before(() => events.push("outer:before"));
            after(() => {
              events.push("outer:after");
              strictAssert.deepEqual(events, [
                "outer:before",
                "inner:before",
                "outer:beforeEach",
                "inner:beforeEach",
                "leaf1",
                "outer:beforeEach",
                "inner:beforeEach",
                "sub",
                "inner:afterEach",
                "outer:afterEach",
                "inner:afterEach",
                "outer:afterEach",
                "leaf1:after",
                "outer:beforeEach",
                "inner:beforeEach",
                "leaf2",
                "inner:afterEach",
                "outer:afterEach",
                "inner:after",
                "outer:after",
              ]);
            });
            beforeEach(() => events.push("outer:beforeEach"));
            afterEach(() => events.push("outer:afterEach"));

            suite("nested", () => {
              before(() => events.push("inner:before"));
              after(() => events.push("inner:after"));
              beforeEach(() => events.push("inner:beforeEach"));
              afterEach(() => events.push("inner:afterEach"));

              it("uses strict assert and t.test", (t) => {
                events.push("leaf1");
                t.after(() => events.push("leaf1:after"));
                equal(JSON5.parse("2"), 2);
                t.test("subtest via t.assert", (st) => {
                  events.push("sub");
                  st.assert.strictEqual(JSON5.parse("3"), 3);
                });
              });

              test("uses local helper and bare assert", () => {
                events.push("leaf2");
                bareAssert.strictEqual(JSON5.parse("1"), 1);
                checkOne();
              });
            });
          });
        `,
        "test/errors.test.js": `
          import { describe, it } from "node:test";
          import assert from "node:assert/strict";
          import * as JSON5 from "../lib/index.js";
          describe("parse errors: grouped", () => {
            it("throws syntax error", () => {
              assert.throws(() => JSON5.parse("bad"), SyntaxError);
            });
          });
        `,
      });
      const out = join(tmp, "nested-out.js");
      const res = await runGenerator(repo.dir, repo.sha, out);
      assert(res.exitCode === 0, `expected exit 0, got ${res.exitCode}: ${res.stderr}`);
      const cases = parseGeneratedCases(out);
      const ids = cases.map((c) => c.id);
      assert(
        JSON.stringify(ids) ===
          JSON.stringify([
            "grouped: nested: uses strict assert and t.test",
            "grouped: nested: uses strict assert and t.test: subtest via t.assert",
            "grouped: nested: uses local helper and bare assert (1)",
            "grouped: nested: uses local helper and bare assert (2)",
            "grouped: throws syntax error",
          ]),
        `unexpected nested case ids: ${JSON.stringify(ids)}`,
      );
    },
  },

  // 4. Skipped/todo tests (options, .skip/.todo, t.skip/t.todo rollback) and .only behavior.
  {
    label: "skip, todo, t.skip/t.todo rollback, and only handling",
    async run() {
      const repo = await makeFakeRepo(tmp, "skip-todo-only", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test, describe, it, suite } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";

          test("parse: kept normal", () => {
            assert.strictEqual(JSON5.parse("1"), 1);
          });

          test("parse: option skip", { skip: "not ready" }, () => {
            assert.strictEqual(JSON5.parse("2"), 2);
          });

          test.skip("parse: shorthand skip", () => {
            assert.strictEqual(JSON5.parse("2"), 2);
          });

          describe.skip("parse: skipped group", () => {
            it("never registered", () => {
              assert.strictEqual(JSON5.parse("2"), 2);
            });
          });

          suite("parse: todo suite", { todo: "later" }, () => {
            it("never registered", () => {
              assert.strictEqual(JSON5.parse("2"), 2);
            });
          });

          it.todo("parse: placeholder todo without fn");

          test("parse: runtime t.skip rolls back earlier case", (t) => {
            assert.strictEqual(JSON5.parse("2"), 2);
            t.test("child of runtime-skipped test", () => {
              assert.strictEqual(JSON5.parse("2"), 2);
            });
            t.skip("skip after assert");
          });

          test("parse: runtime t.todo rolls back earlier case", (t) => {
            assert.strictEqual(JSON5.parse("2"), 2);
            t.todo("todo after assert");
          });

          test.only("parse: only test still runs alongside siblings", () => {
            assert.strictEqual(JSON5.parse("3"), 3);
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const out = join(tmp, "skip-out.js");
      const res = await runGenerator(repo.dir, repo.sha, out);
      assert(res.exitCode === 0, `expected exit 0, got ${res.exitCode}: ${res.stderr}`);
      const cases = parseGeneratedCases(out);
      const validIds = cases.filter((c) => c.valid).map((c) => c.id);
      assert(
        JSON.stringify(validIds) ===
          JSON.stringify([
            "kept normal",
            "only test still runs alongside siblings",
            "validator assertions do not consume prior queued parse (2)",
          ]),
        `unexpected valid ids after skip/todo/only: ${JSON.stringify(validIds)}`,
      );
      for (const expectedNotice of [
        'Skipping test "parse: option skip" (skip: not ready)',
        'Skipping test "parse: shorthand skip" (skip)',
        'Skipping suite "parse: skipped group" (skip)',
        'Skipping suite "parse: todo suite" (todo: later)',
        'Skipping test "parse: placeholder todo without fn" (todo)',
        'Skipping test "parse: runtime t.skip rolls back earlier case" (t.skip(): skip after assert)',
        'Skipping test "parse: runtime t.skip rolls back earlier case: child of runtime-skipped test" (parent skipped via t.skip())',
        'Skipping test "parse: runtime t.todo rolls back earlier case" (t.todo(): todo after assert)',
        'Note: running test "parse: only test still runs alongside siblings" with "only" option',
      ]) {
        assert(
          res.stderr.includes(expectedNotice),
          `expected stderr to include ${JSON.stringify(expectedNotice)}, got:\n${res.stderr}`,
        );
      }
    },
  },

  // 5. Wrong argument count exits 2 with usage on stderr.
  {
    label: "wrong argument count exits 2",
    async run() {
      const res = await runProcess(["node", SCRIPT]);
      assert(res.exitCode === 2, `expected exit 2, got ${res.exitCode}`);
      assert(res.stderr.includes("Usage:"), `expected usage message on stderr, got: ${res.stderr}`);
    },
  },

  // 6. Missing test file fails loudly naming what was expected.
  {
    label: "missing test file fails loudly",
    async run() {
      const repo = await makeFakeRepo(tmp, "missing-test", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": VALID_PARSE_TEST,
      });
      const res = await runGenerator(repo.dir, repo.sha, join(tmp, "missing-out.js"));
      assert(res.exitCode !== 0, "expected non-zero exit for missing errors.test.js");
      assert(
        res.stderr.includes("Missing expected upstream test file") && res.stderr.includes("errors.test.js"),
        `unexpected stderr for missing test file: ${res.stderr}`,
      );
    },
  },

  // 7. Zero-case test files fail loudly (0 registered tests and 0 matching cases).
  {
    label: "zero-case test files fail loudly",
    async run() {
      const repoNoTests = await makeFakeRepo(tmp, "no-tests", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": "export const noop = true;\n",
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resNoTests = await runGenerator(repoNoTests.dir, repoNoTests.sha, join(tmp, "no-tests-out.js"));
      assert(resNoTests.exitCode !== 0, "expected non-zero exit when file registers no tests");
      assert(
        resNoTests.stderr.includes("registered no tests") && resNoTests.stderr.includes("parse.test.js"),
        `unexpected stderr for no registered tests: ${resNoTests.stderr}`,
      );

      const repoZeroCases = await makeFakeRepo(tmp, "zero-cases", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": `import { test } from "node:test"; test("noop", () => {});\n`,
      });
      const resZeroCases = await runGenerator(repoZeroCases.dir, repoZeroCases.sha, join(tmp, "zero-cases-out.js"));
      assert(resZeroCases.exitCode !== 0, "expected non-zero exit when errors.test.js yields no cases");
      assert(
        resZeroCases.stderr.includes("yielded no invalid parse cases") && resZeroCases.stderr.includes("errors.test.js"),
        `unexpected stderr for zero cases: ${resZeroCases.stderr}`,
      );
    },
  },

  // 8. Non-ESM upstream layout and missing lib/index.js or parse export fail loudly.
  {
    label: "non-ESM layout and missing library entry fail loudly",
    async run() {
      const repoCjs = await makeFakeRepo(tmp, "legacy-cjs", {
        "package.json": JSON.stringify({ name: "json5", main: "lib/index.js" }),
        "lib/index.js": "module.exports = { parse() {} };\n",
        "test/parse.js": "require('tap');\n",
        "test/errors.js": "require('tap');\n",
      });
      const resCjs = await runGenerator(repoCjs.dir, repoCjs.sha, join(tmp, "cjs-out.js"));
      assert(resCjs.exitCode !== 0, "expected non-zero exit for non-ESM upstream layout");
      assert(
        resCjs.stderr.includes("Unsupported upstream layout") && resCjs.stderr.includes('"type" to be "module"'),
        `unexpected stderr for non-ESM layout: ${resCjs.stderr}`,
      );

      const repoNoLib = await makeFakeRepo(tmp, "no-lib", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resNoLib = await runGenerator(repoNoLib.dir, repoNoLib.sha, join(tmp, "no-lib-out.js"));
      assert(resNoLib.exitCode !== 0, "expected non-zero exit for missing lib/index.js");
      assert(
        resNoLib.stderr.includes("missing library entry"),
        `unexpected stderr for missing lib/index.js: ${resNoLib.stderr}`,
      );

      const repoNoParse = await makeFakeRepo(tmp, "no-parse-export", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": "export const stringify = () => '';\n",
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resNoParse = await runGenerator(repoNoParse.dir, repoNoParse.sha, join(tmp, "no-parse-out.js"));
      assert(resNoParse.exitCode !== 0, "expected non-zero exit for lib/index.js without parse export");
      assert(
        resNoParse.stderr.includes("Unsupported upstream library entry"),
        `unexpected stderr for missing parse export: ${resNoParse.stderr}`,
      );
    },
  },

  // 9. Unasserted single-argument parse and uncaught error state fail loudly.
  {
    label: "unasserted parse and uncaught parse error state fail loudly",
    async run() {
      const repoUnasserted = await makeFakeRepo(tmp, "unasserted-parse", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import * as JSON5 from "../lib/index.js";
          test("parse: unasserted", () => { JSON5.parse("{}"); });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resUnasserted = await runGenerator(repoUnasserted.dir, repoUnasserted.sha, join(tmp, "unasserted-out.js"));
      assert(resUnasserted.exitCode !== 0, "expected non-zero exit for unasserted JSON5.parse");
      assert(
        resUnasserted.stderr.includes("Unasserted single-argument JSON5.parse") &&
          resUnasserted.stderr.includes("parse.test.js"),
        `unexpected stderr for unasserted parse: ${resUnasserted.stderr}`,
      );

      const repoUncaughtErr = await makeFakeRepo(tmp, "uncaught-err-state", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import * as JSON5 from "../lib/index.js";
          test("parse: swallowed syntax error", () => {
            try { JSON5.parse("bad"); } catch {}
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resUncaughtErr = await runGenerator(repoUncaughtErr.dir, repoUncaughtErr.sha, join(tmp, "uncaught-err-out.js"));
      assert(resUncaughtErr.exitCode !== 0, "expected non-zero exit for swallowed JSON5.parse SyntaxError");
      assert(
        resUncaughtErr.stderr.includes("Uncaught tracked JSON5.parse error state") &&
          resUncaughtErr.stderr.includes("parse.test.js"),
        `unexpected stderr for swallowed SyntaxError: ${resUncaughtErr.stderr}`,
      );

      // The caught error must not be dropped, or paired with a later
      // assert.throws, when the same test goes on.
      const swallowedVariants = [
        {
          name: "then-assert-throws",
          body: `try { JSON5.parse("bad0"); } catch {}
              assert.throws(() => JSON5.parse("bad1"), SyntaxError);`,
        },
        {
          name: "then-parse-inside-assert-throws",
          body: `assert.throws(() => { try { JSON5.parse("bad0"); } catch {} JSON5.parse("bad1"); }, SyntaxError);`,
        },
        {
          name: "then-assert-throws-without-parse",
          body: `try { JSON5.parse("bad0"); } catch {}
              assert.throws(() => { throw new SyntaxError("other"); }, SyntaxError);`,
        },
      ];
      await runVariantsSettled(swallowedVariants, async (variant) => {
        const repo = await makeFakeRepo(tmp, `swallowed-${variant.name}`, {
          "package.json": JSON.stringify({ name: "json5", type: "module" }),
          "lib/index.js": VALID_LIB_INDEX,
          "test/parse.test.js": VALID_PARSE_TEST,
          "test/errors.test.js": `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            test("parse errors: ok", () => { assert.throws(() => JSON5.parse("bad"), SyntaxError); });
            test("parse errors: caught first", () => {
              ${variant.body}
            });
          `,
        });
        const out = join(tmp, `swallowed-${variant.name}-out.js`);
        const res = await runGenerator(repo.dir, repo.sha, out);
        assert(res.exitCode !== 0, `expected non-zero exit for swallowed error ${variant.name}`);
        assert(!existsSync(out), `should not write output for swallowed error ${variant.name}`);
        assert(
          res.stderr.includes("Uncaught tracked JSON5.parse error state") &&
            res.stderr.includes("parse errors: caught first") &&
            res.stderr.includes("errors.test.js"),
          `unexpected stderr for swallowed error ${variant.name}: ${res.stderr}`,
        );
      });
    },
  },

  // 10. Single-argument parse calls outside a test body (top-level, suite body, hooks, after last test) fail loudly.
  {
    label: "unattributable parse calls outside tests fail loudly",
    async run() {
      const variants: Array<{
        name: string;
        parseTest?: string;
        errorsTest?: string;
        expectSubstr: string[];
      }> = [
        {
          name: "top-level-unasserted",
          parseTest: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            JSON5.parse("{}");
            test("parse: ok", () => { assert.strictEqual(JSON5.parse("1"), 1); });
          `,
          expectSubstr: ["top level", "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "top-level-asserted",
          parseTest: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            assert.deepStrictEqual(JSON5.parse("{}"), {});
            test("parse: ok", () => { assert.strictEqual(JSON5.parse("1"), 1); });
          `,
          expectSubstr: ["top level", "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "top-level-swallowed",
          parseTest: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            try { JSON5.parse("{}"); } catch {}
            test("parse: ok", () => { assert.strictEqual(JSON5.parse("1"), 1); });
          `,
          expectSubstr: ["top level", "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "after-last-test-registration",
          parseTest: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            test("parse: ok", () => { assert.strictEqual(JSON5.parse("1"), 1); });
            assert.strictEqual(JSON5.parse("2"), 2);
          `,
          expectSubstr: ["top level", "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "errors-file-top-level-throws",
          errorsTest: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            assert.throws(() => JSON5.parse("bad0"));
            test("parse errors: ok", () => { assert.throws(() => JSON5.parse("bad"), SyntaxError); });
          `,
          expectSubstr: ["top level", "errors.test.js", "cannot be attributed to a test"],
        },
        {
          name: "errors-file-top-level-throws-with-validator",
          errorsTest: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            assert.throws(() => JSON5.parse("bad0"), (err) => { assert.ok(err instanceof SyntaxError); return true; });
            test("parse errors: ok", () => { assert.throws(() => JSON5.parse("bad"), SyntaxError); });
          `,
          expectSubstr: ["top level", "errors.test.js", "cannot be attributed to a test"],
        },
        {
          name: "root-before-hook-throws-with-validator",
          errorsTest: `
            import { test, before } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            before(() => { assert.throws(() => JSON5.parse("bad0"), (err) => { assert.ok(err instanceof SyntaxError); return true; }); });
            test("parse errors: ok", () => { assert.throws(() => JSON5.parse("bad"), SyntaxError); });
          `,
          expectSubstr: ["before hook", "errors.test.js", "cannot be attributed to a test"],
        },
        {
          name: "suite-body",
          parseTest: `
            import { describe, it } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            describe("parse: suite body", () => {
              assert.deepStrictEqual(JSON5.parse("{}"), {});
              it("leaf", () => { assert.strictEqual(JSON5.parse("1"), 1); });
            });
          `,
          expectSubstr: ['suite "parse: suite body"', "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "root-before-hook",
          parseTest: `
            import { test, before } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            before(() => { assert.deepStrictEqual(JSON5.parse("{}"), {}); });
            test("parse: ok", () => { assert.strictEqual(JSON5.parse("1"), 1); });
          `,
          expectSubstr: ["before hook", "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "root-after-hook",
          parseTest: `
            import { test, after } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            after(() => { assert.deepStrictEqual(JSON5.parse("{}"), {}); });
            test("parse: ok", () => { assert.strictEqual(JSON5.parse("1"), 1); });
          `,
          expectSubstr: ["after hook", "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "nested-before-hook",
          parseTest: `
            import { describe, it, before } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            describe("parse: group", () => {
              before(() => { JSON5.parse("{}"); });
              it("leaf", () => { assert.strictEqual(JSON5.parse("1"), 1); });
            });
          `,
          expectSubstr: ["before hook", "parse: group", "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "before-each-hook",
          parseTest: `
            import { test, beforeEach } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            beforeEach(() => { assert.deepStrictEqual(JSON5.parse("{}"), {}); });
            test("parse: target test", () => { assert.strictEqual(JSON5.parse("1"), 1); });
          `,
          expectSubstr: ["beforeEach hook", "parse: target test", "parse.test.js", "cannot be attributed to a test"],
        },
        {
          name: "after-each-hook",
          parseTest: `
            import { test, afterEach } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            afterEach(() => { assert.deepStrictEqual(JSON5.parse("{}"), {}); });
            test("parse: target test", () => { assert.strictEqual(JSON5.parse("1"), 1); });
          `,
          expectSubstr: ["afterEach hook", "parse: target test", "parse.test.js", "cannot be attributed to a test"],
        },
      ];

      await runVariantsSettled(variants, async (variant) => {
        const repo = await makeFakeRepo(tmp, `unattr-${variant.name}`, {
          "package.json": JSON.stringify({ name: "json5", type: "module" }),
          "lib/index.js": VALID_LIB_INDEX,
          "test/parse.test.js": variant.parseTest ?? VALID_PARSE_TEST,
          "test/errors.test.js": variant.errorsTest ?? VALID_ERRORS_TEST,
        });
        const out = join(tmp, `unattr-${variant.name}-out.js`);
        const res = await runGenerator(repo.dir, repo.sha, out);
        assert(res.exitCode !== 0, `expected non-zero exit for ${variant.name}`);
        assert(!existsSync(out), `should not write output for ${variant.name}`);
        for (const sub of variant.expectSubstr) {
          assert(
            res.stderr.includes(sub),
            `expected stderr for ${variant.name} to include ${JSON.stringify(sub)}, got: ${res.stderr}`,
          );
        }
      });
    },
  },

  // 11. Non-SyntaxError parse throws are refused inside assert.throws and propagate outside.
  {
    label: "non-SyntaxError parse throws fail loudly inside and outside assert.throws",
    async run() {
      const repoInThrows = await makeFakeRepo(tmp, "non-syntax-in-throws", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          test("parse errors: range error in throws", () => {
            assert.throws(() => JSON5.parse("range"), RangeError);
          });
          test("parse errors: valid syntax error", () => {
            assert.throws(() => JSON5.parse("bad"), SyntaxError);
          });
        `,
      });
      const resInThrows = await runGenerator(repoInThrows.dir, repoInThrows.sha, join(tmp, "non-syntax-in-throws-out.js"));
      assert(resInThrows.exitCode !== 0, "expected non-zero exit for RangeError inside assert.throws");
      assert(
        resInThrows.stderr.includes("Unsupported non-SyntaxError (RangeError)") &&
          resInThrows.stderr.includes("parse errors: range error in throws") &&
          resInThrows.stderr.includes("errors.test.js"),
        `unexpected stderr for RangeError inside assert.throws: ${resInThrows.stderr}`,
      );

      // The same refusal must survive a test that catches what assert.throws throws.
      const repoCaught = await makeFakeRepo(tmp, "non-syntax-in-throws-caught", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          test("parse errors: range error in throws caught by the test", () => {
            try {
              assert.throws(() => JSON5.parse("range"), RangeError);
            } catch {}
          });
          test("parse errors: valid syntax error", () => {
            assert.throws(() => JSON5.parse("bad"), SyntaxError);
          });
        `,
      });
      const outCaught = join(tmp, "non-syntax-in-throws-caught-out.js");
      const resCaught = await runGenerator(repoCaught.dir, repoCaught.sha, outCaught);
      assert(
        resCaught.exitCode !== 0,
        "expected non-zero exit for RangeError inside assert.throws when the test catches the refusal",
      );
      assert(!existsSync(outCaught), "no suite may be written when the test catches the refusal");
      assert(
        resCaught.stderr.includes("Unsupported non-SyntaxError (RangeError)") &&
          resCaught.stderr.includes("parse errors: range error in throws caught by the test") &&
          resCaught.stderr.includes("errors.test.js"),
        `unexpected stderr for a caught RangeError refusal: ${resCaught.stderr}`,
      );

      const repoOutside = await makeFakeRepo(tmp, "non-syntax-outside-throws", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import * as JSON5 from "../lib/index.js";
          test("parse: uncaught range error", () => {
            JSON5.parse("range");
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resOutside = await runGenerator(repoOutside.dir, repoOutside.sha, join(tmp, "non-syntax-outside-out.js"));
      assert(resOutside.exitCode !== 0, "expected non-zero exit for uncaught RangeError outside assert.throws");
      assert(
        resOutside.stderr.includes("JSON5: value out of range"),
        `unexpected stderr for uncaught RangeError outside assert.throws: ${resOutside.stderr}`,
      );
    },
  },

  // 12. Revision mismatch fails loudly.
  {
    label: "revision mismatch fails loudly",
    async run() {
      const repo = await makeFakeRepo(tmp, "rev-mismatch", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const res = await runGenerator(repo.dir, "0".repeat(40), join(tmp, "rev-out.js"));
      assert(res.exitCode !== 0, "expected non-zero exit for revision mismatch");
      assert(
        res.stderr.includes("Suite revision mismatch"),
        `unexpected stderr for revision mismatch: ${res.stderr}`,
      );
    },
  },

  // 13. Failing upstream assertion (and node:assert/strict strictness) aborts without writing output.
  {
    label: "failing upstream assertion and assert/strict enforcement fail loudly",
    async run() {
      const repoFail = await makeFakeRepo(tmp, "failing-assert", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          test("parse: wrong expectation", () => {
            assert.strictEqual(JSON5.parse("12345"), 99999);
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const outFail = join(tmp, "failing-assert-out.js");
      const resFail = await runGenerator(repoFail.dir, repoFail.sha, outFail);
      assert(resFail.exitCode !== 0, "expected non-zero exit for failing upstream assertion");
      assert(!existsSync(outFail), "should not write output file on failing upstream assertion");

      const repoStrict = await makeFakeRepo(tmp, "strict-assert-fail", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert/strict";
          import * as JSON5 from "../lib/index.js";
          test("parse: loose equal rejected under strict", () => {
            assert.equal(JSON5.parse("12345"), "12345");
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resStrict = await runGenerator(repoStrict.dir, repoStrict.sha, join(tmp, "strict-fail-out.js"));
      assert(resStrict.exitCode !== 0, "expected non-zero exit when node:assert/strict rejects loose equal");
    },
  },

  // 14. Successful JSON5.parse inside assert.throws fails loudly.
  {
    label: "successful parse inside assert.throws fails loudly",
    async run() {
      const repo = await makeFakeRepo(tmp, "parse-succeeds-in-throws", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          test("parse errors: parse succeeds before unrelated throw", () => {
            assert.throws(() => {
              JSON5.parse("{}");
              throw new SyntaxError("unrelated");
            }, SyntaxError);
          });
        `,
      });
      const res = await runGenerator(repo.dir, repo.sha, join(tmp, "parse-in-throws-out.js"));
      assert(res.exitCode !== 0, "expected non-zero exit when JSON5.parse succeeds inside assert.throws");
      assert(
        res.stderr.includes("Unexpected successful JSON5.parse inside assert.throws"),
        `unexpected stderr for parse succeeding inside assert.throws: ${res.stderr}`,
      );

      // The same refusal must survive a test that catches what assert.throws throws.
      const repoCaught = await makeFakeRepo(tmp, "parse-succeeds-in-throws-caught", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": VALID_PARSE_TEST,
        "test/errors.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          test("parse errors: parse succeeds in throws caught by the test", () => {
            try {
              assert.throws(() => {
                JSON5.parse("{}");
                throw new SyntaxError("unrelated");
              }, SyntaxError);
            } catch {}
          });
        `,
      });
      const outCaught = join(tmp, "parse-in-throws-caught-out.js");
      const resCaught = await runGenerator(repoCaught.dir, repoCaught.sha, outCaught);
      assert(
        resCaught.exitCode !== 0,
        "expected non-zero exit when JSON5.parse succeeds inside assert.throws and the test catches the refusal",
      );
      assert(!existsSync(outCaught), "no suite may be written when the test catches the refusal");
      assert(
        resCaught.stderr.includes("Unexpected successful JSON5.parse inside assert.throws") &&
          resCaught.stderr.includes("parse errors: parse succeeds in throws caught by the test"),
        `unexpected stderr for a caught successful-parse refusal: ${resCaught.stderr}`,
      );
    },
  },

  // 15. Duplicate generated case ids fail loudly.
  {
    label: "duplicate case names fail loudly",
    async run() {
      const repo = await makeFakeRepo(tmp, "duplicate-case-id", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          test("parse: same name", () => { assert.strictEqual(JSON5.parse("1"), 1); });
          test("parse: same name", () => { assert.strictEqual(JSON5.parse("2"), 2); });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const res = await runGenerator(repo.dir, repo.sha, join(tmp, "dup-out.js"));
      assert(res.exitCode !== 0, "expected non-zero exit for duplicate case id");
      assert(
        res.stderr.includes("Duplicate generated test case id") && res.stderr.includes("same name"),
        `unexpected stderr for duplicate case id: ${res.stderr}`,
      );
    },
  },

  // 16. Registered test that never runs fails loudly naming it.
  {
    label: "registered test that never runs fails loudly",
    async run() {
      const repo = await makeFakeRepo(tmp, "unrun-test", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          let savedContext;
          test("parse: first", (t) => {
            savedContext = t;
            assert.strictEqual(JSON5.parse("1"), 1);
          });
          test("parse: registers late on finished parent", () => {
            savedContext.test("orphaned subtest", () => {
              assert.strictEqual(JSON5.parse("2"), 2);
            });
            assert.strictEqual(JSON5.parse("3"), 3);
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const res = await runGenerator(repo.dir, repo.sha, join(tmp, "unrun-out.js"));
      assert(res.exitCode !== 0, "expected non-zero exit for registered test that never runs");
      assert(
        res.stderr.includes("Registered test(s) never ran") && res.stderr.includes("orphaned subtest"),
        `unexpected stderr for unrun test: ${res.stderr}`,
      );
    },
  },

  // 17. Unsupported imports from test/ fail loudly (other lib/ files, outside-test files, non-answered builtins).
  {
    label: "unsupported imports from test/ fail loudly",
    async run() {
      const repoLibParse = await makeFakeRepo(tmp, "import-lib-parse", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "lib/parse.js": "export function parse(text) { return JSON.parse(text); }\n",
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import { parse } from "../lib/parse.js";
          test("parse: bypass via lib/parse.js", () => {
            assert.strictEqual(parse("1"), 1);
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resLibParse = await runGenerator(repoLibParse.dir, repoLibParse.sha, join(tmp, "lib-parse-out.js"));
      assert(resLibParse.exitCode !== 0, "expected non-zero exit when importing ../lib/parse.js");
      assert(
        resLibParse.stderr.includes('Unsupported import "../lib/parse.js"') &&
          resLibParse.stderr.includes("parse.test.js") &&
          resLibParse.stderr.includes("parse.js"),
        `unexpected stderr for ../lib/parse.js import: ${resLibParse.stderr}`,
      );

      const repoOutside = await makeFakeRepo(tmp, "import-outside-test", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "dist/index.mjs": "export function parse(text) { return JSON.parse(text); }\n",
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import { parse } from "../dist/index.mjs";
          test("parse: bypass via dist", () => {
            assert.strictEqual(parse("1"), 1);
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resOutside = await runGenerator(repoOutside.dir, repoOutside.sha, join(tmp, "outside-out.js"));
      assert(resOutside.exitCode !== 0, "expected non-zero exit when importing ../dist/index.mjs");
      assert(
        resOutside.stderr.includes('Unsupported import "../dist/index.mjs"') &&
          resOutside.stderr.includes("parse.test.js") &&
          resOutside.stderr.includes("index.mjs"),
        `unexpected stderr for ../dist/index.mjs import: ${resOutside.stderr}`,
      );

      const repoNodeMod = await makeFakeRepo(tmp, "import-node-module", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "test/parse.test.js": `
          import { test } from "node:test";
          import { createRequire } from "node:module";
          test("parse: uses node:module", () => { void createRequire; });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const resNodeMod = await runGenerator(repoNodeMod.dir, repoNodeMod.sha, join(tmp, "node-mod-out.js"));
      assert(resNodeMod.exitCode !== 0, "expected non-zero exit when importing node:module");
      assert(
        resNodeMod.stderr.includes('Unsupported import "node:module"') &&
          resNodeMod.stderr.includes("parse.test.js"),
        `unexpected stderr for node:module import: ${resNodeMod.stderr}`,
      );

      // A test that imports a refused module itself and catches the refusal
      // must still end the run.
      const repoDynamic = await makeFakeRepo(tmp, "import-dynamic-caught", {
        "package.json": JSON.stringify({ name: "json5", type: "module" }),
        "lib/index.js": VALID_LIB_INDEX,
        "lib/parse.js": "export function parse(text) { return JSON.parse(text); }\n",
        "test/parse.test.js": `
          import { test } from "node:test";
          import assert from "node:assert";
          import * as JSON5 from "../lib/index.js";
          test("parse: dynamic import caught", async () => {
            try { await import("../lib/parse.js"); } catch {}
            assert.deepStrictEqual(JSON5.parse("{}"), {});
          });
        `,
        "test/errors.test.js": VALID_ERRORS_TEST,
      });
      const outDynamic = join(tmp, "import-dynamic-caught-out.js");
      const resDynamic = await runGenerator(repoDynamic.dir, repoDynamic.sha, outDynamic);
      assert(resDynamic.exitCode !== 0, "expected non-zero exit when a test catches a refused dynamic import");
      assert(!existsSync(outDynamic), "no suite may be written when a test catches a refused dynamic import");
      assert(
        resDynamic.stderr.includes('Unsupported import "../lib/parse.js"') &&
          resDynamic.stderr.includes("parse.test.js"),
        `unexpected stderr for a caught dynamic import: ${resDynamic.stderr}`,
      );
    },
  },

  // 18. Unsupported node:test forms and context properties fail with clear messages (never bare TypeError).
  {
    label: "unsupported node:test forms refuse clearly",
    async run() {
      const variants: Array<{ name: string; code: string; expectSubstr: string[] }> = [
        {
          name: "expect-failure",
          code: `
            import { test } from "node:test";
            test.expectFailure("parse: expected fail", () => {});
          `,
          expectSubstr: ['option "expectFailure"', "expected fail"],
        },
        {
          name: "option-plan",
          code: `
            import { test } from "node:test";
            test("parse: planned", { plan: 1 }, () => {});
          `,
          expectSubstr: ['option "plan"', "planned"],
        },
        {
          name: "option-signal",
          code: `
            import { test } from "node:test";
            test("parse: signaled", { signal: new AbortController().signal }, () => {});
          `,
          expectSubstr: ['option "signal"', "signaled"],
        },
        {
          name: "callback-done",
          code: `
            import { test } from "node:test";
            test("parse: done callback", (t, done) => { done(); });
          `,
          expectSubstr: ["done parameter", "done callback"],
        },
        {
          name: "hook-options",
          code: `
            import { test, before } from "node:test";
            before(() => {}, { signal: new AbortController().signal });
            test("parse: hook opt", () => {});
          `,
          expectSubstr: ["hook options", "before"],
        },
        {
          name: "mock-feature",
          code: `
            import { test, mock } from "node:test";
            test("parse: mock usage", () => { mock.fn(); });
          `,
          expectSubstr: ["mock.fn", "mock usage"],
        },
        {
          name: "context-plan",
          code: `
            import { test } from "node:test";
            test("parse: t.plan usage", (t) => { t.plan(1); });
          `,
          expectSubstr: ["t.plan", "t.plan usage"],
        },
        {
          name: "missing-callback",
          code: `
            import { test } from "node:test";
            test("parse: no callback");
          `,
          expectSubstr: ["Expected test callback", "no callback"],
        },
        {
          name: "context-signal",
          code: `
            import { test } from "node:test";
            test("parse: t.signal usage", (t) => { void t.signal; });
          `,
          expectSubstr: ["t.signal", "t.signal usage"],
        },
        {
          name: "context-snapshot",
          code: `
            import { test } from "node:test";
            test("parse: t.assert.snapshot usage", (t) => { t.assert.snapshot(1); });
          `,
          expectSubstr: ["t.assert.snapshot", "t.assert.snapshot usage"],
        },
        {
          name: "suite-context-property",
          code: `
            import { describe } from "node:test";
            describe("parse: suite ctx", (s) => { s.test("x", () => {}); });
          `,
          expectSubstr: ["SuiteContext property", '"test"', "parse: suite ctx"],
        },
        {
          name: "form-property",
          code: `
            import test from "node:test";
            test.describe("parse: default test.describe", () => {});
          `,
          expectSubstr: ['form property "test.describe"', "parse.test.js"],
        },
        // A test that catches the refusal itself and then goes on to a
        // recorded case must still end the run.
        {
          name: "context-plan-caught",
          code: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            test("parse: t.plan caught", (t) => {
              try { t.plan(1); } catch {}
              assert.deepStrictEqual(JSON5.parse("{}"), {});
            });
          `,
          expectSubstr: ["t.plan", "t.plan caught"],
        },
        {
          name: "mock-feature-caught",
          code: `
            import { test, mock } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            test("parse: mock caught", () => {
              try { mock.fn(); } catch {}
              assert.deepStrictEqual(JSON5.parse("{}"), {});
            });
          `,
          expectSubstr: ["mock.fn", "mock caught"],
        },
        {
          name: "subtest-option-caught",
          code: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            test("parse: subtest option caught", (t) => {
              try { t.test("planned subtest", { plan: 1 }, () => {}); } catch {}
              assert.deepStrictEqual(JSON5.parse("{}"), {});
            });
          `,
          expectSubstr: ['option "plan"', "planned subtest"],
        },
        {
          name: "subtest-done-caught",
          code: `
            import { test } from "node:test";
            import assert from "node:assert";
            import * as JSON5 from "../lib/index.js";
            test("parse: subtest done caught", (t) => {
              try { t.test("done subtest", (s, done) => { done(); }); } catch {}
              assert.deepStrictEqual(JSON5.parse("{}"), {});
            });
          `,
          expectSubstr: ["done parameter", "done subtest"],
        },
      ];

      await runVariantsSettled(variants, async (variant) => {
        const repo = await makeFakeRepo(tmp, `unsupported-${variant.name}`, {
          "package.json": JSON.stringify({ name: "json5", type: "module" }),
          "lib/index.js": VALID_LIB_INDEX,
          "test/parse.test.js": variant.code,
          "test/errors.test.js": VALID_ERRORS_TEST,
        });
        const out = join(tmp, `unsupported-${variant.name}-out.js`);
        const res = await runGenerator(repo.dir, repo.sha, out);
        assert(res.exitCode !== 0, `expected non-zero exit for ${variant.name}`);
        assert(!existsSync(out), `should not write output for ${variant.name}`);
        assert(!res.stderr.includes("TypeError"), `must not fail with bare TypeError for ${variant.name}: ${res.stderr}`);
        for (const sub of variant.expectSubstr) {
          assert(
            res.stderr.includes(sub),
            `expected stderr for ${variant.name} to include ${JSON.stringify(sub)}, got: ${res.stderr}`,
          );
        }
      });
    },
  },
];

let failed = false;
try {
  const started = performance.now();
  // Run independent check groups concurrently so the whole check stays fast,
  // and wait for every group to settle before removing the temp directory.
  const settled = await Promise.allSettled(
    checks.map(async (check) => {
      try {
        await check.run();
      } catch (error) {
        const message = error instanceof Error ? error.message : String(error);
        throw new Error(`[${check.label}] ${message}`);
      }
      return check.label;
    }),
  );
  const failures: string[] = [];
  for (const result of settled) {
    if (result.status === "fulfilled") {
      console.log(`ok: ${result.value}`);
    } else {
      const reason =
        result.reason instanceof Error
          ? result.reason.message
          : String(result.reason);
      failures.push(reason);
      console.error(`FAIL: ${reason}`);
    }
  }
  const elapsed = ((performance.now() - started) / 1000).toFixed(2);
  if (failures.length > 0) {
    failed = true;
    console.error(
      `${failures.length} of ${checks.length} regenerate-json5-tests checks failed in ${elapsed} s.`,
    );
  } else {
    console.log(
      `All ${checks.length} regenerate-json5-tests checks passed in ${elapsed} s.`,
    );
  }
} finally {
  rmSync(tmp, { recursive: true, force: true });
}
if (failed) {
  process.exit(1);
}
