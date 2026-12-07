#!/usr/bin/env node

// Maintainer-only adapter: normal compliance runs execute the committed
// generated JavaScript suite and do not require Node.js.
const realAssert = require("node:assert");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const Module = require("node:module");
const path = require("node:path");
const { pathToFileURL } = require("node:url");

const HARNESS_KEY = Symbol.for("goccia.regenerateJson5Tests.harness");

if (process.argv.length !== 5) {
  console.error(
    "Usage: regenerate-json5-tests.js <json5-repo-dir> <revision> <output>",
  );
  process.exit(2);
}

const rawSuiteDir = path.resolve(process.argv[2]);
const revision = process.argv[3];
const outputPath = path.resolve(process.argv[4]);

function encodeNumber(value) {
  if (Number.isNaN(value)) {
    return { type: "number", value: "NaN" };
  }
  if (value === Infinity) {
    return { type: "number", value: "Infinity" };
  }
  if (value === -Infinity) {
    return { type: "number", value: "-Infinity" };
  }
  if (Object.is(value, -0)) {
    return { type: "number", value: "-0" };
  }
  return { type: "number", value: String(value) };
}

function encodeValue(value) {
  if (value === null) {
    return { type: "null" };
  }
  if (typeof value === "boolean") {
    return { type: "boolean", value };
  }
  if (typeof value === "string") {
    return { type: "string", value };
  }
  if (typeof value === "number") {
    return encodeNumber(value);
  }
  if (Array.isArray(value)) {
    return {
      type: "array",
      items: value.map((item) => encodeValue(item)),
    };
  }
  if (typeof value === "object") {
    return {
      type: "object",
      entries: Object.getOwnPropertyNames(value).map((key) => ({
        key,
        value: encodeValue(value[key]),
      })),
    };
  }
  throw new Error(`Unsupported expected value type: ${typeof value}`);
}

function normalizeTestName(name) {
  return String(name).replace(/^(?:parse|parse errors): /, "");
}

function validateUpstreamCheckout(dirPath, expectedRevision) {
  if (!fs.existsSync(dirPath) || !fs.statSync(dirPath).isDirectory()) {
    throw new Error(`Upstream checkout directory does not exist: ${dirPath}`);
  }

  const suiteDir = fs.realpathSync(dirPath);
  const checkoutRevision = execFileSync(
    "git",
    ["-C", suiteDir, "rev-parse", "HEAD"],
    { encoding: "utf8" },
  ).trim();

  if (checkoutRevision !== expectedRevision) {
    throw new Error(
      `Suite revision mismatch: expected ${expectedRevision}, got ${checkoutRevision}`,
    );
  }

  const packageJsonPath = path.join(suiteDir, "package.json");
  if (!fs.existsSync(packageJsonPath)) {
    throw new Error(
      `Unsupported upstream layout in ${suiteDir}: missing package.json (expected an ESM json5 checkout with "type": "module", lib/index.js, test/parse.test.js, and test/errors.test.js)`,
    );
  }

  let pkg;
  try {
    pkg = JSON.parse(fs.readFileSync(packageJsonPath, "utf8"));
  } catch (error) {
    throw new Error(
      `Unsupported upstream layout in ${suiteDir}: could not parse package.json: ${error.message}`,
    );
  }

  if (pkg?.type !== "module") {
    throw new Error(
      `Unsupported upstream layout in ${suiteDir}: expected package.json "type" to be "module", got ${JSON.stringify(pkg?.type ?? null)} (expected an ESM json5 checkout with lib/index.js, test/parse.test.js, and test/errors.test.js)`,
    );
  }

  const libEntryPath = path.join(suiteDir, "lib", "index.js");
  if (!fs.existsSync(libEntryPath)) {
    throw new Error(
      `Unsupported upstream layout in ${suiteDir}: missing library entry ${libEntryPath} (expected lib/index.js)`,
    );
  }

  const testDir = path.join(suiteDir, "test");
  if (!fs.existsSync(testDir) || !fs.statSync(testDir).isDirectory()) {
    throw new Error(
      `Unsupported upstream layout in ${suiteDir}: missing test directory ${testDir} (expected test/parse.test.js and test/errors.test.js)`,
    );
  }

  const parseTestPath = path.join(testDir, "parse.test.js");
  const errorsTestPath = path.join(testDir, "errors.test.js");
  for (const testFilePath of [parseTestPath, errorsTestPath]) {
    if (!fs.existsSync(testFilePath)) {
      throw new Error(
        `Missing expected upstream test file: ${testFilePath} (expected test/parse.test.js and test/errors.test.js)`,
      );
    }
  }

  return { suiteDir, libEntryPath, testDir, parseTestPath, errorsTestPath };
}

async function main() {
  if (typeof Module.registerHooks !== "function") {
    throw new Error(
      `Node.js >= 22.15.0 (with module.registerHooks) is required to load upstream ESM tests; running ${process.version}`,
    );
  }

  const { libEntryPath, testDir, parseTestPath, errorsTestPath } =
    validateUpstreamCheckout(rawSuiteDir, revision);

  const libIndexUrl = pathToFileURL(libEntryPath).href;
  const realJSON5 = await import(libIndexUrl);
  if (typeof realJSON5.parse !== "function") {
    throw new Error(
      `Unsupported upstream library entry ${libEntryPath}: expected exported function "parse"`,
    );
  }

  const cases = [];
  const parseQueue = [];
  let pendingTests = [];
  let currentTestName = null;
  let lastThrownSource = null;
  let insideThrowsDepth = 0;

  function recordValidCase() {
    if (insideThrowsDepth > 0 || parseQueue.length === 0) {
      return;
    }
    const record = parseQueue.shift();
    cases.push({
      id: currentTestName || `valid-${cases.length + 1}`,
      valid: true,
      source: record.source,
      expected: encodeValue(record.value),
    });
  }

  const wrappedJSON5 = {
    parse(text, ...rest) {
      if (arguments.length > 1) {
        return realJSON5.parse(text, ...rest);
      }
      const source = String(text);
      try {
        const value = realJSON5.parse(text);
        parseQueue.push({ source, value });
        return value;
      } catch (error) {
        if (error instanceof SyntaxError) {
          lastThrownSource = source;
        }
        throw error;
      }
    },
    stringify(...args) {
      return realJSON5.stringify(...args);
    },
  };

  function createAssertHarness(baseAssert) {
    function harness(...args) {
      baseAssert(...args);
      recordValidCase();
    }
    Object.assign(harness, baseAssert, {
      ok(...args) {
        baseAssert.ok(...args);
        recordValidCase();
      },
      equal(...args) {
        baseAssert.equal(...args);
        recordValidCase();
      },
      strictEqual(...args) {
        baseAssert.strictEqual(...args);
        recordValidCase();
      },
      deepStrictEqual(...args) {
        baseAssert.deepStrictEqual(...args);
        recordValidCase();
      },
      deepEqual(...args) {
        baseAssert.deepEqual(...args);
        recordValidCase();
      },
      throws(fn, errorMatcher, message) {
        const queueLengthBefore = parseQueue.length;
        let thrownSource = null;
        insideThrowsDepth += 1;
        try {
          const wrappedFn = () => {
            lastThrownSource = null;
            try {
              return fn();
            } finally {
              thrownSource = lastThrownSource;
              lastThrownSource = null;
            }
          };
          if (arguments.length === 1) {
            baseAssert.throws(wrappedFn);
          } else if (arguments.length === 2) {
            baseAssert.throws(wrappedFn, errorMatcher);
          } else {
            baseAssert.throws(wrappedFn, errorMatcher, message);
          }
        } finally {
          insideThrowsDepth -= 1;
        }
        if (parseQueue.length !== queueLengthBefore) {
          throw new Error(
            `Unexpected successful JSON5.parse inside assert.throws in "${currentTestName}"`,
          );
        }
        if (thrownSource !== null) {
          cases.push({
            id: currentTestName || `invalid-${cases.length + 1}`,
            valid: false,
            source: thrownSource,
          });
        }
      },
    });
    return harness;
  }

  const assertHarness = createAssertHarness(realAssert);
  const strictAssertHarness = createAssertHarness(realAssert.strict);

  function registerTest(targetList, name, optionsOrFn, maybeFn) {
    const fn = typeof optionsOrFn === "function" ? optionsOrFn : maybeFn;
    if (typeof fn !== "function") {
      throw new Error(`Expected test callback for "${name}"`);
    }
    targetList.push({ name: String(name), fn });
  }

  function testFn(name, optionsOrFn, maybeFn) {
    registerTest(pendingTests, name, optionsOrFn, maybeFn);
  }

  async function executeTest(entry, parentPrefix) {
    const fullName = parentPrefix
      ? `${parentPrefix}: ${entry.name}`
      : entry.name;
    const normalizedName = normalizeTestName(fullName);
    const subtests = [];
    const subtestContext = {
      name: fullName,
      test(subName, optionsOrFn, maybeFn) {
        registerTest(subtests, subName, optionsOrFn, maybeFn);
        return Promise.resolve();
      },
    };

    const startIndex = cases.length;
    currentTestName = normalizedName;
    parseQueue.length = 0;
    lastThrownSource = null;

    await entry.fn(subtestContext);

    if (parseQueue.length > 0) {
      throw new Error(
        `Unasserted single-argument JSON5.parse call(s) in "${fullName}" (${parseQueue.length} remaining)`,
      );
    }
    if (lastThrownSource !== null) {
      throw new Error(
        `Uncaught tracked JSON5.parse error state in "${fullName}"`,
      );
    }

    const addedCount = cases.length - startIndex;
    if (addedCount > 1) {
      for (let i = 0; i < addedCount; i += 1) {
        cases[startIndex + i].id = `${normalizedName} (${i + 1})`;
      }
    }

    for (const subtest of subtests) {
      await executeTest(subtest, fullName);
    }
  }

  async function runTestFile(filePath, expectedKind) {
    pendingTests = [];
    await import(pathToFileURL(filePath).href);
    if (pendingTests.length === 0) {
      throw new Error(
        `Upstream test file registered no tests: ${filePath} (expected test(...) calls imported from "node:test")`,
      );
    }
    const testsToRun = pendingTests;
    pendingTests = [];

    const startIndex = cases.length;
    for (const entry of testsToRun) {
      await executeTest(entry, "");
    }

    const addedCases = cases.slice(startIndex);
    const matchingCount = addedCases.filter((testCase) =>
      expectedKind === "valid" ? testCase.valid : !testCase.valid,
    ).length;
    if (matchingCount === 0) {
      throw new Error(
        `Upstream test file yielded no ${expectedKind} parse cases: ${filePath} (expected at least one single-argument JSON5.parse ${expectedKind === "valid" ? "value" : "SyntaxError"} assertion)`,
      );
    }
  }

  const testDirUrlPrefix = `${pathToFileURL(testDir).href}/`;
  globalThis[HARNESS_KEY] = {
    test: testFn,
    it: testFn,
    describe: testFn,
    assert: assertHarness,
    strictAssert: strictAssertHarness,
    json5: wrappedJSON5,
  };

  const hooks = Module.registerHooks({
    resolve(specifier, context, nextResolve) {
      if (context.parentURL && context.parentURL.startsWith(testDirUrlPrefix)) {
        if (specifier === "node:test") {
          return { shortCircuit: true, url: "goccia-json5-virtual:test" };
        }
        if (specifier === "node:assert") {
          return { shortCircuit: true, url: "goccia-json5-virtual:assert" };
        }
        if (specifier === "node:assert/strict") {
          return {
            shortCircuit: true,
            url: "goccia-json5-virtual:assert-strict",
          };
        }
        const resolved = nextResolve(specifier, context);
        if (resolved.url === libIndexUrl) {
          return { shortCircuit: true, url: "goccia-json5-virtual:lib" };
        }
        return resolved;
      }
      return nextResolve(specifier, context);
    },
    load(url, context, nextLoad) {
      if (url === "goccia-json5-virtual:test") {
        return {
          shortCircuit: true,
          format: "module",
          source:
            `const h = globalThis[Symbol.for("goccia.regenerateJson5Tests.harness")];\n` +
            `export const test = h.test;\n` +
            `export const it = h.it;\n` +
            `export const describe = h.describe;\n` +
            `export default h.test;\n`,
        };
      }
      if (
        url === "goccia-json5-virtual:assert" ||
        url === "goccia-json5-virtual:assert-strict"
      ) {
        const prop =
          url === "goccia-json5-virtual:assert-strict"
            ? "strictAssert"
            : "assert";
        return {
          shortCircuit: true,
          format: "module",
          source:
            `const a = globalThis[Symbol.for("goccia.regenerateJson5Tests.harness")].${prop};\n` +
            `export default a;\n` +
            `export const ok = a.ok;\n` +
            `export const equal = a.equal;\n` +
            `export const strictEqual = a.strictEqual;\n` +
            `export const deepStrictEqual = a.deepStrictEqual;\n` +
            `export const deepEqual = a.deepEqual;\n` +
            `export const throws = a.throws;\n`,
        };
      }
      if (url === "goccia-json5-virtual:lib") {
        return {
          shortCircuit: true,
          format: "module",
          source:
            `const j = globalThis[Symbol.for("goccia.regenerateJson5Tests.harness")].json5;\n` +
            `export const parse = j.parse;\n` +
            `export const stringify = j.stringify;\n` +
            `export default j;\n`,
        };
      }
      return nextLoad(url, context);
    },
  });

  try {
    await runTestFile(parseTestPath, "valid");
    await runTestFile(errorsTestPath, "invalid");
  } finally {
    hooks.deregister();
    delete globalThis[HARNESS_KEY];
  }

  if (cases.length === 0) {
    throw new Error("Upstream tests yielded no parser cases");
  }

  const seenIds = new Set();
  for (const testCase of cases) {
    if (seenIds.has(testCase.id)) {
      throw new Error(
        `Duplicate generated test case id: ${JSON.stringify(testCase.id)}`,
      );
    }
    seenIds.add(testCase.id);
  }

  const serializedCases = JSON.stringify(cases)
    .replaceAll("\u2028", "\\u2028")
    .replaceAll("\u2029", "\\u2029");
  const generatedSuite = `// Generated by scripts/regenerate-json5-tests.js.
// Upstream json5/json5 revision: ${revision}
import * as JSON5 from "goccia:json5";

const cases = ${serializedCases};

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
  fs.mkdirSync(path.dirname(outputPath), { recursive: true });
  fs.writeFileSync(outputPath, generatedSuite, "utf8");
  process.stdout.write(`${outputPath}\n`);
}

main().catch((error) => {
  console.error(error instanceof Error ? error.message : String(error));
  process.exit(1);
});
