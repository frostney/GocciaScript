#!/usr/bin/env node

// Maintainer-only adapter: normal compliance runs execute the committed
// generated JavaScript suite and do not require Node.js.
const realAssert = require("node:assert");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const Module = require("node:module");
const path = require("node:path");
const { fileURLToPath, pathToFileURL } = require("node:url");

const HARNESS_KEY = Symbol.for("goccia.regenerateJson5Tests.harness");
const DISALLOWED_NODE_BUILTINS = new Set([
  "child_process",
  "inspector",
  "inspector/promises",
  "module",
  "repl",
  "vm",
  "worker_threads",
]);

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
      `Node.js 22.15.0+ (on the 22.x line) or 23.5.0+ (with module.registerHooks) is required to load upstream ESM tests; running ${process.version}`,
    );
  }

  const { suiteDir, libEntryPath, testDir, parseTestPath, errorsTestPath } =
    validateUpstreamCheckout(rawSuiteDir, revision);

  const libIndexUrl = pathToFileURL(libEntryPath).href;
  const libDirUrlPrefix = `${pathToFileURL(path.join(suiteDir, "lib")).href}/`;
  const testDirUrlPrefix = `${pathToFileURL(testDir).href}/`;
  const realJSON5 = await import(libIndexUrl);
  if (typeof realJSON5.parse !== "function") {
    throw new Error(
      `Unsupported upstream library entry ${libEntryPath}: expected exported function "parse"`,
    );
  }

  const cases = [];
  const parseQueue = [];
  let fileRegisteredEntries = [];
  let activeScope = null;
  let currentTestName = null;
  let lastThrownSource = null;
  let insideThrowsDepth = 0;

  function formatLocation(url) {
    if (typeof url === "string" && url.startsWith("file:")) {
      try {
        return fileURLToPath(url.split(/[?#]/, 1)[0]);
      } catch {
        return url;
      }
    }
    return String(url);
  }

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
  assertHarness.strict = strictAssertHarness;
  strictAssertHarness.strict = strictAssertHarness;

  function createScope(fullName, filePath) {
    return {
      fullName,
      filePath,
      children: [],
      beforeHooks: [],
      afterHooks: [],
      beforeEachHooks: [],
      afterEachHooks: [],
    };
  }

  function createUnsupportedProxy(featureName, getLocation) {
    const target = function unsupportedNodeTestFeature() {};
    return new Proxy(target, {
      apply() {
        throw new Error(
          `Unsupported node:test form "${featureName}" in ${getLocation()}`,
        );
      },
      get(_, prop) {
        if (typeof prop === "symbol" || prop === "then") {
          return undefined;
        }
        throw new Error(
          `Unsupported node:test form "${featureName}.${String(prop)}" in ${getLocation()}`,
        );
      },
    });
  }

  function createContextAssert(fullName) {
    const unsupportedMethods = [
      "snapshot",
      "fileSnapshot",
      "called",
      "callCount",
      "lastCalledWith",
      "nthCalledWith",
    ];
    const ctxAssert = Object.assign({}, assertHarness);
    for (const method of unsupportedMethods) {
      ctxAssert[method] = () => {
        throw new Error(
          `Unsupported node:test TestContext method "t.assert.${method}" in "${fullName}"`,
        );
      };
    }
    return ctxAssert;
  }

  function createSuiteContext(name, fullName, filePath) {
    const suiteContext = {
      name,
      fullName,
      filePath,
      attempt: 0,
      passed: true,
      diagnostic() {},
      log() {},
    };
    Object.defineProperty(suiteContext, "signal", {
      enumerable: true,
      get() {
        throw new Error(
          `Unsupported node:test SuiteContext property "signal" in "${fullName}"`,
        );
      },
    });
    for (const method of [
      "test",
      "skip",
      "todo",
      "before",
      "after",
      "beforeEach",
      "afterEach",
      "plan",
      "waitFor",
      "runOnly",
    ]) {
      suiteContext[method] = () => {
        throw new Error(
          `Unsupported node:test SuiteContext method "${method}" in "${fullName}" (use module-level forms inside suites)`,
        );
      };
    }
    for (const prop of ["assert", "mock"]) {
      Object.defineProperty(suiteContext, prop, {
        enumerable: true,
        get() {
          throw new Error(
            `Unsupported node:test SuiteContext property "${prop}" in "${fullName}"`,
          );
        },
      });
    }
    return suiteContext;
  }

  function parseTestArgs(formName, isSuite, args, forcedOptions) {
    const [arg0, arg1, arg2] = args;
    let rawName;
    let rawOptions;
    let rawFn;

    if (typeof arg0 === "function") {
      rawFn = arg0;
    } else if (arg0 !== null && typeof arg0 === "object") {
      rawOptions = arg0;
      if (typeof arg1 === "function") {
        rawFn = arg1;
      } else if (arg1 !== undefined) {
        throw new Error(
          `Invalid callback argument in node:test form "${formName}"`,
        );
      }
    } else {
      rawName = arg0;
      if (typeof arg1 === "function") {
        rawFn = arg1;
      } else if (arg1 !== null && typeof arg1 === "object") {
        rawOptions = arg1;
        rawFn = arg2;
      } else if (arg1 === undefined) {
        rawFn = arg2;
      } else {
        throw new Error(
          `Invalid options argument in node:test form "${formName}" for "${String(rawName)}"`,
        );
      }
    }

    const options = { ...(rawOptions || {}), ...(forcedOptions || {}) };
    const resolvedFn = typeof options.fn === "function" ? options.fn : rawFn;
    const resolvedName =
      options.name !== undefined
        ? String(options.name)
        : rawName !== undefined
          ? String(rawName)
          : resolvedFn && resolvedFn.name
            ? resolvedFn.name
            : "<anonymous>";

    if (options.expectFailure) {
      throw new Error(
        `Unsupported node:test form "${formName}" (expectFailure) for "${resolvedName}"`,
      );
    }
    if (options.plan !== undefined) {
      throw new Error(
        `Unsupported node:test option "plan" in "${formName}" for "${resolvedName}"`,
      );
    }
    if (options.signal !== undefined) {
      throw new Error(
        `Unsupported node:test option "signal" in "${formName}" for "${resolvedName}"`,
      );
    }

    let omitKind = null;
    let omitMessage = "";
    if (options.skip) {
      omitKind = "skip";
      omitMessage = typeof options.skip === "string" ? options.skip : "";
    } else if (options.todo) {
      omitKind = "todo";
      omitMessage = typeof options.todo === "string" ? options.todo : "";
    }

    if (omitKind === null) {
      if (typeof resolvedFn !== "function") {
        throw new Error(
          `Expected test callback in "${formName}" for "${resolvedName}"`,
        );
      }
      if (resolvedFn.length >= 2) {
        throw new Error(
          `Unsupported callback-style node:test callback (done parameter) in "${formName}" for "${resolvedName}"`,
        );
      }
    }

    return {
      name: resolvedName,
      formName,
      isSuite,
      fn: resolvedFn,
      omitKind,
      omitMessage,
      only: Boolean(options.only),
      handled: false,
      parentPrefixHint: "",
    };
  }

  function registerEntry(targetScope, formName, isSuite, args, forcedOptions) {
    const entry = parseTestArgs(formName, isSuite, args, forcedOptions);
    if (targetScope === null) {
      throw new Error(
        `Registered test "${entry.name}" via "${formName}" outside test file execution`,
      );
    }
    entry.parentPrefixHint = targetScope.fullName;
    targetScope.children.push(entry);
    fileRegisteredEntries.push(entry);
    return Promise.resolve();
  }

  function registerHook(targetScope, hookKind, fn, options) {
    const owner =
      targetScope && targetScope.fullName
        ? `"${targetScope.fullName}"`
        : targetScope
          ? targetScope.filePath
          : "unknown scope";
    if (targetScope === null) {
      throw new Error(
        `Registered node:test hook "${hookKind}" outside test file execution`,
      );
    }
    if (typeof fn !== "function") {
      throw new Error(
        `Expected callback for node:test hook "${hookKind}" in ${owner}`,
      );
    }
    if (fn.length >= 2) {
      throw new Error(
        `Unsupported callback-style node:test hook "${hookKind}" (done parameter) in ${owner}`,
      );
    }
    if (options && options.signal !== undefined) {
      throw new Error(
        `Unsupported node:test hook option "signal" in "${hookKind}" for ${owner}`,
      );
    }
    targetScope[`${hookKind}Hooks`].push(fn);
  }

  async function runHook(hookFn, hookKind, context, ownerName, hookScope) {
    const previousScope = activeScope;
    activeScope = hookScope;
    const queueLengthBefore = parseQueue.length;
    const thrownBefore = lastThrownSource;
    try {
      await hookFn(context);
    } finally {
      activeScope = previousScope;
    }
    if (parseQueue.length !== queueLengthBefore) {
      throw new Error(
        `Unasserted single-argument JSON5.parse call(s) in ${hookKind} hook of "${ownerName}"`,
      );
    }
    if (lastThrownSource !== thrownBefore) {
      throw new Error(
        `Uncaught tracked JSON5.parse error state in ${hookKind} hook of "${ownerName}"`,
      );
    }
  }

  function makeTestFunction(formName, isSuite, forcedOptions) {
    return function nodeTestForm(...args) {
      return registerEntry(
        activeScope,
        formName,
        isSuite,
        args,
        forcedOptions,
      );
    };
  }

  const testFn = makeTestFunction("test", false, {});
  const itFn = makeTestFunction("it", false, {});
  const describeFn = makeTestFunction("describe", true, {});
  const suiteFn = makeTestFunction("suite", true, {});

  const beforeFn = (fn, options) =>
    registerHook(activeScope, "before", fn, options);
  const afterFn = (fn, options) =>
    registerHook(activeScope, "after", fn, options);
  const beforeEachFn = (fn, options) =>
    registerHook(activeScope, "beforeEach", fn, options);
  const afterEachFn = (fn, options) =>
    registerHook(activeScope, "afterEach", fn, options);

  const currentLocation = () =>
    currentTestName
      ? `"${currentTestName}"`
      : activeScope
        ? activeScope.filePath
        : "test module";
  const unsupportedMock = createUnsupportedProxy("mock", currentLocation);
  const unsupportedRun = createUnsupportedProxy("run", currentLocation);
  const unsupportedSnapshot = createUnsupportedProxy(
    "snapshot",
    currentLocation,
  );
  const unsupportedTestAssert = createUnsupportedProxy(
    "assert",
    currentLocation,
  );
  const unsupportedGetTestContext = createUnsupportedProxy(
    "getTestContext",
    currentLocation,
  );

  function attachVariants(fn, name, isSuite) {
    fn.skip = makeTestFunction(`${name}.skip`, isSuite, { skip: true });
    fn.todo = makeTestFunction(`${name}.todo`, isSuite, { todo: true });
    fn.only = makeTestFunction(`${name}.only`, isSuite, { only: true });
    fn.expectFailure = makeTestFunction(`${name}.expectFailure`, isSuite, {
      expectFailure: true,
    });
  }

  attachVariants(testFn, "test", false);
  attachVariants(itFn, "it", false);
  attachVariants(describeFn, "describe", true);
  attachVariants(suiteFn, "suite", true);

  for (const fn of [testFn, itFn]) {
    fn.test = testFn;
    fn.it = itFn;
    fn.describe = describeFn;
    fn.suite = suiteFn;
    fn.before = beforeFn;
    fn.after = afterFn;
    fn.beforeEach = beforeEachFn;
    fn.afterEach = afterEachFn;
    fn.mock = unsupportedMock;
    fn.run = unsupportedRun;
    fn.snapshot = unsupportedSnapshot;
    fn.assert = unsupportedTestAssert;
  }

  async function executeEntry(
    entry,
    parentPrefix,
    inheritedBeforeEach,
    inheritedAfterEach,
    filePath,
  ) {
    entry.handled = true;
    const fullName = parentPrefix
      ? `${parentPrefix}: ${entry.name}`
      : entry.name;
    const normalizedName = normalizeTestName(fullName);

    if (entry.omitKind !== null) {
      const detail = entry.omitMessage
        ? `${entry.omitKind}: ${entry.omitMessage}`
        : entry.omitKind;
      console.error(
        `Skipping ${entry.isSuite ? "suite" : "test"} "${fullName}" (${detail})`,
      );
      return;
    }

    if (entry.only) {
      console.error(
        `Note: running ${entry.isSuite ? "suite" : "test"} "${fullName}" with "only" option (all tests run without --test-only)`,
      );
    }

    const childScope = createScope(fullName, filePath);
    let runtimeOmit = null;
    let entryError = null;

    let context;
    if (entry.isSuite) {
      context = createSuiteContext(entry.name, fullName, filePath);
    } else {
      context = {
        name: entry.name,
        fullName,
        filePath,
        attempt: 0,
        workerId: 0,
        test(...args) {
          return registerEntry(childScope, "t.test", false, args, {});
        },
        skip(message) {
          runtimeOmit = {
            kind: "skip",
            message: message === undefined ? "" : String(message),
          };
        },
        todo(message) {
          runtimeOmit = {
            kind: "todo",
            message: message === undefined ? "" : String(message),
          };
        },
        runOnly() {},
        diagnostic() {},
        log() {},
        before(fn, options) {
          registerHook(childScope, "before", fn, options);
        },
        after(fn, options) {
          registerHook(childScope, "after", fn, options);
        },
        beforeEach(fn, options) {
          registerHook(childScope, "beforeEach", fn, options);
        },
        afterEach(fn, options) {
          registerHook(childScope, "afterEach", fn, options);
        },
        assert: createContextAssert(fullName),
        plan() {
          throw new Error(
            `Unsupported node:test TestContext method "t.plan" in "${fullName}"`,
          );
        },
        waitFor() {
          throw new Error(
            `Unsupported node:test TestContext method "t.waitFor" in "${fullName}"`,
          );
        },
        mock: createUnsupportedProxy("t.mock", () => JSON.stringify(fullName)),
      };
      Object.defineProperties(context, {
        signal: {
          enumerable: true,
          get() {
            throw new Error(
              `Unsupported node:test TestContext property "t.signal" in "${fullName}"`,
            );
          },
        },
        passed: {
          enumerable: true,
          get() {
            return entryError === null;
          },
        },
        error: {
          enumerable: true,
          get() {
            return entryError;
          },
        },
      });
    }

    const startIndex = cases.length;
    currentTestName = normalizedName;
    parseQueue.length = 0;
    lastThrownSource = null;

    let beforeEachRan = false;
    try {
      if (!entry.isSuite) {
        beforeEachRan = true;
        for (const hookFn of inheritedBeforeEach) {
          await runHook(hookFn, "beforeEach", context, fullName, childScope);
        }
      }

      if (runtimeOmit === null) {
        const previousScope = activeScope;
        activeScope = childScope;
        try {
          await entry.fn(context);
        } finally {
          activeScope = previousScope;
        }
      }

      if (runtimeOmit !== null) {
        cases.length = startIndex;
        parseQueue.length = 0;
        lastThrownSource = null;
        const detail = runtimeOmit.message
          ? `t.${runtimeOmit.kind}(): ${runtimeOmit.message}`
          : `t.${runtimeOmit.kind}()`;
        console.error(`Skipping test "${fullName}" (${detail})`);
        for (const child of childScope.children) {
          child.handled = true;
          console.error(
            `Skipping ${child.isSuite ? "suite" : "test"} "${fullName}: ${child.name}" (parent skipped via t.${runtimeOmit.kind}())`,
          );
        }
        return;
      }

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

      const childrenToRun = childScope.children.slice();
      if (childrenToRun.length > 0) {
        for (const hookFn of childScope.beforeHooks) {
          await runHook(hookFn, "before", context, fullName, childScope);
        }
        const nextBeforeEach = [
          ...inheritedBeforeEach,
          ...childScope.beforeEachHooks,
        ];
        const nextAfterEach = [
          ...childScope.afterEachHooks,
          ...inheritedAfterEach,
        ];
        for (const child of childrenToRun) {
          await executeEntry(
            child,
            fullName,
            nextBeforeEach,
            nextAfterEach,
            filePath,
          );
        }
      }
    } catch (error) {
      entryError = error;
      throw error;
    } finally {
      let afterError = null;
      if (beforeEachRan) {
        for (const hookFn of inheritedAfterEach) {
          try {
            await runHook(hookFn, "afterEach", context, fullName, childScope);
          } catch (error) {
            if (afterError === null) {
              afterError = error;
            }
          }
        }
      }
      for (const hookFn of childScope.afterHooks) {
        try {
          await runHook(hookFn, "after", context, fullName, childScope);
        } catch (error) {
          if (afterError === null) {
            afterError = error;
          }
        }
      }
      if (entryError === null && afterError !== null) {
        throw afterError;
      }
    }
  }

  async function runTestFile(filePath, expectedKind) {
    fileRegisteredEntries = [];
    const rootScope = createScope("", filePath);
    activeScope = rootScope;
    try {
      await import(pathToFileURL(filePath).href);
    } finally {
      activeScope = null;
    }
    if (rootScope.children.length === 0) {
      throw new Error(
        `Upstream test file registered no tests: ${filePath} (expected test(...) calls imported from "node:test")`,
      );
    }

    const startIndex = cases.length;
    const rootContext = createSuiteContext(filePath, filePath, filePath);
    const testsToRun = rootScope.children.slice();
    let runError = null;
    try {
      for (const hookFn of rootScope.beforeHooks) {
        await runHook(hookFn, "before", rootContext, filePath, rootScope);
      }
      for (const entry of testsToRun) {
        await executeEntry(
          entry,
          "",
          rootScope.beforeEachHooks,
          rootScope.afterEachHooks,
          filePath,
        );
      }
    } catch (error) {
      runError = error;
      throw error;
    } finally {
      let afterError = null;
      for (const hookFn of rootScope.afterHooks) {
        try {
          await runHook(hookFn, "after", rootContext, filePath, rootScope);
        } catch (error) {
          if (afterError === null) {
            afterError = error;
          }
        }
      }
      if (runError === null && afterError !== null) {
        throw afterError;
      }
    }

    const unrunEntries = fileRegisteredEntries.filter((entry) => !entry.handled);
    if (unrunEntries.length > 0) {
      const names = unrunEntries
        .map((entry) =>
          JSON.stringify(
            entry.parentPrefixHint
              ? `${entry.parentPrefixHint}: ${entry.name}`
              : entry.name,
          ),
        )
        .join(", ");
      throw new Error(`Registered test(s) never ran in ${filePath}: ${names}`);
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

  globalThis[HARNESS_KEY] = {
    test: testFn,
    it: itFn,
    describe: describeFn,
    suite: suiteFn,
    skip: testFn.skip,
    todo: testFn.todo,
    only: testFn.only,
    expectFailure: testFn.expectFailure,
    before: beforeFn,
    after: afterFn,
    beforeEach: beforeEachFn,
    afterEach: afterEachFn,
    mock: unsupportedMock,
    run: unsupportedRun,
    snapshot: unsupportedSnapshot,
    testAssert: unsupportedTestAssert,
    getTestContext: unsupportedGetTestContext,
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
        if (specifier === "node:assert" || specifier === "assert") {
          return { shortCircuit: true, url: "goccia-json5-virtual:assert" };
        }
        if (
          specifier === "node:assert/strict" ||
          specifier === "assert/strict"
        ) {
          return {
            shortCircuit: true,
            url: "goccia-json5-virtual:assert-strict",
          };
        }
        if (specifier.startsWith("node:") || Module.isBuiltin(specifier)) {
          const builtinName = specifier.startsWith("node:")
            ? specifier.slice("node:".length)
            : specifier;
          if (
            DISALLOWED_NODE_BUILTINS.has(builtinName) ||
            builtinName.startsWith("test/")
          ) {
            throw new Error(
              `Unsupported Node.js built-in import "${specifier}" in ${formatLocation(context.parentURL)}`,
            );
          }
          return nextResolve(specifier, context);
        }
        const resolved = nextResolve(specifier, context);
        const resolvedUrlBase = resolved.url.split(/[?#]/, 1)[0];
        if (resolvedUrlBase === libIndexUrl) {
          return { shortCircuit: true, url: "goccia-json5-virtual:lib" };
        }
        if (resolvedUrlBase.startsWith(libDirUrlPrefix)) {
          throw new Error(
            `Unsupported upstream library import "${specifier}" in ${formatLocation(context.parentURL)}: resolves to ${formatLocation(resolvedUrlBase)} (only lib/index.js is intercepted)`,
          );
        }
        if (
          resolvedUrlBase.startsWith(testDirUrlPrefix) &&
          !resolvedUrlBase.includes("/node_modules/")
        ) {
          return resolved;
        }
        throw new Error(
          `Unsupported import "${specifier}" in ${formatLocation(context.parentURL)}: resolves to ${formatLocation(resolvedUrlBase)} (only test/ helpers and lib/index.js are supported)`,
        );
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
            `export const suite = h.suite;\n` +
            `export const skip = h.skip;\n` +
            `export const todo = h.todo;\n` +
            `export const only = h.only;\n` +
            `export const expectFailure = h.expectFailure;\n` +
            `export const before = h.before;\n` +
            `export const after = h.after;\n` +
            `export const beforeEach = h.beforeEach;\n` +
            `export const afterEach = h.afterEach;\n` +
            `export const mock = h.mock;\n` +
            `export const run = h.run;\n` +
            `export const snapshot = h.snapshot;\n` +
            `export const assert = h.testAssert;\n` +
            `export const getTestContext = h.getTestContext;\n` +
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
            `export const throws = a.throws;\n` +
            `export const strict = a.strict;\n` +
            `export const match = a.match;\n` +
            `export const doesNotMatch = a.doesNotMatch;\n` +
            `export const doesNotThrow = a.doesNotThrow;\n` +
            `export const fail = a.fail;\n` +
            `export const ifError = a.ifError;\n` +
            `export const notEqual = a.notEqual;\n` +
            `export const notStrictEqual = a.notStrictEqual;\n` +
            `export const notDeepEqual = a.notDeepEqual;\n` +
            `export const notDeepStrictEqual = a.notDeepStrictEqual;\n` +
            `export const partialDeepStrictEqual = a.partialDeepStrictEqual;\n` +
            `export const rejects = a.rejects;\n` +
            `export const doesNotReject = a.doesNotReject;\n` +
            `export const AssertionError = a.AssertionError;\n`,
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
