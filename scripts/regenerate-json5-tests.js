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
const SUPPORTED_TEST_OPTIONS = new Set(["skip", "todo", "only"]);
const RECORDED_ASSERT_METHODS = [
  "ok",
  "equal",
  "strictEqual",
  "deepStrictEqual",
  "deepEqual",
];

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
  if (Number.isNaN(value)) return { type: "number", value: "NaN" };
  if (value === Infinity) return { type: "number", value: "Infinity" };
  if (value === -Infinity) return { type: "number", value: "-Infinity" };
  if (Object.is(value, -0)) return { type: "number", value: "-0" };
  return { type: "number", value: String(value) };
}

function encodeValue(value) {
  if (value === null) return { type: "null" };
  if (typeof value === "boolean") return { type: "boolean", value };
  if (typeof value === "string") return { type: "string", value };
  if (typeof value === "number") return encodeNumber(value);
  if (Array.isArray(value)) {
    return { type: "array", items: value.map((item) => encodeValue(item)) };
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

function describeErrorName(error) {
  if (error !== null && typeof error === "object") {
    if (error.constructor && typeof error.constructor.name === "string" && error.constructor.name.length > 0) {
      return error.constructor.name;
    }
    if (typeof error.name === "string" && error.name.length > 0) {
      return error.name;
    }
  }
  return typeof error;
}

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
      `Node.js 22.15.0+ on the 22.x line or 23.5.0+ (both provide module.registerHooks) is required to load upstream ESM tests; running ${process.version}`,
    );
  }

  const { libEntryPath, testDir, parseTestPath, errorsTestPath } =
    validateUpstreamCheckout(rawSuiteDir, revision);

  const libIndexUrl = pathToFileURL(libEntryPath).href;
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
  let currentFilePath = null;
  let currentTest = null;
  let currentContext = null;
  let lastThrown = null;
  let insideThrowsDepth = 0;
  let fatalError = null;

  // Every refusal that code inside a test can reach goes through failFatal:
  // it is remembered, so a test that catches it cannot turn it into a
  // dropped call or a shorter suite.
  function failFatal(message) {
    const error = new Error(message);
    if (fatalError === null) fatalError = error;
    throw error;
  }

  function checkFatal() {
    if (fatalError !== null) throw fatalError;
  }

  // A one-argument parse that threw and was caught by the test itself leaves
  // lastThrown set; the next parse or assert.throws must not drop it.
  function refuseSwallowedParseError() {
    if (lastThrown !== null) {
      failFatal(
        `Uncaught tracked JSON5.parse error state in "${currentTest?.fullName ?? "<unknown>"}" (${currentFilePath ?? "unknown file"})`,
      );
    }
  }

  function formatUnattributableParseError() {
    if (currentContext !== null) {
      if (currentContext.kind === "top-level") {
        return `Single-argument JSON5.parse call at top level of ${currentContext.filePath} cannot be attributed to a test`;
      }
      if (currentContext.kind === "suite") {
        return `Single-argument JSON5.parse call in suite "${currentContext.name}" (${currentContext.filePath}) cannot be attributed to a test`;
      }
      if (currentContext.kind === "hook") {
        if (currentContext.testName) {
          return `Single-argument JSON5.parse call in ${currentContext.hookKind} hook for test "${currentContext.testName}" (${currentContext.filePath}) cannot be attributed to a test`;
        }
        if (currentContext.ownerName) {
          return `Single-argument JSON5.parse call in ${currentContext.hookKind} hook of "${currentContext.ownerName}" (${currentContext.filePath}) cannot be attributed to a test`;
        }
        return `Single-argument JSON5.parse call in ${currentContext.hookKind} hook of ${currentContext.filePath} cannot be attributed to a test`;
      }
    }
    return `Single-argument JSON5.parse call outside any test (${currentFilePath ?? "unknown file"}) cannot be attributed to a test`;
  }

  function recordValidCase() {
    if (insideThrowsDepth > 0 || parseQueue.length === 0) return;
    const record = parseQueue.shift();
    cases.push({
      id: currentTest.normalizedName,
      valid: true,
      source: record.source,
      expected: record.expected,
    });
  }

  const wrappedJSON5 = {
    parse(text, ...rest) {
      if (arguments.length > 1) {
        return realJSON5.parse(text, ...rest);
      }
      if (currentTest === null) failFatal(formatUnattributableParseError());
      refuseSwallowedParseError();
      const source = String(text);
      try {
        const value = realJSON5.parse(text);
        parseQueue.push({ source, expected: encodeValue(value) });
        return value;
      } catch (error) {
        lastThrown = { source, error };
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
    Object.assign(harness, baseAssert);
    for (const method of RECORDED_ASSERT_METHODS) {
      harness[method] = (...args) => {
        baseAssert[method](...args);
        recordValidCase();
      };
    }
    harness.throws = function throws(fn, errorMatcher, message) {
      refuseSwallowedParseError();
      const queueLengthBefore = parseQueue.length;
      let thrown = null;
      insideThrowsDepth += 1;
      try {
        const wrappedFn = () => {
          try {
            return fn();
          } finally {
            thrown = lastThrown;
            lastThrown = null;
          }
        };
        if (arguments.length === 1) baseAssert.throws(wrappedFn);
        else if (arguments.length === 2) baseAssert.throws(wrappedFn, errorMatcher);
        else baseAssert.throws(wrappedFn, errorMatcher, message);
      } finally {
        insideThrowsDepth -= 1;
      }
      if (parseQueue.length !== queueLengthBefore) {
        failFatal(
          `Unexpected successful JSON5.parse inside assert.throws in "${currentTest?.fullName ?? "<unknown>"}" (${currentFilePath ?? "unknown file"})`,
        );
      }
      if (thrown !== null) {
        if (!(thrown.error instanceof SyntaxError)) {
          failFatal(
            `Unsupported non-SyntaxError (${describeErrorName(thrown.error)}) thrown by JSON5.parse inside assert.throws in "${currentTest.fullName}" (${currentTest.filePath})`,
          );
        }
        cases.push({
          id: currentTest.normalizedName,
          valid: false,
          source: thrown.source,
        });
      }
    };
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

  function createContextProxy(impl, kind, prefix, getLocation) {
    return new Proxy(impl, {
      get(target, prop, receiver) {
        if (typeof prop === "symbol" || prop === "then" || prop in target) {
          return Reflect.get(target, prop, receiver);
        }
        failFatal(
          `Unsupported node:test ${kind} "${prefix}${String(prop)}" in ${getLocation()}`,
        );
      },
    });
  }

  function validateCallback(formName, ownerName, fn) {
    if (typeof fn !== "function") {
      failFatal(`Expected test callback in "${formName}" for ${ownerName}`);
    }
    if (fn.length >= 2) {
      failFatal(
        `Unsupported callback-style node:test callback (done parameter) in "${formName}" for ${ownerName}`,
      );
    }
  }

  function parseTestArgs(formName, isSuite, args, forcedOptions) {
    const [rawName, arg1, arg2] = args;
    let rawOptions;
    let rawFn;
    if (typeof arg1 === "function") {
      rawFn = arg1;
    } else if (arg1 !== null && typeof arg1 === "object") {
      rawOptions = arg1;
      rawFn = arg2;
    } else if (arg1 === undefined) {
      rawFn = arg2;
    } else {
      failFatal(
        `Invalid options argument in node:test form "${formName}" for "${String(rawName)}"`,
      );
    }

    const options = { ...(rawOptions || {}), ...(forcedOptions || {}) };
    const resolvedName = String(rawName);
    for (const key of Object.keys(options)) {
      if (!SUPPORTED_TEST_OPTIONS.has(key) && options[key] !== undefined) {
        failFatal(
          `Unsupported node:test option "${key}" in "${formName}" for "${resolvedName}"`,
        );
      }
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
      validateCallback(formName, `"${resolvedName}"`, rawFn);
    }

    return {
      name: resolvedName,
      isSuite,
      fn: rawFn,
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
      failFatal(
        `Registered test "${entry.name}" via "${formName}" outside test file execution`,
      );
    }
    entry.parentPrefixHint = targetScope.fullName;
    targetScope.children.push(entry);
    fileRegisteredEntries.push(entry);
    return Promise.resolve();
  }

  function registerHook(targetScope, hookKind, fn, options) {
    if (targetScope === null) {
      failFatal(
        `Registered node:test hook "${hookKind}" outside test file execution`,
      );
    }
    const owner = targetScope.fullName
      ? `"${targetScope.fullName}"`
      : targetScope.filePath;
    validateCallback(hookKind, owner, fn);
    if (options !== undefined) {
      failFatal(
        `Unsupported node:test hook options in "${hookKind}" for ${owner}`,
      );
    }
    targetScope[`${hookKind}Hooks`].push(fn);
  }

  async function runHook(hookFn, hookKind, context, hookScope, testName = null) {
    const previousScope = activeScope;
    const previousTest = currentTest;
    const previousContext = currentContext;
    activeScope = hookScope;
    currentTest = null;
    currentContext = {
      kind: "hook",
      hookKind,
      filePath: hookScope.filePath,
      ownerName: testName === null && hookScope.fullName ? hookScope.fullName : null,
      testName,
    };
    try {
      await hookFn(context);
    } finally {
      activeScope = previousScope;
      currentTest = previousTest;
      currentContext = previousContext;
    }
  }

  async function runCleanupHooks(hookList, hookKind, context, hookScope, testName, firstError) {
    let error = firstError;
    for (const hookFn of hookList) {
      try {
        await runHook(hookFn, hookKind, context, hookScope, testName);
      } catch (caught) {
        if (error === null) error = caught;
      }
    }
    return error;
  }

  const currentLocation = () =>
    currentTest !== null
      ? `"${currentTest.fullName}"`
      : activeScope
        ? activeScope.filePath
        : "test module";

  function makeTestForm(name, isSuite) {
    const make = (formName, forced) => (...args) =>
      registerEntry(activeScope, formName, isSuite, args, forced);
    const fn = make(name, {});
    fn.skip = make(`${name}.skip`, { skip: true });
    fn.todo = make(`${name}.todo`, { todo: true });
    fn.only = make(`${name}.only`, { only: true });
    fn.expectFailure = make(`${name}.expectFailure`, { expectFailure: true });
    return createContextProxy(fn, "form property", `${name}.`, currentLocation);
  }

  const testFn = makeTestForm("test", false);
  const itFn = makeTestForm("it", false);
  const describeFn = makeTestForm("describe", true);
  const suiteFn = makeTestForm("suite", true);

  const beforeFn = (fn, options) => registerHook(activeScope, "before", fn, options);
  const afterFn = (fn, options) => registerHook(activeScope, "after", fn, options);
  const beforeEachFn = (fn, options) => registerHook(activeScope, "beforeEach", fn, options);
  const afterEachFn = (fn, options) => registerHook(activeScope, "afterEach", fn, options);

  const unsupportedMock = createContextProxy({}, "form", "mock.", currentLocation);

  async function executeEntry(entry, parentPrefix, inheritedBeforeEach, inheritedAfterEach, filePath) {
    entry.handled = true;
    const fullName = parentPrefix ? `${parentPrefix}: ${entry.name}` : entry.name;
    const normalizedName = normalizeTestName(fullName);

    if (entry.omitKind !== null) {
      const detail = entry.omitMessage ? `${entry.omitKind}: ${entry.omitMessage}` : entry.omitKind;
      console.error(`Skipping ${entry.isSuite ? "suite" : "test"} "${fullName}" (${detail})`);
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
    const location = () => JSON.stringify(fullName);

    const context = entry.isSuite
      ? createContextProxy({}, "SuiteContext property", "", location)
      : createContextProxy(
          {
            test: (...args) => registerEntry(childScope, "t.test", false, args, {}),
            skip(message) {
              runtimeOmit = { kind: "skip", message: message === undefined ? "" : String(message) };
            },
            todo(message) {
              runtimeOmit = { kind: "todo", message: message === undefined ? "" : String(message) };
            },
            after: (fn, options) => registerHook(childScope, "after", fn, options),
            assert: createContextProxy(assertHarness, "TestContext property", "t.assert.", location),
          },
          "TestContext property",
          "t.",
          location,
        );

    const startIndex = cases.length;
    let beforeEachRan = false;
    try {
      if (!entry.isSuite) {
        beforeEachRan = true;
        for (const hookFn of inheritedBeforeEach) {
          await runHook(hookFn, "beforeEach", context, childScope, fullName);
        }
      }

      if (runtimeOmit === null) {
        const previousScope = activeScope;
        const previousTest = currentTest;
        const previousContext = currentContext;
        activeScope = childScope;
        if (entry.isSuite) {
          currentTest = null;
          currentContext = { kind: "suite", filePath, name: fullName };
        } else {
          currentTest = { filePath, fullName, normalizedName };
          currentContext = null;
        }
        try {
          await entry.fn(context);
        } finally {
          activeScope = previousScope;
          currentTest = previousTest;
          currentContext = previousContext;
        }
      }

      if (runtimeOmit !== null) {
        cases.length = startIndex;
        parseQueue.length = 0;
        lastThrown = null;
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
          `Unasserted single-argument JSON5.parse call(s) in "${fullName}" (${filePath}) (${parseQueue.length} remaining)`,
        );
      }
      if (lastThrown !== null) {
        throw new Error(
          `Uncaught tracked JSON5.parse error state in "${fullName}" (${filePath})`,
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
          await runHook(hookFn, "before", context, childScope);
        }
        const nextBeforeEach = [...inheritedBeforeEach, ...childScope.beforeEachHooks];
        const nextAfterEach = [...childScope.afterEachHooks, ...inheritedAfterEach];
        for (const child of childrenToRun) {
          await executeEntry(child, fullName, nextBeforeEach, nextAfterEach, filePath);
        }
      }
    } catch (error) {
      entryError = error;
      throw error;
    } finally {
      if (entryError !== null) {
        parseQueue.length = 0;
        lastThrown = null;
      }
      let afterError = null;
      if (beforeEachRan) {
        afterError = await runCleanupHooks(inheritedAfterEach, "afterEach", context, childScope, fullName, afterError);
      }
      afterError = await runCleanupHooks(childScope.afterHooks, "after", context, childScope, null, afterError);
      if (entryError === null && afterError !== null) {
        throw afterError;
      }
    }
  }

  async function runTestFile(filePath, expectedKind) {
    fileRegisteredEntries = [];
    currentFilePath = filePath;
    currentTest = null;
    currentContext = { kind: "top-level", filePath };
    const rootScope = createScope("", filePath);
    activeScope = rootScope;
    try {
      try {
        await import(pathToFileURL(filePath).href);
      } finally {
        activeScope = null;
        currentContext = null;
      }
      checkFatal();
      if (rootScope.children.length === 0) {
        throw new Error(
          `Upstream test file registered no tests: ${filePath} (expected test(...) calls imported from "node:test")`,
        );
      }

      const startIndex = cases.length;
      const rootContext = createContextProxy({}, "SuiteContext property", "", () => JSON.stringify(filePath));
      const testsToRun = rootScope.children.slice();
      let runError = null;
      try {
        for (const hookFn of rootScope.beforeHooks) {
          await runHook(hookFn, "before", rootContext, rootScope);
        }
        for (const entry of testsToRun) {
          await executeEntry(entry, "", rootScope.beforeEachHooks, rootScope.afterEachHooks, filePath);
        }
      } catch (error) {
        runError = error;
        throw error;
      } finally {
        const afterError = await runCleanupHooks(rootScope.afterHooks, "after", rootContext, rootScope, null, null);
        if (runError === null && afterError !== null) {
          throw afterError;
        }
      }

      checkFatal();

      const unrunEntries = fileRegisteredEntries.filter((entry) => !entry.handled);
      if (unrunEntries.length > 0) {
        const names = unrunEntries
          .map((entry) =>
            JSON.stringify(entry.parentPrefixHint ? `${entry.parentPrefixHint}: ${entry.name}` : entry.name),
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
    } catch (error) {
      // A refusal recorded by failFatal wins over whatever error it turned
      // into on the way out, such as assert.throws rejecting its type.
      throw fatalError ?? error;
    } finally {
      currentTest = null;
      currentContext = null;
      currentFilePath = null;
    }
  }

  globalThis[HARNESS_KEY] = {
    test: testFn,
    it: itFn,
    describe: describeFn,
    suite: suiteFn,
    before: beforeFn,
    after: afterFn,
    beforeEach: beforeEachFn,
    afterEach: afterEachFn,
    mock: unsupportedMock,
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
        if (specifier === "node:assert/strict" || specifier === "assert/strict") {
          return { shortCircuit: true, url: "goccia-json5-virtual:assert-strict" };
        }
        let resolvedDetail = "";
        if (!specifier.startsWith("node:") && !Module.isBuiltin(specifier)) {
          const resolved = nextResolve(specifier, context);
          const resolvedUrlBase = resolved.url.split(/[?#]/, 1)[0];
          if (resolvedUrlBase === libIndexUrl) {
            return { shortCircuit: true, url: "goccia-json5-virtual:lib" };
          }
          if (
            resolvedUrlBase.startsWith(testDirUrlPrefix) &&
            !resolvedUrlBase.includes("/node_modules/")
          ) {
            return resolved;
          }
          resolvedDetail = `: resolves to ${formatLocation(resolvedUrlBase)}`;
        }
        failFatal(
          `Unsupported import "${specifier}" in ${formatLocation(context.parentURL)}${resolvedDetail} (only node:test, node:assert, node:assert/strict, test/ helpers, and lib/index.js are supported)`,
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
            `export const { test, it, describe, suite, before, after, beforeEach, afterEach, mock } = h;\n` +
            `export default h.test;\n`,
        };
      }
      if (url === "goccia-json5-virtual:assert" || url === "goccia-json5-virtual:assert-strict") {
        const prop = url === "goccia-json5-virtual:assert-strict" ? "strictAssert" : "assert";
        return {
          shortCircuit: true,
          format: "module",
          source:
            `const a = globalThis[Symbol.for("goccia.regenerateJson5Tests.harness")].${prop};\n` +
            `export default a;\n` +
            `export const { ok, equal, strictEqual, deepStrictEqual, deepEqual, throws, strict } = a;\n`,
        };
      }
      if (url === "goccia-json5-virtual:lib") {
        return {
          shortCircuit: true,
          format: "module",
          source:
            `const j = globalThis[Symbol.for("goccia.regenerateJson5Tests.harness")].json5;\n` +
            `export const { parse, stringify } = j;\n` +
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
      throw new Error(`Duplicate generated test case id: ${JSON.stringify(testCase.id)}`);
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
