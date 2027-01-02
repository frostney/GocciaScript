/*---
description: >
  A test, its beforeEach and afterEach hooks and its onTestFinished and onTestFailed callbacks are given
  the test's context, whose skip skips the running test (#3844)
features: [Goccia]
---*/

// what each case saw, asserted on by the tests after it: a check inside a skipped test would not be seen
const log = [];

describe("a hook's fixture", () => {
  let earlier;
  beforeEach(async (context) => {
    await null;
    context.fixture = `for ${context.task.name}`;
  });

  test("the test reads it", ({ fixture }) => {
    expect(fixture).toBe("for the test reads it");
  });
  test("another test has its own", (context) => {
    earlier = context;
    expect(context.fixture).toBe("for another test has its own");
  });
  test("a context is of one test", (context) => {
    expect(context === earlier).toBe(false);
    expect(earlier.fixture).toBe("for another test has its own");
    expect(earlier.task.result.state).toBe("pass");
  });
});

describe("what the context holds", () => {
  test("the global expect and the test's own callbacks", (context) => {
    expect(context.expect).toBe(expect);
    expect(Object.keys(context)).toEqual(["task", "skip", "onTestFailed", "onTestFinished"]);
  });
  test("the test and its suites", (context) => {
    const { task } = context;
    expect(task.type).toBe("test");
    expect(task.name).toBe("the test and its suites");
    expect(task.fullTestName).toBe("what the context holds > the test and its suites");
    expect(task.suite.name).toBe("what the context holds");
    expect(task.suite.suite).toBeUndefined();
    expect(task.result.state).toBe("run");
    expect(task.result.errors).toBeUndefined();
  });
  test("a callback that is no function is refused", (context) => {
    expect(() => context.onTestFinished(1)).toThrow(TypeError);
    expect(() => context.onTestFailed("f")).toThrow(TypeError);
  });
  test("it takes what a test makes of it", (context) => {
    context.onTestFinished(() => {
      log.push("a frozen context's callback");
    });
    Object.freeze(context);
  });
});

test("a test outside every suite has none", ({ task }) => {
  expect(task.suite).toBeUndefined();
  expect(task.fullTestName).toBe("a test outside every suite has none");
});

describe("skipping", () => {
  afterEach(({ task }) => {
    log.push(`${task.name}: ${task.result.state}`);
  });

  test("with a note", ({ skip }) => {
    skip("a note");
    log.push("not reached");
  });
  test("in a promise callback", ({ skip }) => Promise.resolve().then(() => skip()));
  test("a failure before it does not count", ({ skip }) => {
    expect.soft(1).toBe(2);
    skip(true);
  });
  test("a condition that is false", ({ skip }) => {
    skip(false);
    log.push("reached");
  });
  test("its timers run", ({ skip }) => {
    setTimeout(() => {
      log.push("timer");
    }, 1);
    skip();
  });
});

test("what ran", () => {
  expect(log).toEqual([
    "a frozen context's callback",
    "with a note: skip",
    "in a promise callback: skip",
    "a failure before it does not count: skip",
    "reached",
    "a condition that is false: pass",
    "timer",
    "its timers run: skip",
  ]);
});
