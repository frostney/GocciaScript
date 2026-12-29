// Differential suite F — hook and describe accounting. Vitest is the oracle:
// a failed beforeAll skips the suite's tests rather than failing them, a failed
// afterAll leaves the already-passed tests alone, and a failed
// beforeEach/afterEach fails the test it wraps. Counts alone cannot tell a
// skipped test from a test whose body ran and passed, so every case records
// what actually executed in a module-level marker array and a following suite
// asserts on it.
//
// EXCLUDED — a describe body that throws. Vitest aborts collection for the
// whole file (it reports "no tests"), while goccia registers and runs the
// sibling describes. The queued describe-body collection-abort layer is what
// makes that case comparable; it cannot be written to pass under both current
// behaviours, so it stays out of this differential suite until that layer lands.
//
// A file-level (top-level) beforeAll cascade cannot live here either: it would
// skip every test in the file. It is differential suite G.

const beforeAllOrder = [];
const nestedOrder = [];
const asyncOrder = [];
const afterAllOrder = [];
const beforeEachOrder = [];
const afterEachOrder = [];
const passingOrder = [];
const teardownOrder = [];
const throwingOrder = [];
const lateOrder = [];
const afterFailedBeforeAll = [];
const afterFailedBeforeEach = [];
const afterFailedAfterEach = [];
const cleanupOrder = [];
const failedCleanupOrder = [];
const lostCleanupOrder = [];
const awaitedOrder = [];

describe("failing beforeAll", () => {
  beforeAll(() => {
    beforeAllOrder.push("hook");
    throw new Error("beforeAll boom");
  });

  test("first test under a failed beforeAll", () => {
    beforeAllOrder.push("first-body");
  });

  test("second test under a failed beforeAll", () => {
    beforeAllOrder.push("second-body");
  });
});

describe("failing beforeAll observation", () => {
  test("the failed beforeAll ran and neither test body did", () => {
    expect(beforeAllOrder).toEqual(["hook"]);
  });
});

describe("failing beforeAll with a nested suite", () => {
  beforeAll(() => {
    nestedOrder.push("hook");
    throw new Error("nested beforeAll boom");
  });

  describe("nested child suite", () => {
    test("nested test under the outer failed beforeAll", () => {
      nestedOrder.push("nested-body");
    });
  });

  test("direct test under the outer failed beforeAll", () => {
    nestedOrder.push("direct-body");
  });
});

describe("nested cascade observation", () => {
  test("the cascade reaches nested suites, not just direct children", () => {
    expect(nestedOrder).toEqual(["hook"]);
  });
});

describe("failing async beforeAll", () => {
  beforeAll(async () => {
    asyncOrder.push("hook");
    throw new Error("async beforeAll boom");
  });

  test("test under a rejected async beforeAll", () => {
    asyncOrder.push("body");
  });
});

describe("async cascade observation", () => {
  test("a rejected async beforeAll cascades like a thrown one", () => {
    expect(asyncOrder).toEqual(["hook"]);
  });
});

describe("failing afterAll", () => {
  afterAll(() => {
    afterAllOrder.push("hook");
    throw new Error("afterAll boom");
  });

  test("test that completes before its afterAll fails", () => {
    afterAllOrder.push("body");
    expect(afterAllOrder).toEqual(["body"]);
  });
});

describe("failing afterAll observation", () => {
  test("the body passed and the afterAll failure came after it", () => {
    expect(afterAllOrder).toEqual(["body", "hook"]);
  });
});

describe("failing beforeEach", () => {
  beforeEach(() => {
    beforeEachOrder.push("hook");
    throw new Error("beforeEach boom");
  });

  test("first test under a failed beforeEach", () => {
    beforeEachOrder.push("first-body");
  });

  test("second test under a failed beforeEach", () => {
    beforeEachOrder.push("second-body");
  });
});

describe("failing beforeEach observation", () => {
  test("the hook ran once per test and no test body ran", () => {
    expect(beforeEachOrder).toEqual(["hook", "hook"]);
  });
});

describe("failing afterEach", () => {
  afterEach(() => {
    afterEachOrder.push("hook");
    throw new Error("afterEach boom");
  });

  test("test whose body runs before its afterEach fails", () => {
    afterEachOrder.push("body");
  });
});

describe("failing afterEach observation", () => {
  test("a failed afterEach fails a test whose body already ran", () => {
    expect(afterEachOrder).toEqual(["body", "hook"]);
  });
});

describe("passing hooks", () => {
  beforeAll(() => {
    passingOrder.push("beforeAll");
  });
  beforeEach(() => {
    passingOrder.push("beforeEach");
  });
  afterEach(() => {
    passingOrder.push("afterEach");
  });
  afterAll(() => {
    passingOrder.push("afterAll");
  });

  test("first test with passing hooks", () => {
    passingOrder.push("first-body");
  });

  test("second test with passing hooks", () => {
    passingOrder.push("second-body");
  });
});

describe("passing hook order observation", () => {
  test("hooks wrap each test in the documented order", () => {
    expect(passingOrder).toEqual([
      "beforeAll",
      "beforeEach",
      "first-body",
      "afterEach",
      "beforeEach",
      "second-body",
      "afterEach",
      "afterAll",
    ]);
  });
});

describe("teardown order", () => {
  afterAll(() => {
    teardownOrder.push("afterAll 1");
  });
  afterAll(async () => {
    await null;
    teardownOrder.push("afterAll 2");
  });
  afterEach(() => {
    teardownOrder.push("afterEach 1");
  });
  afterEach(() => {
    teardownOrder.push("afterEach 2");
  });

  describe("nested teardown order", () => {
    afterAll(() => {
      teardownOrder.push("nested afterAll 1");
    });
    afterAll(() => {
      teardownOrder.push("nested afterAll 2");
    });

    test("test with several onTestFinished callbacks", () => {
      onTestFinished(() => {
        teardownOrder.push("finished 1");
      });
      onTestFinished(async () => {
        await null;
        teardownOrder.push("finished 2");
      });
    });
  });
});

describe("teardown order observation", () => {
  test("teardown runs last to first", () => {
    expect(teardownOrder).toEqual([
      "afterEach 2",
      "afterEach 1",
      "finished 2",
      "finished 1",
      "nested afterAll 2",
      "nested afterAll 1",
      "afterAll 2",
      "afterAll 1",
    ]);
  });
});

describe("throwing teardown", () => {
  afterAll(() => {
    throwingOrder.push("afterAll 1");
  });
  afterAll(() => {
    throwingOrder.push("afterAll 2");
    throw new Error("second afterAll boom");
  });
  afterAll(() => {
    throwingOrder.push("afterAll 3");
  });

  test("test whose second onTestFinished callback throws", () => {
    onTestFinished(() => {
      throwingOrder.push("finished 1");
    });
    onTestFinished(() => {
      throwingOrder.push("finished 2");
      throw new Error("second onTestFinished boom");
    });
    onTestFinished(() => {
      throwingOrder.push("finished 3");
    });
  });
});

describe("throwing teardown observation", () => {
  test("every onTestFinished callback runs, and a thrown afterAll ends its suite's", () => {
    expect(throwingOrder).toEqual([
      "finished 3",
      "finished 2",
      "finished 1",
      "afterAll 3",
      "afterAll 2",
    ]);
  });
});

describe("teardown of a suite whose beforeAll fails", () => {
  beforeAll(() => {
    afterFailedBeforeAll.push("beforeAll 1");
    return () => {
      afterFailedBeforeAll.push("beforeAll 1 cleanup");
    };
  });
  beforeAll(async () => {
    afterFailedBeforeAll.push("beforeAll 2");
    await null;
    throw new Error("second beforeAll boom");
  });
  beforeAll(() => {
    afterFailedBeforeAll.push("beforeAll 3");
  });
  afterAll(() => {
    afterFailedBeforeAll.push("afterAll 1");
  });
  afterAll(() => {
    afterFailedBeforeAll.push("afterAll 2");
  });

  describe("nested suite under the failed beforeAll", () => {
    beforeAll(() => {
      afterFailedBeforeAll.push("nested beforeAll");
    });
    afterAll(() => {
      afterFailedBeforeAll.push("nested afterAll");
    });

    test("nested test that is skipped", () => {
      afterFailedBeforeAll.push("nested-body");
    });
  });
});

describe("failed beforeAll teardown observation", () => {
  test("only the suite's own afterAll hooks run", () => {
    expect(afterFailedBeforeAll).toEqual([
      "beforeAll 1",
      "beforeAll 2",
      "afterAll 2",
      "afterAll 1",
    ]);
  });
});

describe("hooks after a beforeEach that fails", () => {
  beforeEach(() => {
    afterFailedBeforeEach.push("beforeEach 1");
    return () => {
      afterFailedBeforeEach.push("beforeEach 1 cleanup");
    };
  });
  beforeEach(() => {
    afterFailedBeforeEach.push("beforeEach 2");
    onTestFinished(() => {
      afterFailedBeforeEach.push("finished");
    });
    throw new Error("second beforeEach boom");
  });
  beforeEach(() => {
    afterFailedBeforeEach.push("beforeEach 3");
  });
  afterEach(() => {
    afterFailedBeforeEach.push("afterEach");
  });

  describe("nested suite under the failed beforeEach", () => {
    beforeEach(() => {
      afterFailedBeforeEach.push("nested beforeEach");
    });
    afterEach(() => {
      afterFailedBeforeEach.push("nested afterEach");
    });

    test("test under a failed outer beforeEach", () => {
      afterFailedBeforeEach.push("body");
    });
  });
});

describe("failed beforeEach observation", () => {
  test("no later beforeEach runs, and every afterEach does", () => {
    expect(afterFailedBeforeEach).toEqual([
      "beforeEach 1",
      "beforeEach 2",
      "nested afterEach",
      "afterEach",
      "finished",
    ]);
  });
});

describe("hooks after an afterEach that fails", () => {
  beforeEach(() => () => {
    afterFailedAfterEach.push("cleanup");
  });
  afterEach(() => {
    afterFailedAfterEach.push("outer afterEach");
  });

  describe("nested suite with the failing afterEach", () => {
    afterEach(() => {
      afterFailedAfterEach.push("afterEach 1");
    });
    afterEach(async () => {
      afterFailedAfterEach.push("afterEach 2");
      await null;
      throw new Error("second afterEach boom");
    });

    test("test whose second afterEach fails", () => {
      onTestFinished(() => {
        afterFailedAfterEach.push("finished");
      });
      afterFailedAfterEach.push("body");
    });
  });
});

describe("failed afterEach observation", () => {
  test("no other afterEach or cleanup runs, and onTestFinished does", () => {
    expect(afterFailedAfterEach).toEqual(["body", "afterEach 2", "finished"]);
  });
});

describe("cleanups that before hooks return", () => {
  beforeAll(() => () => {
    cleanupOrder.push("beforeAll 1 cleanup");
  });
  beforeAll(async () => async () => {
    await null;
    cleanupOrder.push("beforeAll 2 cleanup");
  });
  beforeEach(() => () => {
    cleanupOrder.push("beforeEach 1 cleanup");
  });
  beforeEach(async () => async () => {
    await null;
    cleanupOrder.push("beforeEach 2 cleanup");
  });
  beforeEach(() => "not a function");
  afterEach(() => {
    cleanupOrder.push("afterEach");
    return () => {
      cleanupOrder.push("afterEach return value");
    };
  });
  afterAll(() => {
    cleanupOrder.push("afterAll");
  });

  test("test with cleanups that throws", () => {
    onTestFinished(() => {
      cleanupOrder.push("finished");
    });
    cleanupOrder.push("body");
    throw new Error("body boom");
  });
});

describe("cleanup order observation", () => {
  test("cleanups run last to first after the after hooks", () => {
    expect(cleanupOrder).toEqual([
      "body",
      "afterEach",
      "beforeEach 2 cleanup",
      "beforeEach 1 cleanup",
      "finished",
      "afterAll",
      "beforeAll 2 cleanup",
      "beforeAll 1 cleanup",
    ]);
  });
});

describe("cleanups that fail", () => {
  beforeAll(() => () => {
    failedCleanupOrder.push("beforeAll 1 cleanup");
  });
  beforeAll(() => () => {
    failedCleanupOrder.push("beforeAll 2 cleanup");
    throw new Error("beforeAll cleanup boom");
  });
  beforeEach(() => () => {
    failedCleanupOrder.push("beforeEach 1 cleanup");
  });
  beforeEach(() => async () => {
    failedCleanupOrder.push("beforeEach 2 cleanup");
    await null;
    throw new Error("beforeEach cleanup boom");
  });

  test("test that its second cleanup fails", () => {
    onTestFinished(() => {
      failedCleanupOrder.push("finished");
    });
  });
});

describe("failed cleanup observation", () => {
  test("a cleanup that throws ends the cleanups, not onTestFinished", () => {
    expect(failedCleanupOrder).toEqual([
      "beforeEach 2 cleanup",
      "finished",
      "beforeAll 2 cleanup",
    ]);
  });
});

describe("cleanups after an afterAll that fails", () => {
  beforeAll(() => () => {
    lostCleanupOrder.push("cleanup");
  });
  afterAll(() => {
    lostCleanupOrder.push("afterAll");
    throw new Error("afterAll before cleanups boom");
  });

  test("test that passes before its afterAll fails", () => {
    lostCleanupOrder.push("body");
  });
});

describe("afterAll before cleanups observation", () => {
  test("an afterAll that throws ends the cleanups too", () => {
    expect(lostCleanupOrder).toEqual(["body", "afterAll"]);
  });
});

describe("teardown of a failed suite that awaits its set-up", () => {
  let ready;
  let half;
  beforeAll(() => {
    ready = new Promise((resolve) => {
      setTimeout(resolve, 5);
    });
  });
  beforeAll(async () => {
    half = new Promise((resolve) => {
      setTimeout(resolve, 5);
    });
    throw new Error("set-up boom");
  });
  afterAll(async () => {
    await half;
    awaitedOrder.push("afterAll had the failed hook's timer");
  });
  afterAll(async () => {
    await ready;
    awaitedOrder.push("afterAll had the earlier hook's timer");
  });

  test("test under a set-up that fails", () => {
    awaitedOrder.push("body");
  });
});

describe("teardown of a failed test that awaits its set-up", () => {
  let ready;
  beforeEach(() => {
    ready = new Promise((resolve) => {
      setTimeout(resolve, 5);
    });
    onTestFinished(async () => {
      await ready;
      awaitedOrder.push("finished");
    });
  });
  beforeEach(() => {
    throw new Error("each set-up boom");
  });
  afterEach(async () => {
    await ready;
    awaitedOrder.push("afterEach");
    ready = new Promise((resolve) => {
      setTimeout(resolve, 5);
    });
    throw new Error("each teardown boom");
  });

  test("test whose set-up fails", () => {
    awaitedOrder.push("body");
  });
});

const pause = (ms) => new Promise((resolve) => {
  setTimeout(resolve, ms);
});

describe("work of an outer set-up that takes several steps", () => {
  let timers;
  let jobs;
  beforeAll(() => {
    timers = (async () => {
      await pause(5);
      await pause(50);
      return "timers";
    })();
    jobs = (async () => {
      for (const step of Array(40).fill(null)) await step;
      return "jobs";
    })();
  });
  beforeAll(() => () => {
    awaitedOrder.push("outer cleanup");
  });
  afterAll(async () => {
    awaitedOrder.push(`outer afterAll had the ${await timers}`);
  });
  afterAll(async () => {
    awaitedOrder.push(`outer afterAll had the ${await jobs}`);
  });

  describe("a set-up that throws after a job", () => {
    beforeAll(async () => {
      await null;
      throw new Error("after a job boom");
    });

    test("test under a set-up that throws after a job", () => {
      awaitedOrder.push("body");
    });
  });

  describe("a set-up that throws after a timer", () => {
    beforeAll(async () => {
      await pause(10);
      throw new Error("after a timer boom");
    });

    test("test under a set-up that throws after a timer", () => {
      awaitedOrder.push("body");
    });
  });
});

describe("beforeEach that throws an object with a then", () => {
  beforeEach(() => {
    throw { then() {} };
  });
  afterEach(() => {
    awaitedOrder.push("afterEach of the thenable");
  });

  test("test whose beforeEach throws a thenable", () => {
    awaitedOrder.push("body");
  });
});

describe("awaited set-up observation", () => {
  test("work pending when a hook fails goes on for the hooks after it", () => {
    expect(awaitedOrder).toEqual([
      "afterAll had the earlier hook's timer",
      "afterAll had the failed hook's timer",
      "afterEach",
      "finished",
      "outer afterAll had the jobs",
      "outer afterAll had the timers",
      "outer cleanup",
      "afterEach of the thenable",
    ]);
  });
});

describe("hooks registered while tests run", () => {
  beforeAll(() => {
    afterEach(() => {
      lateOrder.push("from beforeAll");
    });
  });

  test("test that registers hooks", () => {
    beforeEach(() => {
      lateOrder.push("from a test");
    });
    onTestFinished(() => {
      onTestFinished(() => {
        lateOrder.push("from onTestFinished");
      });
    });
  });
});

describe("late registration observation", () => {
  test("a hook registered while tests run is never called", () => {
    expect(lateOrder).toEqual([]);
  });
});
