/*---
description: >
  The order in which the hooks of one suite and the onTestFinished callbacks of
  one test run, as in Vitest 4.1.10: beforeAll and beforeEach first to last,
  afterEach, afterAll and onTestFinished last to first (#3752), and the
  functions beforeAll and beforeEach return after the afterAll and afterEach
  hooks (#3843). A hook registered once the tests run is never called.
features: [Goccia]
---*/

const later = (ms) => new Promise((resolve) => { setTimeout(resolve, ms); });

// The file's own afterAll hooks run after every test, so the last of them to
// run checks the order and fails the file when it is wrong.
const fileLog = [];
afterAll(() => {
  if (fileLog.join() !== "third,second")
    throw new Error(`the file's afterAll hooks ran in the wrong order: ${[...fileLog, "first"].join()}`);
});
afterAll(() => { fileLog.push("second"); });

describe("every hook of a suite", () => {
  const log = [];
  describe("outer", () => {
    beforeAll(() => { log.push("beforeAll 1"); });
    beforeAll(() => { log.push("beforeAll 2"); });
    beforeEach(() => { log.push("beforeEach 1"); });
    beforeEach(() => { log.push("beforeEach 2"); });
    afterEach(() => { log.push("afterEach 1"); });
    afterEach(() => { log.push("afterEach 2"); });
    afterAll(() => { log.push("afterAll 1"); });
    describe("inner", () => {
      afterEach(() => { log.push("inner afterEach 1"); });
      afterEach(() => { log.push("inner afterEach 2"); });
      afterAll(() => { log.push("inner afterAll 1"); });
      afterAll(() => { log.push("inner afterAll 2"); });
      afterAll(() => { log.push("inner afterAll 3"); });
      test("logs", () => {
        onTestFinished(() => { log.push("finished 1"); });
        onTestFinished(() => { log.push("finished 2"); });
        onTestFinished(() => { log.push("finished 3"); });
        log.push("test");
      });
    });
    afterAll(() => { log.push("afterAll 2"); });
  });

  test("before hooks run first to last, after hooks last to first", () => {
    expect(log).toEqual([
      "beforeAll 1", "beforeAll 2", "beforeEach 1", "beforeEach 2", "test",
      "inner afterEach 2", "inner afterEach 1", "afterEach 2", "afterEach 1",
      "finished 3", "finished 2", "finished 1",
      "inner afterAll 3", "inner afterAll 2", "inner afterAll 1", "afterAll 2", "afterAll 1",
    ]);
  });
});

describe("hooks that wait", () => {
  const log = [];
  const waiting = (name, wait) => async () => {
    log.push(name);
    await wait();
    log.push(`${name} done`);
  };
  describe("suite", () => {
    afterAll(waiting("afterAll 1", () => null));
    afterAll(waiting("afterAll 2", () => later(3)));
    test("logs", async () => {
      onTestFinished(waiting("finished 1", () => null));
      await null;
      onTestFinished(waiting("finished 2", () => later(3)));
    });
  });

  test("each is waited for before the one registered ahead of it runs", () => {
    expect(log).toEqual([
      "finished 2", "finished 2 done", "finished 1", "finished 1 done",
      "afterAll 2", "afterAll 2 done", "afterAll 1", "afterAll 1 done",
    ]);
  });
});

describe("the functions beforeAll and beforeEach return", () => {
  const log = [];
  const logs = (name) => () => { log.push(name); };
  describe("outer", () => {
    beforeAll(() => logs("beforeAll cleanup 1"));
    beforeAll(async () => async () => {
      await later(2);
      log.push("beforeAll cleanup 2");
    });
    beforeEach(() => logs("beforeEach cleanup 1"));
    beforeEach(() => Promise.resolve(async () => {
      log.push("beforeEach cleanup 2");
      await later(2);
      log.push("beforeEach cleanup 2 done");
    }));
    afterEach(logs("afterEach"));
    afterAll(logs("afterAll"));
    describe("inner", () => {
      beforeEach(() => ({ then(resolve) { resolve(logs("inner cleanup")); } }));
      afterEach(logs("inner afterEach"));
      afterAll(logs("inner afterAll"));
      test("logs", () => {
        onTestFinished(logs("finished"));
        log.push("test");
      });
    });
  });

  test("run last to first after the after hooks, a test's before onTestFinished", () => {
    expect(log).toEqual([
      "test", "inner afterEach", "afterEach",
      "inner cleanup", "beforeEach cleanup 2", "beforeEach cleanup 2 done", "beforeEach cleanup 1",
      "finished", "inner afterAll",
      "afterAll", "beforeAll cleanup 2", "beforeAll cleanup 1",
    ]);
  });
});

describe("a function returned for more than one test", () => {
  const log = [];
  describe("suite", () => {
    let runs = 0;
    const shared = (...args) => { log.push(`shared ${args.length}`); };
    beforeEach(() => shared);
    beforeEach(() => {
      const run = ++runs;
      return () => { log.push(`run ${run}`); };
    });
    test("one", () => {});
    test("two", () => {});
    test.skip("three", () => {});
  });

  test("is called once after each test that runs, with no arguments", () => {
    expect(log).toEqual(["run 1", "shared 0", "run 2", "shared 0"]);
  });
});

describe("what the after hooks or a cleanup return, and what is no function", () => {
  const log = [];
  const never = () => { log.push("called"); };
  describe.each([
    ["undefined", undefined], ["null", null], ["a number", 1], ["a string", "f"], ["a symbol", Symbol("f")],
    ["an array of functions", [never]], ["an object holding one", { value: never }],
  ])("%s", (_, value) => {
    beforeAll(() => value);
    beforeAll(async () => value);
    beforeEach(() => value);
    beforeEach(async () => value);
    test("passes", () => {});
  });
  describe("a function an after hook or a cleanup returns", () => {
    beforeAll(() => () => never);
    beforeEach(() => () => never);
    afterEach(() => never);
    afterAll(() => never);
    test("passes", () => {});
  });

  test("is not called", () => {
    expect(log).toEqual([]);
  });
});

describe("one function registered more than once", () => {
  const log = [];
  const a = () => { log.push("a"); };
  const b = () => { log.push("b"); };
  describe("suite", () => {
    afterAll(a);
    afterAll(a);
    afterAll(b);
    test("logs", () => {
      onTestFinished(a);
      onTestFinished(b);
      onTestFinished(b);
    });
  });

  test("runs once for each registration", () => {
    expect(log).toEqual(["b", "b", "a", "b", "a", "a"]);
  });
});

describe("callbacks registered by the hooks around a test", () => {
  const log = [];
  describe("suite", () => {
    beforeEach(() => { onTestFinished(() => { log.push("from beforeEach"); }); });
    afterEach(() => { onTestFinished(() => { log.push("from afterEach"); }); });
    test.each(["x", "y"])("%s", (name) => {
      onTestFinished(() => {
        log.push(name);
        onTestFinished(() => { log.push("from a callback"); });
      });
    });
  });

  test("the last registered runs first, and one registered in a callback never runs", () => {
    expect(log).toEqual(["from afterEach", "x", "from beforeEach", "from afterEach", "y", "from beforeEach"]);
  });
});

describe("hooks registered once the tests run", () => {
  const log = [];
  const register = (from) => {
    beforeAll(() => { log.push(`beforeAll from ${from}`); });
    beforeEach(() => { log.push(`beforeEach from ${from}`); });
    afterEach(() => { log.push(`afterEach from ${from}`); });
    afterAll(() => { fileLog.push(`afterAll from ${from}`); });
  };
  describe("suite", () => {
    beforeAll(() => { register("beforeAll"); });
    beforeEach(() => { register("beforeEach"); });
    afterEach(() => { register("afterEach"); });
    afterAll(() => {
      register("afterAll");
      afterAll(() => { log.push("afterAll of its own suite"); });
    });
    test("in a test", () => {
      register("a test");
      onTestFinished(() => { register("onTestFinished"); });
    });
    test("in an async test", async () => {
      await null;
      register("an async test");
    });
  });

  test("are never called, for this suite or a later one", () => {
    expect(log).toEqual([]);
  });
});

afterAll(() => { fileLog.push("third"); });
