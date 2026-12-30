/*---
description: a timer lasts as long as what started it, the test, its suite or the file, and a drain waits only for what ends (ADR 0433)
features: [Goccia, Timers]
---*/

// What a teardown or a later test can still wait for is the same in Vitest and
// compared there, in scripts/differential/u-hooktimers.test.js. Here is what is
// GocciaScript's own: when each timer ends, and which of them a drain runs.

const wait = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const seen = [];
const says = (text) => () => { seen.push(text); };
// how often an interval ticked
const counts = {};
const counting = (name) => { counts[name] = 0; setInterval(() => { counts[name]++; }, 5); };

counting("file");

describe("what a test and its hooks leave", () => {
  beforeEach(() => { counting("beforeEach"); return () => { counting("cleanup"); }; });
  afterEach(() => { counting("afterEach"); });
  test("ticks while the test runs", async () => {
    counting("test");
    onTestFinished(() => { counting("finished"); });
    await wait(12);
    expect(counts.test).toBe(2);
    expect(counts.beforeEach).toBe(2);
  });
});

describe("after that test", () => {
  let before;
  beforeAll(() => { before = { ...counts }; });
  test("only the file's interval ticks", async () => {
    await wait(20);
    expect({ ...counts, file: 0 }).toEqual({ ...before, file: 0 });
    expect(counts.file).toBeGreaterThan(before.file);
  });
});

describe("what a suite's hooks leave", () => {
  beforeAll(() => { counting("beforeAll"); });
  afterAll(() => { counting("afterAll"); });
  test("the first test", () => {});
  test("ticks in the second", async () => {
    const from = counts.beforeAll;
    await wait(12);
    expect(counts.beforeAll).toBeGreaterThan(from);
  });
  describe("a nested suite", () => {
    beforeAll(() => { counting("inner"); });
    test("a test", async () => { await wait(6); expect(counts.inner).toBe(1); });
  });
  test("the nested suite's has ended", async () => {
    const { inner, beforeAll: from } = counts;
    await wait(20);
    expect(counts.inner).toBe(inner);
    expect(counts.beforeAll).toBeGreaterThan(from);
  });
});

describe("after that suite", () => {
  test("none of it ticks", async () => {
    const { beforeAll: first, afterAll: last } = counts;
    await wait(20);
    expect(counts.beforeAll).toBe(first);
    expect(counts.afterAll).toBe(last);
  });
});

describe("the timeouts a drain runs", () => {
  beforeAll(() => {
    setTimeout(says("beforeAll at 0"), 0);
    setTimeout(says("beforeAll at 10"), 10);
    setTimeout(says("beforeAll at 1000"), 1000);
  });
  afterAll(() => { seen.push("afterAll"); });
  test("those of the test, and what others have due until then, in due order", () => {
    setTimeout(says("test at 5"), 5);
    setTimeout(() => { seen.push("test at 12"); setTimeout(says("test at 14"), 2); }, 12);
  });
  test("ran before the next test", () => {
    expect(seen).toEqual(["beforeAll at 0", "test at 5", "beforeAll at 10", "test at 12", "test at 14"]);
  });
});

describe("after the drain at the suite's end", () => {
  test("its hooks' timeouts ran before the next suite", () => {
    expect(seen.slice(5)).toEqual(["afterAll", "beforeAll at 1000"]);
  });
});

describe("the timeouts of a test's hooks", () => {
  const order = [];
  const late = (text) => { setTimeout(() => { order.push(text); }, 10); };
  beforeEach(() => { late("beforeEach"); return () => { order.push("cleanup"); }; });
  afterEach(() => { order.push("afterEach"); });
  test("the test", () => { setTimeout(() => { order.push("test"); }, 5); });
  test("ran after its teardown", () => {
    expect(order).toEqual(["test", "afterEach", "cleanup", "beforeEach"]);
  });
});

describe("a chain of timeouts that never ends", () => {
  let polls = 0;
  beforeAll(() => { const poll = () => { polls++; setTimeout(poll, 10); }; poll(); });
  test("the first test", () => {});
  test("takes no turns once a test is done", () => { expect(polls).toBe(1); });
  test("takes its turns while one waits", async () => { await wait(25); expect(polls).toBe(3); });
});

describe("a chain of timeouts that a test's hook leaves", () => {
  const log = [];
  let polls = 0, id;
  const says = (text) => () => { log.push(text); };
  beforeAll(() => { id = setTimeout(says("watchdog"), 5000); });
  afterAll(() => { clearTimeout(id); });
  beforeEach(() => { const poll = () => { polls++; setTimeout(poll, 10); }; poll(); });
  test("the first test", () => {
    onTestFinished(() => { setTimeout(() => { log.push("one"); setTimeout(says("two"), 5); }, 20); });
  });
  test("ran to its end, or until a timeout of the suite came first", () => {
    expect(log).toEqual(["one", "two"]);
    expect(polls).toBeGreaterThan(400);
    expect(polls).toBeLessThan(502);
  });
});

describe("a chain of timeouts that had to stop", () => {
  const log = [];
  const says = (text) => () => { log.push(text); };
  beforeAll(() => { setTimeout(says("the suite's"), 30); });
  test("the first test", () => {
    onTestFinished(() => { setTimeout(() => { log.push("one"); setTimeout(says("two"), 20); }, 20); });
  });
  test("goes on when the clock does", async () => {
    expect(log).toEqual(["one"]);
    await wait(25);
    expect(log).toEqual(["one", "the suite's", "two"]);
  });
});

describe("a timer that a timer's callback or a reaction starts", () => {
  beforeEach(() => {
    setTimeout(() => { counting("nested"); }, 1);
    Promise.resolve().then(() => { counting("reaction"); });
  });
  test("belongs to what started that", async () => {
    await wait(12);
    expect(counts.nested).toBe(2);
    expect(counts.reaction).toBe(2);
  });
});

describe("after it", () => {
  test("both have ended", async () => {
    const { nested, reaction } = counts;
    await wait(20);
    expect([counts.nested, counts.reaction]).toEqual([nested, reaction]);
  });
});
