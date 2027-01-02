/*---
description: the timers a file's load and its tests may each fire, and what a longer chain leaves (#3509, ADR 0347)
features: [Timers]
---*/

// A chain longer than the 10,000 timers the load may fire: it goes on with the
// tests that wait, which have a budget of their own.
let loaded = 0;
const loadChain = () => {
  loaded += 1;
  if (loaded < 15000) setTimeout(loadChain, 1);
};
setTimeout(loadChain, 1);

// Timers waiting when the first one fires are finitely many and cost nothing.
let waiting = 0;
Array.from({ length: 11000 }, (_, i) => setTimeout(() => { waiting += 1; }, i % 5));

describe("timers a test file starts while it loads", () => {
  test("a chain longer than the load's budget stops there", () => {
    expect(loaded).toBe(10001);
  });

  test("every timer that waited fired", () => {
    expect(waiting).toBe(11000);
  });

  test("the chain goes on while a test waits", async () => {
    await new Promise((resolve) => setTimeout(resolve, 20000));
    expect(loaded).toBe(15000);
  });
});

describe("chains tests start", () => {
  const chain = (length) => new Promise((resolve) => {
    let fired = 0;
    const next = () => {
      fired += 1;
      if (fired < length) setTimeout(next, 1);
      else resolve(fired);
    };
    setTimeout(next, 1);
  });

  // three tests that need more timers together than one budget has
  test.each([1, 2, 3])("each test has the whole budget (%i)", async () => {
    expect(await chain(6000)).toBe(6000);
  });

  let finished = 0;
  test("a body returns and leaves 11,000 timers waiting", () => {
    Array.from({ length: 11000 }, (_, i) => setTimeout(() => { finished += 1; }, i % 5));
    expect(finished).toBe(0);
  });

  test("the drain after it ran them all", () => {
    expect(finished).toBe(11000);
  });

  let left = 0;
  test("a body returns and leaves an endless chain", () => {
    const next = () => {
      left += 1;
      setTimeout(next, 1);
    };
    next();
    expect(left).toBe(1);
  });

  test("the drain after it ran the chain for a while and dropped the rest", async () => {
    const before = left;
    expect(before).toBeGreaterThan(1);
    expect(await chain(6000)).toBe(6000);
    expect(left).toBe(before);
  });

  describe("around hooks that start chains", () => {
    beforeEach(async () => { await chain(3000); });
    afterEach(async () => { await chain(9000); });

    // the hooks after one test cost the next one nothing
    test.each([1, 2])("a test has the whole budget with its beforeEach (%i)", async () => {
      expect(await chain(6000)).toBe(6000);
    });
  });
});
