/*---
description: expect.soft runs every matcher as expect does and lets the test go on after a failure, as in Vitest 4.1.10
features: [expect.soft]
---*/

// what a soft matcher made outside a test throws, from the suite's body
const outside = (() => {
  const soft = expect.soft(1);
  try {
    soft.toBe(1);
  } catch (e) {
    return e.message;
  }
  return null;
})();

expect.extend({
  toBeEven(received) {
    return { pass: received % 2 === 0, message: () => `expected ${received} to be even` };
  },
});

describe("a soft matcher that passes", () => {
  test("compares as expect does", () => {
    expect.soft(1).toBe(1);
    expect.soft([1, 2]).toEqual([1, 2]);
    expect.soft({ a: 1, b: 2 }).toMatchObject({ a: 1 });
  });

  test("takes .not", () => {
    expect.soft(1).not.toBe(2);
    expect.soft({ a: 1 }).not.toEqual({ a: 2 });
  });

  test("takes .resolves and .rejects", async () => {
    await expect.soft(Promise.resolve(3)).resolves.toBe(3);
    await expect.soft(Promise.reject(new Error("no"))).rejects.toThrow("no");
    await expect.soft(Promise.resolve(3)).resolves.not.toBe(4);
  });

  test("takes an expect.extend matcher", () => {
    expect.soft(2).toBeEven();
    expect.soft(3).not.toBeEven();
  });

  test("counts as a call of expect", () => {
    expect.assertions(3);
    expect.soft(1).toBe(1);
    expect.soft(2).not.toBe(1);
    expect(3).toBe(3);
  });
});

describe("a soft matcher in a hook", () => {
  const seen = [];
  beforeEach(() => {
    expect.soft(1).toBe(1);
    seen.push("beforeEach");
  });
  afterEach(() => {
    expect.soft(2).toBe(2);
    seen.push("afterEach");
  });

  test("runs in beforeEach, the test and onTestFinished", () => {
    onTestFinished(() => {
      expect.soft(3).toBe(3);
      seen.push("onTestFinished");
    });
    expect.soft(seen).toEqual(["beforeEach"]);
  });

  test("ran in afterEach and onTestFinished after the test before", () => {
    expect(seen).toEqual(["beforeEach", "afterEach", "onTestFinished", "beforeEach"]);
  });
});

describe("outside a test", () => {
  let inBeforeAll = null;
  beforeAll(() => {
    try {
      expect.soft(1).toBe(1);
      inBeforeAll = "ran";
    } catch (e) {
      inBeforeAll = e.message;
    }
  });

  test("a soft matcher throws before it runs, in a suite's body and in beforeAll", () => {
    expect([outside, inBeforeAll]).toEqual([
      "expect.soft() can only be used inside a test",
      "expect.soft() can only be used inside a test",
    ]);
  });
});
