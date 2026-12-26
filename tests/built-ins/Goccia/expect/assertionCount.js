/*---
description: expect.assertions and expect.hasAssertions count calls of expect, whatever the matcher then does, as Vitest 4.1.10 counts them
features: [expect.assertions, expect.hasAssertions]
---*/

// a value whose getter throws while a matcher compares it
const throwing = () => ({
  get x() {
    throw new Error("boom");
  },
});

describe("a matcher that throws while it compares still counts its expect call", () => {
  test("toEqual", () => {
    expect.assertions(1);
    try {
      expect(throwing()).toEqual({ x: 1 });
    } catch {}
  });

  test("toStrictEqual", () => {
    expect.assertions(1);
    try {
      expect(throwing()).toStrictEqual({ x: 1 });
    } catch {}
  });

  test("toHaveProperty with a value", () => {
    expect.assertions(1);
    try {
      expect(throwing()).toHaveProperty("x", 1);
    } catch {}
  });

  test("toContainEqual", () => {
    expect.assertions(1);
    try {
      expect([throwing()]).toContainEqual({ x: 1 });
    } catch {}
  });

  test("toMatchObject", () => {
    expect.assertions(1);
    try {
      expect(throwing()).toMatchObject({ x: 1 });
    } catch {}
  });

  test("toHaveBeenCalledWith", () => {
    expect.assertions(1);
    const f = mock();
    f(throwing());
    try {
      expect(f).toHaveBeenCalledWith({ x: 1 });
    } catch {}
  });

  test("toHaveReturnedWith", () => {
    expect.assertions(1);
    const f = mock(() => throwing());
    f();
    try {
      expect(f).toHaveReturnedWith({ x: 1 });
    } catch {}
  });

  test("toThrow with an expected value whose getter throws", () => {
    expect.assertions(1);
    try {
      expect(() => {
        throw throwing();
      }).toThrow({ x: 1 });
    } catch {}
  });
});

describe("each expect call counts once", () => {
  test("an expect call without a matcher", () => {
    expect.assertions(1);
    expect(1);
  });

  test("hasAssertions with an expect call without a matcher", () => {
    expect.hasAssertions();
    expect(1);
  });

  test("one expect used for two matchers", () => {
    expect.assertions(1);
    const e = expect(1);
    e.toBe(1);
    e.toBe(1);
  });

  test("a failed matcher whose failure is caught", () => {
    expect.assertions(1);
    try {
      expect(1).toBe(2);
    } catch {}
  });

  test(".not counts once", () => {
    expect.assertions(2);
    expect(1).not.toBe(2);
    const e = expect(1);
    e.not.toBe(2);
    e.not.toBe(3);
  });

  test(".resolves and .rejects count once each", async () => {
    expect.assertions(3);
    await expect(Promise.resolve(1)).resolves.toBe(1);
    await expect(Promise.reject(new Error("no"))).rejects.toThrow("no");
    await expect(Promise.resolve(2)).resolves.not.toBe(1);
  });

  test("a .resolves matcher on a promise that rejects counts once", async () => {
    expect.assertions(1);
    try {
      await expect(Promise.reject(new Error("no"))).resolves.toBe(1);
    } catch {}
  });

  test("an expect.extend matcher counts once", () => {
    expect.extend({
      toBeCountedOne: (actual) => ({ pass: actual === 1, message: () => "expected one" }),
      toBeCountedWithThrow: () => {
        throw new Error("matcher threw");
      },
    });
    expect.assertions(2);
    expect(1).toBeCountedOne();
    try {
      expect(1).toBeCountedWithThrow();
    } catch {}
  });

  test("an asymmetric matcher is no expect call", () => {
    expect.assertions(1);
    expect({ a: 1 }).toEqual({ a: expect.any(Number) });
    expect.anything().asymmetricMatch(1);
  });
});

describe("a beforeEach hook's expect calls count for the test", () => {
  beforeEach(() => {
    expect(1).toBe(1);
  });

  test("one call in the hook and one in the test", () => {
    expect.assertions(2);
    expect(2).toBe(2);
  });
});

describe("an afterEach hook's expect calls come after the count is checked", () => {
  afterEach(() => {
    expect(1).toBe(1);
  });

  test("only the test's own call is counted", () => {
    expect.assertions(1);
    expect(2).toBe(2);
  });
});
