/*---
description: expect(actual, message) takes Vitest 4.1.10's message, which an assertion error of the expectation's matchers starts with, under .not, .resolves, .rejects and expect.soft too; an empty message adds nothing and an argument after it is ignored (#1560)
features: [Goccia]
---*/

const failure = (run) => {
  try { run(); } catch (e) { return e.message; }
  return undefined;
};
const rejection = async (run) => {
  try { await run(); } catch (e) { return e.message; }
  return undefined;
};

describe("expect(actual, message)", () => {
  test("a passing assertion is unchanged", () => {
    expect(1, "fine").toBe(1);
    expect([1], "fine").toEqual([1]);
  });

  test("a failure starts with the message", () => {
    expect(failure(() => expect(1, "one is one").toBe(2))).toBe("one is one: Expected 1 to be 2");
    expect(failure(() => expect(1, "neg").not.toBe(1))).toBe("neg: Expected 1 not to be 1");
    expect(failure(() => expect(0, "truthy").toBeTruthy())).toMatch(/^truthy: /);
    expect(failure(() => expect(() => {}, "thrower").toThrow())).toMatch(/^thrower: /);
    expect(failure(() => expect(mock(), "mock").toHaveBeenCalled())).toMatch(/^mock: /);
    expect(failure(() => expect({ a: 1 }, "mo").toMatchObject({ a: 2 }))).toMatch(/^mo: /);
  });

  test("a message that is no string is converted, and an empty one adds nothing", () => {
    expect(failure(() => expect(1, 42).toBe(2))).toBe("42: Expected 1 to be 2");
    expect(failure(() => expect(1, "").toBe(2))).toBe("Expected 1 to be 2");
    expect(failure(() => expect(1, undefined).toBe(2))).toBe("Expected 1 to be 2");
    expect(failure(() => expect(1, "m", "ignored").toBe(2))).toBe("m: Expected 1 to be 2");
  });

  test(".resolves prefixes the matcher's failure, and .rejects' own refusal is left as it is", async () => {
    expect(await rejection(() => expect(Promise.resolve(1), "res").resolves.toBe(2))).toBe("res: Expected 1 to be 2");
    expect(await rejection(() => expect(Promise.reject(1), "rej").rejects.toBe(2))).toBe("rej: Expected 1 to be 2");
    expect(await rejection(() => expect(Promise.resolve(1), "rej").rejects.toBe(2)))
      .toBe('promise resolved "1" instead of rejecting');
  });

  test("an expect.extend matcher's failure starts with it too", () => {
    expect.extend({ toBeTwo: (v) => ({ pass: v === 2, message: () => `${v} is not two` }) });
    expect(failure(() => expect(1, "custom").toBeTwo())).toBe("custom: 1 is not two");
  });

  test("an error that is no assertion is left as it is", () => {
    expect(failure(() => expect(1, "args").toBe())).toBe("toBe expects 1 argument but got 0");
  });

  test("expect still needs a value", () => {
    expect(() => expect()).toThrow("expect expects 1 argument but got 0");
  });
});
