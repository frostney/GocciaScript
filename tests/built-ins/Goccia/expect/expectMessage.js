/*---
description: expect(actual, message) takes Vitest 4.1.10's message, which an assertion error the expectation makes starts with, its stack included, under .not, .resolves, .rejects and expect.extend; an error the matcher did not make is left alone, an empty message adds nothing and an argument after it is ignored (#1560)
features: [Goccia]
---*/

const thrown = (run) => {
  try { run(); } catch (e) { return e; }
  return undefined;
};
const failure = (run) => {
  const e = thrown(run);
  return e === undefined ? undefined : e.message;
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
    expect(failure(() => expect(0, "truthy").toBeTruthy())).toMatch(/^truthy: /);
    expect(failure(() => expect(() => {}, "thrower").toThrow())).toMatch(/^thrower: /);
    expect(failure(() => expect(mock(), "mock").toHaveBeenCalled())).toMatch(/^mock: /);
    expect(failure(() => expect({ a: 1 }, "mo").toMatchObject({ a: 2 }))).toMatch(/^mo: /);
  });

  test("a failure under .not starts with it", () => {
    expect(failure(() => expect(1, "neg").not.toBe(1))).toBe("neg: Expected 1 not to be 1");
  });

  test("the failure's stack starts with it too", () => {
    expect(thrown(() => expect(1, "in the stack").toBe(2)).stack).toContain("in the stack: Expected 1 to be 2");
  });

  test("a message that is no string is converted", () => {
    expect(failure(() => expect(1, 42).toBe(2))).toBe("42: Expected 1 to be 2");
  });

  test("an empty or undefined message adds nothing", () => {
    expect(failure(() => expect(1, "").toBe(2))).toBe("Expected 1 to be 2");
    expect(failure(() => expect(1, undefined).toBe(2))).toBe("Expected 1 to be 2");
  });

  test("an argument after the message is ignored", () => {
    expect(failure(() => expect(1, "m", "ignored").toBe(2))).toBe("m: Expected 1 to be 2");
  });

  test(".resolves and .rejects prefix the matcher's failure", async () => {
    expect(await rejection(() => expect(Promise.resolve(1), "res").resolves.toBe(2))).toBe("res: Expected 1 to be 2");
    expect(await rejection(() => expect(Promise.reject(1), "rej").rejects.toBe(2))).toBe("rej: Expected 1 to be 2");
  });

  test(".rejects' own refusal is left as it is", async () => {
    expect(await rejection(() => expect(Promise.resolve(1), "rej").rejects.toBe(2)))
      .toBe('promise resolved "1" instead of rejecting');
  });

  test("an expect.extend matcher's failure starts with it", () => {
    expect.extend({ toBeTwo: (v) => ({ pass: v === 2, message: () => `${v} is not two` }) });
    expect(failure(() => expect(1, "custom").toBeTwo())).toBe("custom: 1 is not two");
  });

  test("an async expect.extend matcher's failure starts with it", async () => {
    expect.extend({ toBeTwoLater: async (v) => ({ pass: v === 2, message: () => `${v} is not two yet` }) });
    expect(await rejection(() => expect(1, "later").toBeTwoLater())).toBe("later: 1 is not two yet");
  });

  test("an inner expect's failure inside a matcher keeps its own message", () => {
    expect.extend({ toHoldTwo: (v) => { expect(v).toBe(2); return { pass: true, message: () => "" }; } });
    expect(failure(() => expect(1, "outer").toHoldTwo())).toBe("Expected 1 to be 2");
    expect(failure(() => expect(1, "outer").toSatisfy((v) => { expect(v).toBe(2); return true; }))).toBe("Expected 1 to be 2");
  });

  test("an assertion error a matcher throws again is not prefixed twice", () => {
    const stored = thrown(() => expect(1, "once").toBe(2));
    expect.extend({ toThrowStored: () => { throw stored; } });
    expect(failure(() => expect(1, "once").toThrowStored())).toBe("once: Expected 1 to be 2");
  });

  test("a frozen error a matcher throws is left as it is", () => {
    const frozen = Object.freeze(thrown(() => expect(1).toBe(2)));
    expect.extend({ toThrowFrozen: () => { throw frozen; } });
    expect(thrown(() => expect(1, "kept").toThrowFrozen())).toBe(frozen);
  });

  test("an error that is no assertion is left as it is", () => {
    expect(failure(() => expect(1, "args").toBe())).toBe("toBe expects 1 argument but got 0");
  });

  test("a matcher keeps its name", () => {
    expect(expect(1, "m").toBe.name).toBe("toBe");
  });

  test("expect still needs a value", () => {
    expect(() => expect()).toThrow(Error);
    expect(() => expect()).toThrow("expect expects 1 argument but got 0");
  });
});
