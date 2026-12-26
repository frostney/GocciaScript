/*---
description: toHaveBeenCalledExactlyOnceWith passes for a mock called once, with the arguments it is given, as in Vitest 4.1.10
features: [toHaveBeenCalledExactlyOnceWith]
---*/

// the matcher's own assertion error, not a TypeError from a matcher that is missing
const fails = (fn) => {
  try {
    fn();
  } catch (e) {
    return e.name === "AssertionError";
  }
  return false;
};

describe("toHaveBeenCalledExactlyOnceWith", () => {
  test("a mock called once with the arguments", () => {
    const m = mock();
    m(1, "a");
    expect(m).toHaveBeenCalledExactlyOnceWith(1, "a");
    expect(m).toHaveBeenCalledExactlyOnceWith(expect.any(Number), expect.stringContaining("a"));
    expect(m).not.toHaveBeenCalledExactlyOnceWith(1, "b");
  });

  test("compares the arguments deeply", () => {
    const m = mock();
    m({ a: [1, 2] });
    expect(m).toHaveBeenCalledExactlyOnceWith({ a: [1, 2] });
  });

  test("a mock called twice with the arguments fails", () => {
    const m = mock();
    m(1);
    m(1);
    expect(fails(() => expect(m).toHaveBeenCalledExactlyOnceWith(1))).toBe(true);
    expect(m).not.toHaveBeenCalledExactlyOnceWith(1);
  });

  test("a mock called once with other arguments fails", () => {
    const m = mock();
    m(2);
    expect(fails(() => expect(m).toHaveBeenCalledExactlyOnceWith(1))).toBe(true);
  });

  test("a mock never called fails", () => {
    const m = mock();
    expect(fails(() => expect(m).toHaveBeenCalledExactlyOnceWith())).toBe(true);
    expect(m).not.toHaveBeenCalledExactlyOnceWith();
  });

  test("a mock called once without arguments", () => {
    const m = mock();
    m();
    expect(m).toHaveBeenCalledExactlyOnceWith();
    expect(m).not.toHaveBeenCalledExactlyOnceWith(undefined);
  });

  test("a negated match fails", () => {
    const m = mock();
    m(1);
    expect(fails(() => expect(m).not.toHaveBeenCalledExactlyOnceWith(1))).toBe(true);
  });

  test("a spy", () => {
    const o = { f: (x) => x };
    const spy = spyOn(o, "f");
    o.f(5);
    expect(spy).toHaveBeenCalledExactlyOnceWith(5);
  });

  test("a value that is no mock fails", () => {
    let error = null;
    try {
      expect(() => {}).toHaveBeenCalledExactlyOnceWith();
    } catch (e) {
      error = e;
    }
    // its own error names a spy, where a missing matcher's TypeError does not
    expect(error === null ? "" : error.message).toMatch(/spy/);
  });
});
