/*---
description: toHaveBeenCalledExactlyOnceWith passes for a mock called once, with the arguments it is given, as in Vitest 4.1.10
features: [toHaveBeenCalledExactlyOnceWith]
---*/

const fails = (fn) => {
  try {
    fn();
  } catch (e) {
    return true;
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
    expect(fails(() => expect(() => {}).toHaveBeenCalledExactlyOnceWith())).toBe(true);
  });
});
