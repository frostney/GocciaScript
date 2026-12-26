/*---
description: A matcher reads what Vitest 4.1.10's message reads, on a pass and on a failure, and an error a read throws propagates
features: [Goccia]
---*/

// Each expected log and outcome is what the same body logs under Vitest 4.1.10, less the reads its runner makes after
// the assertion has thrown (scripts/test-cli.ts checks those through the runner's report).
// Left out, as ADR 0334 records: toBeNaN and toHaveLength on an object with a length, where Goccia's verdict is its own;
// toMatchObject and objectContaining with getters, which read the same getters as Vitest and throw
// on the same first read, a different number of times.
// A getter logs "get <label>.<key>"; in the second group every getter throws a Boom after it logs.
class Boom extends Error {}
const watched = (log, throwing) => (label, data) => {
  const o = {};
  Object.keys(data).forEach((key) => {
    Object.defineProperty(o, key, {
      enumerable: true,
      configurable: true,
      get() {
        log.push(`get ${label}.${key}`);
        if (throwing) throw new Boom();
        return data[key];
      },
    });
  });
  return o;
};
const run = (throwing, body) => {
  const log = [];
  let outcome = "pass";
  try {
    body(watched(log, throwing));
  } catch (e) {
    outcome = e instanceof Boom ? "throws" : "fails";
  }
  return [outcome, log];
};

describe("a matcher reads the values Vitest reads", () => {
  test("toBe, a passing call", () => {
    expect(run(false, (X) => { const same = X("r", { v: 1 }); expect(same).toBe(same); })).toEqual(["pass", []]);
  });
  test("toBe, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toBe(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get r.v", "get r.v", "get e.v"]]);
  });
  test("toBe, a failing call under .not", () => {
    expect(run(false, (X) => { const same = X("r", { v: 1 }); expect(same).not.toBe(same); })).toEqual(["fails", ["get r.v", "get r.v"]]);
  });
  test("toBe, a passing call under .not", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toBe(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v"]]);
  });
  test("toEqual, a passing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toEqual(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toEqual, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toEqual(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toEqual, a passing call under .not", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toEqual(X("e", { v: 2 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toEqual, a failing call under .not", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toEqual(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toEqual, a failing call against a value of another type", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toEqual(5); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toStrictEqual, a passing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toStrictEqual(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v"]]);
  });
  test("toStrictEqual, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toStrictEqual(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toStrictEqual, a passing call under .not", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toStrictEqual(X("e", { v: 2 })); })).toEqual(["pass", ["get r.v", "get e.v"]]);
  });
  test("toStrictEqual, a failing call under .not", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toStrictEqual(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toStrictEqual, a failing call against a value of another type", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toStrictEqual(5); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toMatchObject, a failing call against a value of another type", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toMatchObject(5); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toBeNull, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeNull(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeUndefined, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeUndefined(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeDefined, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).not.toBeDefined(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeTruthy, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).not.toBeTruthy(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeFalsy, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeFalsy(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeInstanceOf, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeInstanceOf(Array); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toSatisfy, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toSatisfy(() => false); })).toEqual(["fails", ["get r.length", "get r.v"]]);
  });
  test("toBeOneOf, a failing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeOneOf([1, 2]); })).toEqual(["fails", ["get r.length", "get r.v"]]);
  });
  test("toBeInstanceOf, a passing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toBeInstanceOf(Object); })).toEqual(["pass", []]);
  });
  test("toBeTruthy, a passing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toBeTruthy(); })).toEqual(["pass", []]);
  });
  test("toBeOneOf, a passing call", () => {
    expect(run(false, (X) => { const o = X("r", { v: 1 }); expect(o).toBeOneOf([o]); })).toEqual(["pass", []]);
  });
  test("toBeOneOf, a failing call whose list holds the watched value", () => {
    expect(run(false, (X) => { expect(1).toBeOneOf([X("e", { v: 1 })]); })).toEqual(["fails", ["get e.v"]]);
  });
  test("toContain, a passing call", () => {
    expect(run(false, (X) => { const o = X("r", { v: 1 }); expect([o]).toContain(o); })).toEqual(["pass", ["get r.v", "get r.v"]]);
  });
  test("toContain, a failing call", () => {
    expect(run(false, (X) => { expect([X("r", { v: 1 })]).toContain(X("e", { v: 1 })); })).toEqual(["fails", ["get e.v", "get e.v", "get r.v"]]);
  });
  test("toContain, a failing call under .not", () => {
    expect(run(false, (X) => { const o = X("r", { v: 1 }); expect([o]).not.toContain(o); })).toEqual(["fails", ["get r.v", "get r.v", "get r.v"]]);
  });
  test("toContainEqual, a passing call", () => {
    expect(run(false, (X) => { expect([X("r", { v: 1 })]).toContainEqual(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toContainEqual, a failing call", () => {
    expect(run(false, (X) => { expect([X("r", { v: 1 })]).toContainEqual(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toHaveProperty, a passing call", () => {
    expect(run(false, (X) => { expect({ p: X("r", { v: 1 }) }).toHaveProperty("p", X("e", { v: 1 })); })).toEqual(["pass", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toHaveProperty, a failing call", () => {
    expect(run(false, (X) => { expect({ p: X("r", { v: 1 }) }).toHaveProperty("p", X("e", { v: 2 })); })).toEqual(["fails", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("toHaveProperty, a failing call for a missing property", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toHaveProperty("q"); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toThrow, a passing call", () => {
    expect(run(false, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toThrow, a failing call", () => {
    expect(run(false, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toThrow, a failing call against a class", () => {
    expect(run(false, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(TypeError); })).toEqual(["fails", []]);
  });
  test("toThrow, a failing call on a function that throws nothing", () => {
    expect(run(false, (X) => { expect(() => 1).toThrow(X("e", { v: 1 })); })).toEqual(["fails", []]);
  });
  test("not.toHaveBeenCalled, a failing call", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenCalled(); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toHaveBeenCalledTimes, a failing call", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledTimes(2); })).toEqual(["fails", []]);
  });
  test("toHaveBeenCalledWith, a passing call", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toHaveBeenCalledWith, a failing call", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("toHaveBeenCalledWith, a passing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenCalledWith(2, X("e", { v: 1 })); })).toEqual(["pass", ["get e.v"]]);
  });
  test("toHaveBeenCalledWith, a failing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("toHaveBeenCalledWith, a failing call against a primitive argument", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(1); })).toEqual(["fails", ["get r.v", "get r.v"]]);
  });
  test("toHaveBeenCalledWith, a failing call on a mock never called", () => {
    expect(run(false, (X) => { const fn = mock(); expect(fn).toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["fails", ["get e.v"]]);
  });
  test("toHaveBeenLastCalledWith, a passing call", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toHaveBeenLastCalledWith, a failing call", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toHaveBeenLastCalledWith, a passing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenLastCalledWith(2, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveBeenLastCalledWith, a failing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toHaveBeenLastCalledWith, a failing call against a primitive argument", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(1); })).toEqual(["fails", []]);
  });
  test("toHaveBeenLastCalledWith, a failing call on a mock never called", () => {
    expect(run(false, (X) => { const fn = mock(); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["fails", ["get e.v"]]);
  });
  test("toHaveBeenNthCalledWith, a passing call", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toHaveBeenNthCalledWith, a failing call", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toHaveBeenNthCalledWith, a passing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenNthCalledWith(1, 2, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveBeenNthCalledWith, a failing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toHaveBeenNthCalledWith, a failing call against a primitive argument", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, 1); })).toEqual(["fails", []]);
  });
  test("toHaveBeenNthCalledWith, a failing call on a mock never called", () => {
    expect(run(false, (X) => { const fn = mock(); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["fails", ["get e.v"]]);
  });
  test("toHaveReturnedWith, a passing call", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("toHaveReturnedWith, a failing call", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveReturnedWith(X("e", { v: 2 })); })).toEqual(["fails", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("toHaveReturnedWith, a passing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveReturnedWith, a failing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["fails", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("toHaveLastReturnedWith, a passing call", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toHaveLastReturnedWith, a failing call", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveLastReturnedWith(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toHaveLastReturnedWith, a passing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveLastReturnedWith, a failing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toHaveNthReturnedWith, a passing call", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toHaveNthReturnedWith, a failing call", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveNthReturnedWith(1, X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toHaveNthReturnedWith, a passing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveNthReturnedWith, a failing call under .not", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toEqual with expect.objectContaining, a passing call", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toEqual(expect.objectContaining(X("e", { v: 1 }))); })).toEqual(["pass", ["get e.v", "get r.v"]]);
  });
});

describe("a matcher propagates the first error a read throws", () => {
  test("toBe, a passing call", () => {
    expect(run(true, (X) => { const same = X("r", { v: 1 }); expect(same).toBe(same); })).toEqual(["pass", []]);
  });
  test("toBe, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toBe(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBe, a failing call under .not", () => {
    expect(run(true, (X) => { const same = X("r", { v: 1 }); expect(same).not.toBe(same); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBe, a passing call under .not", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toBe(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual, a passing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual, a passing call under .not", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual, a failing call under .not", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual, a failing call against a value of another type", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(5); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual, a passing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toStrictEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toStrictEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual, a passing call under .not", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toStrictEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual, a failing call under .not", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toStrictEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual, a failing call against a value of another type", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toStrictEqual(5); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toMatchObject, a passing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toMatchObject(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toMatchObject, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toMatchObject(X("e", { v: 2 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toMatchObject, a passing call under .not", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toMatchObject(X("e", { v: 2 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toMatchObject, a failing call under .not", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toMatchObject(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toMatchObject, a failing call against a value of another type", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toMatchObject(5); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeNull, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeNull(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeUndefined, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeUndefined(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeDefined, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).not.toBeDefined(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeTruthy, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).not.toBeTruthy(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeFalsy, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeFalsy(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeInstanceOf, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeInstanceOf(Array); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toSatisfy, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toSatisfy(() => false); })).toEqual(["throws", ["get r.length", "get r.length"]]);
  });
  test("toBeOneOf, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeOneOf([1, 2]); })).toEqual(["throws", ["get r.length", "get r.length"]]);
  });
  test("toBeInstanceOf, a passing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toBeInstanceOf(Object); })).toEqual(["pass", []]);
  });
  test("toBeTruthy, a passing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toBeTruthy(); })).toEqual(["pass", []]);
  });
  test("toBeOneOf, a passing call", () => {
    expect(run(true, (X) => { const o = X("r", { v: 1 }); expect(o).toBeOneOf([o]); })).toEqual(["pass", []]);
  });
  test("toBeOneOf, a failing call whose list holds the watched value", () => {
    expect(run(true, (X) => { expect(1).toBeOneOf([X("e", { v: 1 })]); })).toEqual(["throws", ["get e.v", "get e.v"]]);
  });
  test("toContain, a passing call", () => {
    expect(run(true, (X) => { const o = X("r", { v: 1 }); expect([o]).toContain(o); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toContain, a failing call", () => {
    expect(run(true, (X) => { expect([X("r", { v: 1 })]).toContain(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toContain, a failing call under .not", () => {
    expect(run(true, (X) => { const o = X("r", { v: 1 }); expect([o]).not.toContain(o); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toContainEqual, a passing call", () => {
    expect(run(true, (X) => { expect([X("r", { v: 1 })]).toContainEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toContainEqual, a failing call", () => {
    expect(run(true, (X) => { expect([X("r", { v: 1 })]).toContainEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveProperty, a passing call", () => {
    expect(run(true, (X) => { expect({ p: X("r", { v: 1 }) }).toHaveProperty("p", X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveProperty, a failing call", () => {
    expect(run(true, (X) => { expect({ p: X("r", { v: 1 }) }).toHaveProperty("p", X("e", { v: 2 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveProperty, a failing call for a missing property", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toHaveProperty("q"); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toThrow, a passing call", () => {
    expect(run(true, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toThrow, a failing call", () => {
    expect(run(true, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toThrow, a failing call against a class", () => {
    expect(run(true, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(TypeError); })).toEqual(["fails", []]);
  });
  test("toThrow, a failing call on a function that throws nothing", () => {
    expect(run(true, (X) => { expect(() => 1).toThrow(X("e", { v: 1 })); })).toEqual(["fails", []]);
  });
  test("not.toHaveBeenCalled, a failing call", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenCalled(); })).toEqual(["throws", ["get r.v", "get r.v"]]);
  });
  test("toHaveBeenCalledTimes, a failing call", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledTimes(2); })).toEqual(["fails", []]);
  });
  test("toHaveBeenCalledWith, a passing call", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenCalledWith, a failing call", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenCalledWith, a passing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenCalledWith(2, X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveBeenCalledWith, a failing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenCalledWith, a failing call against a primitive argument", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(1); })).toEqual(["throws", ["get r.v", "get r.v"]]);
  });
  test("toHaveBeenCalledWith, a failing call on a mock never called", () => {
    expect(run(true, (X) => { const fn = mock(); expect(fn).toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveBeenLastCalledWith, a passing call", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenLastCalledWith, a failing call", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenLastCalledWith, a passing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenLastCalledWith(2, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveBeenLastCalledWith, a failing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenLastCalledWith, a failing call against a primitive argument", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(1); })).toEqual(["fails", []]);
  });
  test("toHaveBeenLastCalledWith, a failing call on a mock never called", () => {
    expect(run(true, (X) => { const fn = mock(); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveBeenNthCalledWith, a passing call", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenNthCalledWith, a failing call", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenNthCalledWith, a passing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenNthCalledWith(1, 2, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveBeenNthCalledWith, a failing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveBeenNthCalledWith, a failing call against a primitive argument", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, 1); })).toEqual(["fails", []]);
  });
  test("toHaveBeenNthCalledWith, a failing call on a mock never called", () => {
    expect(run(true, (X) => { const fn = mock(); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveReturnedWith, a passing call", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveReturnedWith, a failing call", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveReturnedWith(X("e", { v: 2 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveReturnedWith, a passing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveReturnedWith, a failing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveLastReturnedWith, a passing call", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveLastReturnedWith, a failing call", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveLastReturnedWith(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveLastReturnedWith, a passing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveLastReturnedWith, a failing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveNthReturnedWith, a passing call", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveNthReturnedWith, a failing call", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveNthReturnedWith(1, X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveNthReturnedWith, a passing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("toHaveNthReturnedWith, a failing call under .not", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual with expect.objectContaining, a passing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(expect.objectContaining(X("e", { v: 1 }))); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toEqual with expect.objectContaining, a failing call", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(expect.objectContaining(X("e", { v: 2 }))); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toEqual with expect.objectContaining, a failing call with the matcher inside a value", () => {
    expect(run(true, (X) => { expect({ a: X("r", { v: 1 }) }).toEqual({ a: expect.objectContaining(X("e", { v: 2 })) }); })).toEqual(["throws", ["get e.v"]]);
  });
});
