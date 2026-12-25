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
  test("toBe pass", () => {
    expect(run(false, (X) => { const same = X("r", { v: 1 }); expect(same).toBe(same); })).toEqual(["pass", []]);
  });
  test("toBe fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toBe(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get r.v", "get r.v", "get e.v"]]);
  });
  test("toBe notfail", () => {
    expect(run(false, (X) => { const same = X("r", { v: 1 }); expect(same).not.toBe(same); })).toEqual(["fails", ["get r.v", "get r.v"]]);
  });
  test("toBe notpass", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toBe(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v"]]);
  });
  test("toEqual pass", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toEqual(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toEqual fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toEqual(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toEqual notpass", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toEqual(X("e", { v: 2 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toEqual notfail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toEqual(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toEqual typefail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toEqual(5); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toStrictEqual pass", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toStrictEqual(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v"]]);
  });
  test("toStrictEqual fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toStrictEqual(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toStrictEqual notpass", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toStrictEqual(X("e", { v: 2 })); })).toEqual(["pass", ["get r.v", "get e.v"]]);
  });
  test("toStrictEqual notfail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).not.toStrictEqual(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toStrictEqual typefail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toStrictEqual(5); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toMatchObject typefail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toMatchObject(5); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toBeNull fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeNull(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeUndefined fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeUndefined(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeDefined fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).not.toBeDefined(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeTruthy fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).not.toBeTruthy(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeFalsy fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeFalsy(); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toBeInstanceOf fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeInstanceOf(Array); })).toEqual(["fails", ["get r.v", "get r.length"]]);
  });
  test("toSatisfy fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toSatisfy(() => false); })).toEqual(["fails", ["get r.length", "get r.v"]]);
  });
  test("toBeOneOf fail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1, length: 1 })).toBeOneOf([1, 2]); })).toEqual(["fails", ["get r.length", "get r.v"]]);
  });
  test("toBeInstanceOf pass", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toBeInstanceOf(Object); })).toEqual(["pass", []]);
  });
  test("toBeTruthy pass", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toBeTruthy(); })).toEqual(["pass", []]);
  });
  test("toBeOneOf pass", () => {
    expect(run(false, (X) => { const o = X("r", { v: 1 }); expect(o).toBeOneOf([o]); })).toEqual(["pass", []]);
  });
  test("toBeOneOf failexp", () => {
    expect(run(false, (X) => { expect(1).toBeOneOf([X("e", { v: 1 })]); })).toEqual(["fails", ["get e.v"]]);
  });
  test("toContain pass", () => {
    expect(run(false, (X) => { const o = X("r", { v: 1 }); expect([o]).toContain(o); })).toEqual(["pass", ["get r.v", "get r.v"]]);
  });
  test("toContain fail", () => {
    expect(run(false, (X) => { expect([X("r", { v: 1 })]).toContain(X("e", { v: 1 })); })).toEqual(["fails", ["get e.v", "get e.v", "get r.v"]]);
  });
  test("toContain notfail", () => {
    expect(run(false, (X) => { const o = X("r", { v: 1 }); expect([o]).not.toContain(o); })).toEqual(["fails", ["get r.v", "get r.v", "get r.v"]]);
  });
  test("toContainEqual pass", () => {
    expect(run(false, (X) => { expect([X("r", { v: 1 })]).toContainEqual(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toContainEqual fail", () => {
    expect(run(false, (X) => { expect([X("r", { v: 1 })]).toContainEqual(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toHaveProperty pass", () => {
    expect(run(false, (X) => { expect({ p: X("r", { v: 1 }) }).toHaveProperty("p", X("e", { v: 1 })); })).toEqual(["pass", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toHaveProperty fail", () => {
    expect(run(false, (X) => { expect({ p: X("r", { v: 1 }) }).toHaveProperty("p", X("e", { v: 2 })); })).toEqual(["fails", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("toHaveProperty nofail", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toHaveProperty("q"); })).toEqual(["fails", ["get r.v"]]);
  });
  test("toThrow pass", () => {
    expect(run(false, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("toThrow fail", () => {
    expect(run(false, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("toThrow class fail", () => {
    expect(run(false, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(TypeError); })).toEqual(["fails", []]);
  });
  test("toThrow nothrow", () => {
    expect(run(false, (X) => { expect(() => 1).toThrow(X("e", { v: 1 })); })).toEqual(["fails", []]);
  });
  test("called notfail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenCalled(); })).toEqual(["fails", ["get r.v"]]);
  });
  test("calledTimes fail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledTimes(2); })).toEqual(["fails", []]);
  });
  test("cw pass", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("cw fail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("cw notpass", () => {
    expect(run(false, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenCalledWith(2, X("e", { v: 1 })); })).toEqual(["pass", ["get e.v"]]);
  });
  test("cw notfail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("cw argfail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(1); })).toEqual(["fails", ["get r.v", "get r.v"]]);
  });
  test("cw uncalled", () => {
    expect(run(false, (X) => { const fn = mock(); expect(fn).toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["fails", ["get e.v"]]);
  });
  test("lcw pass", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("lcw fail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("lcw notpass", () => {
    expect(run(false, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenLastCalledWith(2, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("lcw notfail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("lcw argfail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(1); })).toEqual(["fails", []]);
  });
  test("lcw uncalled", () => {
    expect(run(false, (X) => { const fn = mock(); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["fails", ["get e.v"]]);
  });
  test("ncw pass", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("ncw fail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("ncw notpass", () => {
    expect(run(false, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenNthCalledWith(1, 2, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("ncw notfail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("ncw argfail", () => {
    expect(run(false, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, 1); })).toEqual(["fails", []]);
  });
  test("ncw uncalled", () => {
    expect(run(false, (X) => { const fn = mock(); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["fails", ["get e.v"]]);
  });
  test("rw pass", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("rw fail", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveReturnedWith(X("e", { v: 2 })); })).toEqual(["fails", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("rw notpass", () => {
    expect(run(false, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("rw notfail", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["fails", ["get e.v", "get r.v", "get r.v", "get e.v", "get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get r.v"]]);
  });
  test("lrw pass", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("lrw fail", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveLastReturnedWith(X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("lrw notpass", () => {
    expect(run(false, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("lrw notfail", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("nrw pass", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["pass", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v"]]);
  });
  test("nrw fail", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveNthReturnedWith(1, X("e", { v: 2 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("nrw notpass", () => {
    expect(run(false, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("nrw notfail", () => {
    expect(run(false, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["fails", ["get r.v", "get e.v", "get e.v", "get r.v", "get e.v", "get e.v"]]);
  });
  test("oc pass", () => {
    expect(run(false, (X) => { expect(X("r", { v: 1 })).toEqual(expect.objectContaining(X("e", { v: 1 }))); })).toEqual(["pass", ["get e.v", "get r.v"]]);
  });
});

describe("a matcher propagates the first error a read throws", () => {
  test("toBe pass", () => {
    expect(run(true, (X) => { const same = X("r", { v: 1 }); expect(same).toBe(same); })).toEqual(["pass", []]);
  });
  test("toBe fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toBe(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBe notfail", () => {
    expect(run(true, (X) => { const same = X("r", { v: 1 }); expect(same).not.toBe(same); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBe notpass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toBe(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual pass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual notpass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual notfail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toEqual typefail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(5); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual pass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toStrictEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toStrictEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual notpass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toStrictEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual notfail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toStrictEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toStrictEqual typefail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toStrictEqual(5); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toMatchObject pass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toMatchObject(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toMatchObject fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toMatchObject(X("e", { v: 2 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toMatchObject notpass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toMatchObject(X("e", { v: 2 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toMatchObject notfail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).not.toMatchObject(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toMatchObject typefail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toMatchObject(5); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeNull fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeNull(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeUndefined fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeUndefined(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeDefined fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).not.toBeDefined(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeTruthy fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).not.toBeTruthy(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeFalsy fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeFalsy(); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toBeInstanceOf fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeInstanceOf(Array); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toSatisfy fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toSatisfy(() => false); })).toEqual(["throws", ["get r.length", "get r.length"]]);
  });
  test("toBeOneOf fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1, length: 1 })).toBeOneOf([1, 2]); })).toEqual(["throws", ["get r.length", "get r.length"]]);
  });
  test("toBeInstanceOf pass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toBeInstanceOf(Object); })).toEqual(["pass", []]);
  });
  test("toBeTruthy pass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toBeTruthy(); })).toEqual(["pass", []]);
  });
  test("toBeOneOf pass", () => {
    expect(run(true, (X) => { const o = X("r", { v: 1 }); expect(o).toBeOneOf([o]); })).toEqual(["pass", []]);
  });
  test("toBeOneOf failexp", () => {
    expect(run(true, (X) => { expect(1).toBeOneOf([X("e", { v: 1 })]); })).toEqual(["throws", ["get e.v", "get e.v"]]);
  });
  test("toContain pass", () => {
    expect(run(true, (X) => { const o = X("r", { v: 1 }); expect([o]).toContain(o); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toContain fail", () => {
    expect(run(true, (X) => { expect([X("r", { v: 1 })]).toContain(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toContain notfail", () => {
    expect(run(true, (X) => { const o = X("r", { v: 1 }); expect([o]).not.toContain(o); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toContainEqual pass", () => {
    expect(run(true, (X) => { expect([X("r", { v: 1 })]).toContainEqual(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toContainEqual fail", () => {
    expect(run(true, (X) => { expect([X("r", { v: 1 })]).toContainEqual(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toHaveProperty pass", () => {
    expect(run(true, (X) => { expect({ p: X("r", { v: 1 }) }).toHaveProperty("p", X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveProperty fail", () => {
    expect(run(true, (X) => { expect({ p: X("r", { v: 1 }) }).toHaveProperty("p", X("e", { v: 2 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("toHaveProperty nofail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toHaveProperty("q"); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toThrow pass", () => {
    expect(run(true, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toThrow fail", () => {
    expect(run(true, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("toThrow class fail", () => {
    expect(run(true, (X) => { expect(() => { throw X("r", { v: 1 }); }).toThrow(TypeError); })).toEqual(["fails", []]);
  });
  test("toThrow nothrow", () => {
    expect(run(true, (X) => { expect(() => 1).toThrow(X("e", { v: 1 })); })).toEqual(["fails", []]);
  });
  test("called notfail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenCalled(); })).toEqual(["throws", ["get r.v", "get r.v"]]);
  });
  test("calledTimes fail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledTimes(2); })).toEqual(["fails", []]);
  });
  test("cw pass", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("cw fail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("cw notpass", () => {
    expect(run(true, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenCalledWith(2, X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("cw notfail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("cw argfail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenCalledWith(1); })).toEqual(["throws", ["get r.v", "get r.v"]]);
  });
  test("cw uncalled", () => {
    expect(run(true, (X) => { const fn = mock(); expect(fn).toHaveBeenCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("lcw pass", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("lcw fail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("lcw notpass", () => {
    expect(run(true, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenLastCalledWith(2, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("lcw notfail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("lcw argfail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenLastCalledWith(1); })).toEqual(["fails", []]);
  });
  test("lcw uncalled", () => {
    expect(run(true, (X) => { const fn = mock(); expect(fn).toHaveBeenLastCalledWith(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("ncw pass", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("ncw fail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("ncw notpass", () => {
    expect(run(true, (X) => { const fn = mock(); fn(1); expect(fn).not.toHaveBeenNthCalledWith(1, 2, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("ncw notfail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).not.toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("ncw argfail", () => {
    expect(run(true, (X) => { const fn = mock(); fn(X("r", { v: 1 })); expect(fn).toHaveBeenNthCalledWith(1, 1); })).toEqual(["fails", []]);
  });
  test("ncw uncalled", () => {
    expect(run(true, (X) => { const fn = mock(); expect(fn).toHaveBeenNthCalledWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("rw pass", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("rw fail", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveReturnedWith(X("e", { v: 2 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("rw notpass", () => {
    expect(run(true, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("rw notfail", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveReturnedWith(X("e", { v: 1 })); })).toEqual(["throws", ["get e.v"]]);
  });
  test("lrw pass", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("lrw fail", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveLastReturnedWith(X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("lrw notpass", () => {
    expect(run(true, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("lrw notfail", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveLastReturnedWith(X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("nrw pass", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("nrw fail", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).toHaveNthReturnedWith(1, X("e", { v: 2 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("nrw notpass", () => {
    expect(run(true, (X) => { const fn = mock(() => 1); fn(); expect(fn).not.toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["pass", []]);
  });
  test("nrw notfail", () => {
    expect(run(true, (X) => { const fn = mock(() => X("r", { v: 1 })); fn(); expect(fn).not.toHaveNthReturnedWith(1, X("e", { v: 1 })); })).toEqual(["throws", ["get r.v"]]);
  });
  test("oc pass", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(expect.objectContaining(X("e", { v: 1 }))); })).toEqual(["throws", ["get e.v"]]);
  });
  test("oc fail", () => {
    expect(run(true, (X) => { expect(X("r", { v: 1 })).toEqual(expect.objectContaining(X("e", { v: 2 }))); })).toEqual(["throws", ["get e.v"]]);
  });
  test("oc nested fail", () => {
    expect(run(true, (X) => { expect({ a: X("r", { v: 1 }) }).toEqual({ a: expect.objectContaining(X("e", { v: 2 })) }); })).toEqual(["throws", ["get e.v"]]);
  });
});
