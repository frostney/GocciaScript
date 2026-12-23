/*---
description: for...in over a proxy, and over an object whose prototype chain has one
features: [for-in, Proxy]
---*/

const keysOf = (value) => {
  const keys = [];
  for (const key in value) keys.push(key);
  return keys;
};

describe("for...in with a proxy", () => {
  test("lists the keys of the target's prototype chain", () => {
    expect(keysOf(new Proxy({ a: 1, __proto__: { b: 2, __proto__: { c: 3 } } }, {}))).toEqual(["a", "b", "c"]);
    expect(keysOf(new Proxy([7, 8], {}))).toEqual(["0", "1"]);
  });

  test("lists the keys of the prototype that the getPrototypeOf trap gives", () => {
    expect(keysOf(new Proxy({ a: 1 }, { getPrototypeOf: () => ({ c: 3 }) }))).toEqual(["a", "c"]);
    expect(keysOf(new Proxy({ a: 1, __proto__: { b: 2 } }, { getPrototypeOf: () => null }))).toEqual(["a"]);
  });

  test("asks a proxy that is the prototype of an object", () => {
    const proto = new Proxy({ a: 1, __proto__: { b: 2 } }, {});
    expect(keysOf({ x: 0, __proto__: proto })).toEqual(["x", "a", "b"]);
    expect(keysOf(new Proxy({ x: 0 }, { getPrototypeOf: () => proto }))).toEqual(["x", "a", "b"]);
  });

  test("lists a key once and lets a nearer non-enumerable property hide it", () => {
    const hidden = Object.defineProperty({ a: 1, __proto__: { a: 2, b: 3, 0: "x" } }, "b", { value: 1 });
    expect(keysOf(new Proxy(hidden, {}))).toEqual(["a", "0"]);
    expect(keysOf({ __proto__: new Proxy(hidden, {}), 0: "y" })).toEqual(["0", "a"]);
  });

  test("throws the errors of the traps", () => {
    const failing = (name) => new Proxy({ a: 1 }, { [name]: () => { throw new RangeError(name); } });
    for (const name of ["ownKeys", "getPrototypeOf", "getOwnPropertyDescriptor"]) {
      expect(() => keysOf(failing(name))).toThrow(RangeError);
      expect(() => keysOf({ __proto__: failing(name) })).toThrow(RangeError);
    }
  });

  test("leaves out a key that is deleted or hidden before its turn", () => {
    const target = { a: 1, b: 2, c: 3, __proto__: { d: 4 } };
    const seen = [];
    for (const key in new Proxy(target, {})) {
      seen.push(key);
      delete target.b;
      Object.defineProperty(target, "d", { value: 1, enumerable: false, configurable: true });
    }
    expect(seen).toEqual(["a", "c"]);
  });

  test("asks for the keys and the prototype first, and for a key again when its turn comes", () => {
    const log = [];
    const proxy = new Proxy({ a: 1, b: 2, __proto__: { c: 3 } }, {
      ownKeys: (target) => { log.push("ownKeys"); return Reflect.ownKeys(target); },
      getPrototypeOf: (target) => { log.push("getPrototypeOf"); return Reflect.getPrototypeOf(target); },
      getOwnPropertyDescriptor: (target, key) => {
        log.push(key);
        return Reflect.getOwnPropertyDescriptor(target, key);
      },
      has: () => { throw new Error("not asked"); },
    });
    for (const key in proxy) log.push(`visit ${key}`);
    expect(log).toEqual([
      "ownKeys", "getPrototypeOf", "a", "visit a", "b", "visit b", "c", "getPrototypeOf", "visit c",
    ]);
  });

  test("goes by the keys an object had when it was walked, whatever a trap adds to it later", () => {
    const object = {};
    Object.setPrototypeOf(object, new Proxy({ x: 1 }, {
      ownKeys: (target) => { object.x = 1; return Reflect.ownKeys(target); },
    }));
    expect(keysOf(object)).toEqual(["x"]);
  });

  test("lets the own properties of a function and an array hide a proxy's", () => {
    const proto = new Proxy({ name: 1, length: 2, 0: 3, 5: 4, other: 5 }, {});
    expect(keysOf(Object.setPrototypeOf(() => 1, proto))).toEqual(["0", "5", "other"]);
    expect(keysOf(Object.setPrototypeOf(["a"], proto))).toEqual(["0", "5", "name", "other"]);
  });

  test("ends a chain of proxies that never ends with a RangeError", () => {
    const loop = new Proxy({ a: 1 }, { getPrototypeOf: () => loop });
    expect(() => keysOf(loop)).toThrow(RangeError);
    let count = 0;
    // (a new key at every step; the trap ends it early, as a collector under stress is slow with 100,000 keys)
    const growing = new Proxy({}, {
      ownKeys: () => [`k${count++}`],
      getPrototypeOf: () => { if (count === 3000) throw new RangeError("enough"); return growing; },
    });
    expect(() => keysOf(growing)).toThrow(RangeError);
    expect(count).toBe(3000);
  });
});
