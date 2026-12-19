/*---
description: Assignment that adds a property follows the receiver's own [[Set]] for an array, a String object and a typed array, also at a store site that has added the property to ordinary objects of the same shape
features: [Object.defineProperty, TypedArray, String, classes, Proxy]
---*/

// ES2026 §10.1.9.2 OrdinarySetWithOwnDescriptor calls the receiver's
// [[DefineOwnProperty]] or finds the receiver's own property: an array's
// length goes to ArraySetLength (§10.4.2.1, §10.4.2.4), which removes the
// elements past the new length or refuses a non-writable length; a String
// object's length is its own non-writable property (§10.4.3.4 StringCreate);
// a typed array's [[Set]] of a canonical numeric string such as "NaN" or
// "Infinity" defines nothing (§10.4.5.6, §10.4.5.18 TypedArraySetElement). An
// array, a String object or a typed array with no other own properties than
// these can have the same shape as an ordinary object with its prototype and
// named properties, so each store site below first adds the property to such
// ordinary objects and then gets the exotic object. "Warm" sites do so 2,000
// times, enough for the engine's compiled tiers. Each test has a store site of
// its own: closures of one function share its caches.

const warm = (call) => {
  for (const [i] of Array.from({ length: 2000 }).entries()) call(i);
};

const names = (n) => Array.from({ length: n }, (_, i) => `k${i}`);

// An ordinary object with the target's prototype and the target's named own
// properties copied in order with their attributes: the same shape as the
// target where an engine keeps computed properties out of the shape.
const lookalike = (target, keys) => {
  const object = Object.create(Object.getPrototypeOf(target));
  for (const name of keys) {
    Object.defineProperty(object, name, Object.getOwnPropertyDescriptor(target, name));
  }
  return object;
};

const withNames = (target, n) => {
  for (const [i, k] of names(n).entries()) target[k] = i;
  return target;
};

const arrayLength = (target) => ({
  length: target.length,
  json: JSON.stringify(target),
  desc: Object.getOwnPropertyDescriptor(target, "length"),
});

const truncated = (values) => ({
  length: values.length,
  json: JSON.stringify(values),
  desc: { value: values.length, writable: true, enumerable: false, configurable: false },
});

describe("assignment to an array's length after ordinary objects of its shape", () => {
  test("after one ordinary object the array is truncated", () => {
    const store = (o) => { o.length = 1; };
    store(lookalike([], []));
    const target = [1, 2, 3, 4];
    store(target);
    expect(arrayLength(target)).toEqual(truncated([1]));
  });

  test("after two ordinary objects the array is truncated", () => {
    const store = (o) => { o.length = 2; };
    store(lookalike([], []));
    store(lookalike([], []));
    const target = [1, 2, 3, 4];
    store(target);
    expect(arrayLength(target)).toEqual(truncated([1, 2]));
  });

  test("after 2,000 ordinary objects the array is truncated", () => {
    const store = (o, x) => { o.length = x; return x * 2; };
    warm((i) => store(lookalike([], []), i));
    const target = [1, 2, 3, 4];
    store(target, 1);
    expect(arrayLength(target)).toEqual(truncated([1]));
  });

  // Nine named properties are more than an engine may keep inside the object:
  // the store then goes through its out-of-line storage.
  test("an array with nine named properties is truncated", () => {
    const store = (o, x) => { o.length = x; return x * 2; };
    const shaped = withNames([1, 2, 3, 4], 9);
    warm((i) => store(lookalike(shaped, names(9)), i));
    const target = withNames([1, 2, 3, 4], 9);
    store(target, 1);
    expect(target.length).toBe(1);
    expect(JSON.stringify(target)).toBe("[1]");
    expect(Object.keys(target)).toEqual(["0", ...names(9)]);
  });

  test("an array whose length is not writable refuses the assignment", () => {
    const store = (o) => { o.length = 0; };
    store(lookalike([], []));
    const target = [1, 2];
    Object.defineProperty(target, "length", { writable: false });
    expect(() => store(target)).toThrow(TypeError);
    expect(target.length).toBe(2);
    expect(JSON.stringify(target)).toBe("[1,2]");
  });

  test("an instance of a class that extends Array is truncated", () => {
    class List extends Array {}
    const store = (o) => { o.length = 1; };
    store(lookalike(new List(), []));
    const target = List.from([1, 2, 3]);
    store(target);
    expect(target.length).toBe(1);
    expect(Object.getOwnPropertyDescriptor(target, "length").enumerable).toBe(false);
    expect(Array.from(target)).toEqual([1]);
  });
});

describe("assignment to a String object's length after ordinary objects of its shape", () => {
  // The ordinary object inherits String.prototype's read-only length, so its own
  // store must fail too; it is caught, so the test holds either way.
  const tryStore = (store, o) => {
    try {
      store(o);
    } catch {
      // the inherited length is read-only
    }
  };

  test("after one ordinary object the write throws", () => {
    const store = (o) => { o.length = 1; };
    tryStore(store, lookalike(new String("abc"), []));
    const target = new String("abc");
    expect(() => store(target)).toThrow(TypeError);
    expect(target.length).toBe(3);
    expect(Object.getOwnPropertyDescriptor(target, "length")).toEqual({
      value: 3,
      writable: false,
      enumerable: false,
      configurable: false,
    });
  });

  test("after two ordinary objects the write throws", () => {
    const store = (o) => { o.length = 1; };
    tryStore(store, lookalike(new String(""), []));
    tryStore(store, lookalike(new String(""), []));
    const target = new String("");
    expect(() => store(target)).toThrow(TypeError);
    expect(target.length).toBe(0);
  });

  test("after 2,000 ordinary objects the write throws", () => {
    const store = (o, x) => { o.length = x; return x * 2; };
    warm((i) => tryStore((o) => store(o, i), lookalike(new String("ab"), [])));
    const target = new String("ab");
    expect(() => store(target, 1)).toThrow(TypeError);
    expect(target.length).toBe(2);
  });
});

describe("assignment of a canonical numeric name to a typed array after ordinary objects of its shape", () => {
  test("NaN after one ordinary object defines nothing", () => {
    const store = (o) => { o.NaN = 1; };
    store(lookalike(new Uint8Array(2), []));
    const target = new Uint8Array(2);
    store(target);
    expect(Reflect.ownKeys(target)).toEqual(["0", "1"]);
    expect(target.NaN).toBe(undefined);
  });

  test("Infinity after two ordinary objects defines nothing", () => {
    const store = (o) => { o.Infinity = 1; };
    store(lookalike(new Float64Array(2), []));
    store(lookalike(new Float64Array(2), []));
    const target = new Float64Array(2);
    store(target);
    expect(Reflect.ownKeys(target)).toEqual(["0", "1"]);
    expect(target.Infinity).toBe(undefined);
  });

  test("NaN after 2,000 ordinary objects defines nothing", () => {
    const store = (o, x) => { o.NaN = x; return x * 2; };
    warm((i) => store(lookalike(new Int32Array(2), []), i));
    const target = new Int32Array(2);
    store(target, 1);
    expect(Reflect.ownKeys(target)).toEqual(["0", "1"]);
  });
});

describe("assignment that adds a property at a store site that saw ordinary objects", () => {
  test("an ordinary object takes the add after another of its shape", () => {
    const store = (o, x) => { o.added = x; return x * 2; };
    warm((i) => store({}, i));
    const target = {};
    store(target, 7);
    expect(Object.getOwnPropertyDescriptor(target, "added")).toEqual({
      value: 7,
      writable: true,
      enumerable: true,
      configurable: true,
    });
  });

  // Nine named properties: the add goes to the object's out-of-line storage.
  test("an ordinary object with nine named properties takes the add", () => {
    const store = (o, x) => { o.added = x; return x * 2; };
    warm((i) => store(withNames({}, 9), i));
    const target = withNames({}, 9);
    store(target, 7);
    expect(Object.keys(target)).toEqual([...names(9), "added"]);
    expect(target.added).toBe(7);
  });

  test("an object that already has the property is stored to", () => {
    const store = (o, x) => { o.added = x; return x * 2; };
    warm((i) => store({}, i));
    const target = { added: 0 };
    store(target, 7);
    expect(target.added).toBe(7);
    expect(Object.keys(target)).toEqual(["added"]);
  });

  test("an array takes an ordinary named property", () => {
    const store = (o, x) => { o.added = x; return x * 2; };
    warm((i) => store(lookalike([], []), i));
    const target = [1, 2];
    store(target, 7);
    expect(Object.getOwnPropertyDescriptor(target, "added")).toEqual({
      value: 7,
      writable: true,
      enumerable: true,
      configurable: true,
    });
    expect(target.length).toBe(2);
  });

  test("a Proxy's set trap runs after 2,000 ordinary objects took the add", () => {
    const store = (o, x) => { o.added = x; return x * 2; };
    warm((i) => store({}, i));
    const seen = [];
    const target = new Proxy({}, {
      set(object, key, value) {
        seen.push([key, value]);
        return true;
      },
    });
    store(target, 7);
    expect(seen).toEqual([["added", 7]]);
  });

  test("a typed array defines nothing for the key 1.5 after 2,000 ordinary objects took it", () => {
    const store = (o, x) => { o["1.5"] = x; return x * 2; };
    warm((i) => store(lookalike(new Uint8Array(2), []), i));
    const target = new Uint8Array(2);
    store(target, 7);
    expect(Reflect.ownKeys(target)).toEqual(["0", "1"]);
    expect(target["1.5"]).toBeUndefined();
  });

  test("an array is truncated after 2,000 ordinary objects with another prototype took a length", () => {
    const store = (o, x) => { o.length = x; return x * 2; };
    warm((i) => store({}, i));
    const target = [1, 2, 3, 4];
    store(target, 1);
    expect(arrayLength(target)).toEqual(truncated([1]));
  });
});
