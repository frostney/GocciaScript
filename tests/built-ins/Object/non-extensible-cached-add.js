/*---
description: A store site that has cached adding a property refuses the add on a frozen, sealed or non-extensible object of the same shape
features: [Object.freeze, Object.seal, Object.preventExtensions]
---*/

// ES2026 §10.1.9.2 OrdinarySetWithOwnDescriptor reaches §10.1.6.3
// ValidateAndApplyPropertyDescriptor, whose step 2.a refuses a new property on
// an object that is not extensible, so the strict-mode store throws a
// TypeError. Object.freeze and Object.seal give an object the same shape as
// an extensible object with the same keys and attributes, so each store site
// below is first warmed on such extensible objects and then given the
// non-extensible one. The warm-up calls are enough for the engine's compiled
// tiers, and each store does numeric work so the optimizing tier takes it.
// Each test has a store site of its own: closures of one function share its
// caches.

const warm = (call) => {
  for (const [i] of Array.from({ length: 2000 }).entries()) call(i);
};

const keys = (n) => Array.from({ length: n }, (_, i) => `k${i}`);

const withAttributes = (n, writable, configurable) => {
  const o = {};
  for (const [i, k] of keys(n).entries()) {
    Object.defineProperty(o, k, { value: i, enumerable: true, writable, configurable });
  }
  return o;
};

const literal = (n) => {
  const o = {};
  for (const [i, k] of keys(n).entries()) o[k] = i;
  return o;
};

const expectRefused = (store, target) => {
  const before = Object.keys(target);
  const frozen = Object.isFrozen(target);
  const sealed = Object.isSealed(target);
  expect(() => store(target)).toThrow(TypeError);
  expect(Object.keys(target)).toEqual(before);
  expect(Object.hasOwn(target, "added")).toBe(false);
  expect(Object.isExtensible(target)).toBe(false);
  expect(Object.isFrozen(target)).toBe(frozen);
  expect(Object.isSealed(target)).toBe(sealed);
};

describe("a cached add transition and a non-extensible receiver", () => {
  test("a frozen object", () => {
    const store = (o, x = 0) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(2, false, false), i));
    const target = Object.freeze(literal(2));
    expect(Object.isFrozen(target)).toBe(true);
    expectRefused(store, target);
    // the cache still serves extensible objects
    const other = withAttributes(2, false, false);
    store(other);
    expect(other.added).toBe(1);
  });

  test("a sealed object", () => {
    const store = (o, x = 0) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(2, true, false), i));
    const target = Object.seal(literal(2));
    expectRefused(store, target);
    expect(target.k1).toBe(1);
  });

  test("a non-extensible object whose attributes then change", () => {
    const store = (o, x = 0) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(2, false, true), i));
    const target = Object.preventExtensions(literal(2));
    Object.defineProperty(target, "k0", { writable: false });
    Object.defineProperty(target, "k1", { writable: false });
    expectRefused(store, target);
  });

  test("a frozen object with properties past its inline slots", () => {
    const store = (o, x = 0) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(12, false, false), i));
    const target = Object.freeze(literal(12));
    expectRefused(store, target);
  });

  test("a sealed object with properties past its inline slots", () => {
    const store = (o, x = 0) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(20, true, false), i));
    const target = Object.seal(literal(20));
    expectRefused(store, target);
  });

  test("a class field defined on a frozen object returned by the base constructor", () => {
    class Base {
      constructor(o) {
        return o;
      }
    }
    class Derived extends Base {
      added = 1;
    }
    warm(() => new Derived(withAttributes(2, false, false)));
    const target = Object.freeze(literal(2));
    expect(() => new Derived(target)).toThrow(TypeError);
    expect(Object.keys(target)).toEqual(["k0", "k1"]);
    expect(Object.isFrozen(target)).toBe(true);
  });
});
