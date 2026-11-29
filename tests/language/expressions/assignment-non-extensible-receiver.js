/*---
description: Assignment that adds a property fails on a frozen, sealed or non-extensible object, also at a store site that has added the property to extensible objects of the same shape
features: [Object.freeze, Object.seal, Object.preventExtensions, Object.defineProperty]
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
  // an integer, as in the warm-up, so optimized code reaches the store itself
  expect(() => store(target, 0)).toThrow(TypeError);
  expect(Object.keys(target)).toEqual(before);
  expect(Object.hasOwn(target, "added")).toBe(false);
  expect(Object.isExtensible(target)).toBe(false);
  expect(Object.isFrozen(target)).toBe(frozen);
  expect(Object.isSealed(target)).toBe(sealed);
};

describe("assignment that adds a property to a non-extensible object", () => {
  test("a frozen object", () => {
    const store = (o, x) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(2, false, false), i));
    const target = Object.freeze(literal(2));
    expect(Object.isFrozen(target)).toBe(true);
    expectRefused(store, target);
    // the cache still serves extensible objects
    const other = withAttributes(2, false, false);
    store(other, 0);
    expect(other.added).toBe(1);
  });

  test("a sealed object", () => {
    const store = (o, x) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(2, true, false), i));
    const target = Object.seal(literal(2));
    expectRefused(store, target);
    expect(target.k1).toBe(1);
  });

  test("a non-extensible object whose attributes then change", () => {
    const store = (o, x) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(2, false, true), i));
    const target = Object.preventExtensions(literal(2));
    Object.defineProperty(target, "k0", { writable: false });
    Object.defineProperty(target, "k1", { writable: false });
    expectRefused(store, target);
  });

  test("a frozen object with properties past its inline slots", () => {
    const store = (o, x) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(9, false, false), i));
    // built as the warm-up objects are, so its overflow slots have room for the add
    const target = Object.freeze(withAttributes(9, true, true));
    expectRefused(store, target);
  });

  test("a sealed object with properties past its inline slots", () => {
    const store = (o, x) => { o.added = x + 1; return x * 2; };
    warm((i) => store(withAttributes(17, true, false), i));
    const target = Object.seal(withAttributes(17, true, true));
    expectRefused(store, target);
  });
});
