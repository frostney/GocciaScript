/*---
description: A public field definition fails on a frozen object, also at a field site that has defined the field on extensible objects of the same shape
features: [classes, class-fields-public, Object.freeze, Object.defineProperty]
---*/

// ES2026 §7.3.32 DefineField step 6.b defines a public field with
// CreateDataPropertyOrThrow, which throws a TypeError when §10.1.6.3
// ValidateAndApplyPropertyDescriptor step 2.a refuses a new property on an
// object that is not extensible. A base constructor that returns a frozen
// object gives the derived class's fields that object. The field site is first
// warmed on extensible objects with the same shape, enough calls for the
// engine's compiled tiers, and then given the frozen one.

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
