/*---
description: A public field on an array is defined by the array's [[DefineOwnProperty]], without consulting Array.prototype
features: [classes, class-fields-public, Object.freeze, Object.preventExtensions, Object.defineProperty]
---*/

// ES2026 §7.3.32 DefineField step 6.b defines a public field with
// CreateDataPropertyOrThrow (§7.3.6), which calls the receiver's
// [[DefineOwnProperty]] (for an array §10.4.2.1) and throws a TypeError when
// it returns false. No [[Set]] runs, so nothing on the prototype chain is
// consulted. A class extending Array, or a base constructor returning an
// array, gives the fields an array receiver. The sites run often enough for
// the engine's compiled tiers.

class Base {
  constructor(o) {
    return o;
  }
}

const warm = (call) => {
  for (const [i] of Array.from({ length: 2000 }).entries()) call(i);
};

test("an index field is not seen by an index setter on Array.prototype", () => {
  let calls = 0;
  Object.defineProperty(Array.prototype, "0", { configurable: true, set(v) { calls++; } });
  try {
    class A extends Array {
      0 = 1;
      2 = 3;
    }
    warm(() => new A());
    const a = new A();
    expect(calls).toBe(0);
    expect(Object.getOwnPropertyDescriptor(a, "0")).toEqual({ value: 1, writable: true, enumerable: true, configurable: true });
    expect(a.length).toBe(3);
    expect(1 in a).toBe(false);
  } finally {
    delete Array.prototype[0];
  }
});

test("a computed index field on an array returned by the base constructor", () => {
  let calls = 0;
  Object.defineProperty(Array.prototype, "1", { configurable: true, set(v) { calls++; } });
  try {
    const k = 1;
    class C extends Base {
      [k] = "x";
    }
    warm(() => new C([0]));
    const a = new C([0]);
    expect(calls).toBe(0);
    expect([a[0], Object.getOwnPropertyDescriptor(a, "1").value, a.length]).toEqual([0, "x", 2]);
  } finally {
    delete Array.prototype[1];
  }
});

test("a length field throws: an array's length is not configurable", () => {
  class L extends Array {
    length = 5;
  }
  expect(() => new L()).toThrow(TypeError);
});

test("a frozen or non-extensible array refuses an index field", () => {
  class F extends Base {
    0 = 9;
  }
  class N extends Base {
    1 = 9;
  }
  warm(() => new F([1]));
  warm(() => new N([1]));
  const frozen = Object.freeze([1]);
  expect(() => new F(frozen)).toThrow(TypeError);
  expect(frozen[0]).toBe(1);
  const fixed = Object.preventExtensions([1]);
  expect(() => new N(fixed)).toThrow(TypeError);
  expect([fixed.length, 1 in fixed]).toEqual([1, false]);
  // an existing element of a non-extensible array is redefined
  const nonExtensible = Object.preventExtensions([1]);
  expect(new F(nonExtensible)[0]).toBe(9);
});
