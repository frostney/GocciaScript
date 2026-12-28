/*---
description: >
  `__proto__: value` in an object literal sets the object's prototype and
  defines no property, whatever the value is; every other form of the name
  defines a property
features: [object-literal, prototype]
---*/

describe("the name __proto__ in an object literal", () => {
  const proto = { inherited: 1 };

  test("a value that is a variable named __proto__ sets the prototype", () => {
    const literals = ((__proto__) => [
      { __proto__: __proto__ },
      { "__proto__": __proto__ },
      { __proto__: (__proto__) },
      { __proto__: __proto__, },
    ])(proto);
    for (const object of literals) {
      expect(Object.getPrototypeOf(object)).toBe(proto);
      expect(Reflect.ownKeys(object)).toEqual([]);
    }
  });

  test("the prototype and the properties beside it are both set", () => {
    const object = ((__proto__) => ({ a: 1, __proto__: __proto__, b: 2 }))(proto);
    expect(Object.getPrototypeOf(object)).toBe(proto);
    expect(Object.keys(object)).toEqual(["a", "b"]);
  });

  test("null in a variable named __proto__ sets a null prototype, any other non-object nothing", () => {
    const object = ((__proto__) => ({ __proto__: __proto__ }))(5);
    expect(Object.getPrototypeOf(object)).toBe(Object.prototype);
    expect(Reflect.ownKeys(object)).toEqual([]);
    const bare = ((__proto__) => ({ __proto__: __proto__ }))(null);
    expect(Object.getPrototypeOf(bare)).toBe(null);
  });

  test("a shorthand, a computed key, a method and an accessor define a property", () => {
    const literals = ((__proto__) => [
      { __proto__ },
      { ["__proto__"]: __proto__ },
      { __proto__() {} },
      { get __proto__() { return 1; } },
      { set __proto__(value) {} },
    ])(proto);
    for (const object of literals) {
      expect(Object.getPrototypeOf(object)).toBe(Object.prototype);
      expect(Reflect.ownKeys(object)).toEqual(["__proto__"]);
    }
    expect(Object.getOwnPropertyDescriptor(literals[0], "__proto__").value).toBe(proto);
  });

  test("a shorthand beside `__proto__: value` defines the property", () => {
    const object = ((__proto__) => ({ __proto__, __proto__: __proto__ }))(proto);
    expect(Object.getPrototypeOf(object)).toBe(proto);
    expect(Reflect.ownKeys(object)).toEqual(["__proto__"]);
  });
});
