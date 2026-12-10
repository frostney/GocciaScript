/*---
description: AbortSignal's interface object has no public constructor
features: [AbortSignal]
---*/

describe("AbortSignal constructor", () => {
  test("an instance of a script class that extends AbortSignal cannot be made", () => {
    expect(() => new (class S extends AbortSignal {})()).toThrow(TypeError);
  });
});

describe("AbortSignal's members, as Web IDL defines them", () => {
  test("Object.keys lists the static operations in the order they are defined", () => {
    expect(Object.keys(AbortSignal)).toEqual(["abort", "timeout", "any"]);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(AbortSignal.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(AbortSignal.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });

  test("Object.keys lists the prototype's members in the order they are defined", () => {
    expect(Object.keys(AbortSignal.prototype)).toEqual(["aborted", "reason", "throwIfAborted", "onabort"]);
  });
});
