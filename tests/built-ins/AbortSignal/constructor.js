/*---
description: AbortSignal's interface object has no public constructor
features: [AbortSignal]
---*/

describe("AbortSignal constructor", () => {
  test("an instance of a script class that extends AbortSignal cannot be made", () => {
    expect(() => new (class S extends AbortSignal {})()).toThrow(TypeError);
  });
});

describe("AbortSignal's operations, as Web IDL defines them", () => {
  test.each([
    ["throwIfAborted", 0],
  ])("AbortSignal.prototype.%s is an enumerable, writable, configurable method", (key, length) => {
    const desc = Object.getOwnPropertyDescriptor(AbortSignal.prototype, key);
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe(key);
    expect(desc.value.length).toBe(length);
  });

  test.each([
    ["throwIfAborted"],
  ])("an instance has no own %s", (key) => {
    expect(Object.hasOwn(AbortSignal.abort(), key)).toBe(false);
  });

  test.each([
    ["abort", 0],
    ["timeout", 1],
    ["any", 1],
  ])("AbortSignal.%s is an enumerable, writable, configurable static method", (key, length) => {
    const desc = Object.getOwnPropertyDescriptor(AbortSignal, key);
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe(key);
    expect(desc.value.length).toBe(length);
  });

  test("Object.keys lists the static operations in the order they are defined", () => {
    expect(Object.keys(AbortSignal)).toEqual(["abort", "timeout", "any"]);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(AbortSignal.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(AbortSignal.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });
});
