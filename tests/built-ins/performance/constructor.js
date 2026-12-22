/*---
description: Performance interface object
features: [performance]
---*/

describe("Performance", () => {
  test("is exposed as a non-enumerable global interface object", () => {
    const ctorDesc = Object.getOwnPropertyDescriptor(globalThis, "Performance");
    expect(typeof Performance).toBe("function");
    expect(globalThis.Performance).toBe(Performance);
    expect(ctorDesc.value).toBe(Performance);
    expect(ctorDesc.writable).toBe(true);
    expect(ctorDesc.enumerable).toBe(false);
    expect(ctorDesc.configurable).toBe(true);
    expect(Object.keys(globalThis).includes("Performance")).toBe(false);
  });

  test("global performance attribute is an enumerable, writable, configurable data property", () => {
    const perfDesc = Object.getOwnPropertyDescriptor(globalThis, "performance");
    expect(perfDesc.value).toBe(performance);
    expect(perfDesc.writable).toBe(true);
    expect(perfDesc.enumerable).toBe(true);
    expect(perfDesc.configurable).toBe(true);
    expect(Object.keys(globalThis).includes("performance")).toBe(true);
  });

  test("shares its prototype with the global performance instance", () => {
    expect(Performance.prototype).toBe(Object.getPrototypeOf(performance));
    expect(performance.constructor).toBe(Performance);
    expect(performance instanceof Performance).toBe(true);
  });

  test("cannot be called without new", () => {
    expect(() => Performance()).toThrow(TypeError);
  });

  test("cannot be constructed with new", () => {
    expect(() => new Performance()).toThrow(TypeError);
  });
});
