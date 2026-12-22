/*---
description: setTimeout as a property of the global object, and the function's name, length and source text
features: [Timers]
---*/

describe("setTimeout", () => {
  test("is a writable, enumerable, configurable property of the global object, a function named setTimeout with length 1 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "setTimeout");
    expect(descriptor.value).toBe(setTimeout);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.enumerable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(Object.keys(globalThis).includes("setTimeout")).toBe(true);
    expect(setTimeout.name).toBe("setTimeout");
    expect(setTimeout.length).toBe(1);
    expect(Function.prototype.toString.call(setTimeout)).toBe("function setTimeout() { [native code] }");
  });
});
