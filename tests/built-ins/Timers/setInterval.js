/*---
description: setInterval as a property of the global object, and the function's name, length and source text
features: [Timers]
---*/

describe("setInterval", () => {
  test("is a writable, enumerable, configurable property of the global object, a function named setInterval with length 1 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "setInterval");
    expect(descriptor.value).toBe(setInterval);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.enumerable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(Object.keys(globalThis).includes("setInterval")).toBe(true);
    expect(setInterval.name).toBe("setInterval");
    expect(setInterval.length).toBe(1);
    expect(Function.prototype.toString.call(setInterval)).toBe("function setInterval() { [native code] }");
  });
});
