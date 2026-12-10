/*---
description: clearInterval as a property of the global object, and the function's name, length and source text
features: [Timers]
---*/

describe("clearInterval", () => {
  test("is a writable, configurable property of the global object, a function named clearInterval with length 0 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "clearInterval");
    expect(descriptor.value).toBe(clearInterval);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(clearInterval.name).toBe("clearInterval");
    expect(clearInterval.length).toBe(0);
    expect(Function.prototype.toString.call(clearInterval)).toBe("function clearInterval() { [native code] }");
  });
});
