/*---
description: clearTimeout as a property of the global object, and the function's name, length and source text
features: [Timers]
---*/

describe("clearTimeout", () => {
  test("is a writable, enumerable, configurable property of the global object, a function named clearTimeout with length 0 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "clearTimeout");
    expect(descriptor.value).toBe(clearTimeout);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.enumerable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(Object.keys(globalThis).includes("clearTimeout")).toBe(true);
    expect(clearTimeout.name).toBe("clearTimeout");
    expect(clearTimeout.length).toBe(0);
    expect(Function.prototype.toString.call(clearTimeout)).toBe("function clearTimeout() { [native code] }");
  });
});
