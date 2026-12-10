/*---
description: the four timer functions as properties of the global object, and each function's name, length and source text
features: [Timers]
---*/

describe("the timer functions", () => {
  test("setTimeout is a writable, configurable property of the global object, a function named setTimeout with length 1 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "setTimeout");
    expect(descriptor.value).toBe(setTimeout);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(setTimeout.name).toBe("setTimeout");
    expect(setTimeout.length).toBe(1);
    expect(Function.prototype.toString.call(setTimeout)).toBe("function setTimeout() { [native code] }");
  });

  test("setInterval is a writable, configurable property of the global object, a function named setInterval with length 1 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "setInterval");
    expect(descriptor.value).toBe(setInterval);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(setInterval.name).toBe("setInterval");
    expect(setInterval.length).toBe(1);
    expect(Function.prototype.toString.call(setInterval)).toBe("function setInterval() { [native code] }");
  });

  test("clearTimeout is a writable, configurable property of the global object, a function named clearTimeout with length 0 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "clearTimeout");
    expect(descriptor.value).toBe(clearTimeout);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(clearTimeout.name).toBe("clearTimeout");
    expect(clearTimeout.length).toBe(0);
    expect(Function.prototype.toString.call(clearTimeout)).toBe("function clearTimeout() { [native code] }");
  });

  test("clearInterval is a writable, configurable property of the global object, a function named clearInterval with length 0 and native source", () => {
    const descriptor = Object.getOwnPropertyDescriptor(globalThis, "clearInterval");
    expect(descriptor.value).toBe(clearInterval);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.configurable).toBe(true);
    expect(clearInterval.name).toBe("clearInterval");
    expect(clearInterval.length).toBe(0);
    expect(Function.prototype.toString.call(clearInterval)).toBe("function clearInterval() { [native code] }");
  });
});
