/*---
description: structuredClone as a property of the global object, and its function's name, length and source text
features: [structuredClone]
---*/

test("structuredClone is a writable, enumerable, configurable property of the global object, a function named structuredClone with length 1 and native source", () => {
  const descriptor = Object.getOwnPropertyDescriptor(globalThis, "structuredClone");
  expect(descriptor.value).toBe(structuredClone);
  expect(descriptor.writable).toBe(true);
  expect(descriptor.enumerable).toBe(true);
  expect(descriptor.configurable).toBe(true);
  expect(Object.keys(globalThis).includes("structuredClone")).toBe(true);
  expect(structuredClone.name).toBe("structuredClone");
  expect(structuredClone.length).toBe(1);
  expect(Function.prototype.toString.call(structuredClone)).toBe("function structuredClone() { [native code] }");
});
