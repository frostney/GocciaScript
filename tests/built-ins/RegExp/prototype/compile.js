/*---
description: RegExp.prototype.compile as a property, and its function's name, length and source text (ECMA-262 Annex B)
features: [RegExp.prototype.compile]
---*/

test("compile is a writable, configurable property of RegExp.prototype, a function named compile with length 2 and native source", () => {
  const descriptor = Object.getOwnPropertyDescriptor(RegExp.prototype, "compile");
  expect(descriptor.value).toBe(RegExp.prototype.compile);
  expect(descriptor.writable).toBe(true);
  expect(descriptor.configurable).toBe(true);
  expect(RegExp.prototype.compile.name).toBe("compile");
  expect(RegExp.prototype.compile.length).toBe(2);
  expect(Function.prototype.toString.call(RegExp.prototype.compile)).toBe("function compile() { [native code] }");
});
