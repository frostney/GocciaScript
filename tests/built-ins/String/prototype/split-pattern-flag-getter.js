/*---
description: >
  String.prototype.split with a regular expression reads the getter of a flag that a script replaced on RegExp.prototype
  (ES2026 §22.2.6.14). In a file of its own: see split-pattern.js
features: [String.prototype.split, RegExp, Symbol.split]
---*/

test("a flag's getter on RegExp.prototype is read through flags", () => {
  const original = Object.getOwnPropertyDescriptor(RegExp.prototype, "ignoreCase");
  let reads = 0;
  Object.defineProperty(RegExp.prototype, "ignoreCase", { ...original, get() { reads += 1; return true; } });
  try {
    expect("abc".split(/B/)).toEqual(["a", "c"]);
  } finally {
    Object.defineProperty(RegExp.prototype, "ignoreCase", original);
  }
  expect(reads).toBe(1);
});
