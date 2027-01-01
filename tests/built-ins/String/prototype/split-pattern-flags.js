/*---
description: >
  String.prototype.split with a regular expression reads a flags that a script replaced on RegExp.prototype, before it converts the limit
  (ES2026 §22.2.6.14). In a file of its own: see split-pattern.js
features: [String.prototype.split, RegExp, Symbol.split]
---*/

test("flags on RegExp.prototype is read once, before the limit is converted", () => {
  const original = Object.getOwnPropertyDescriptor(RegExp.prototype, "flags");
  const log = [];
  Object.defineProperty(RegExp.prototype, "flags", { ...original, get() { log.push("flags"); return "i"; } });
  try {
    expect("abc".split(/B/)).toEqual(["a", "c"]);
    expect("abcbd".split(/B/, { valueOf() { log.push("limit"); return 2; } })).toEqual(["a", "c"]);
  } finally {
    Object.defineProperty(RegExp.prototype, "flags", original);
  }
  expect(log).toEqual(["flags", "flags", "limit"]);
});
