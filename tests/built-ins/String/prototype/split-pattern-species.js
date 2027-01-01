/*---
description: >
  String.prototype.split with a regular expression makes its splitter with a constructor that a script put in RegExp[Symbol.species]
  (ES2026 §22.2.6.14). In a file of its own: see split-pattern.js
features: [String.prototype.split, RegExp, Symbol.split]
---*/

test("RegExp[Symbol.species] makes the splitter", () => {
  const original = Object.getOwnPropertyDescriptor(RegExp, Symbol.species);
  const log = [];
  class Splitter {
    constructor(pattern, flags) { log.push(pattern.source + "/" + flags); return new RegExp(";", flags); }
  }
  Object.defineProperty(RegExp, Symbol.species, { ...original, get: () => Splitter });
  try {
    expect("a,b;c".split(/,/)).toEqual(["a,b", "c"]);
  } finally {
    Object.defineProperty(RegExp, Symbol.species, original);
  }
  expect(log).toEqual([",/y"]);
});
