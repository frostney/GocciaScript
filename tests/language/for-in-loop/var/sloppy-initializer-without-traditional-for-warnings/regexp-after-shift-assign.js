/*---
description: Under warning recovery, a for-in var initializer with shift assignment before a regular expression containing a semicolon still runs as for-in
features: [compat-for-in-loop, compat-var, compat-non-strict-mode, regexp]
---*/

test("for-in var initializer with shift assignment before a semicolon regular expression runs", () => {
  let p = 9;
  const keys = [];
  for (var x = p <<= /;/.source.length in { a: 1 }) {
    keys.push(x);
  }
  expect(p).toBe(18);
  expect(keys).toEqual(["a"]);
});
