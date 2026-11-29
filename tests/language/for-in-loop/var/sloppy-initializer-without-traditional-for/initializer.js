/*---
description: A for-in head's var initializer (Annex B.3.5) needs no traditional for loops, which stay off
features: [compat-for-in-loop, compat-var, compat-non-strict-mode]
---*/

test("the initializer runs once, before the object expression", () => {
  let effects = 0;
  let iterations = 0;
  for (var a = (++effects, -1) in { x: 0, y: 1 }) {
    iterations += 1;
  }
  expect(effects).toBe(1);
  expect(iterations).toBe(2);
  expect(a).toBe("y");
});

test("an empty object leaves the initialized value", () => {
  for (var b = 7 in {});
  expect(b).toBe(7);
});

test("an initializer with a regular expression, a template and a parenthesized in keeps its value", () => {
  for (var c = (/a/).source + `${"b" in { b: 1 }}` in {});
  expect(c).toBe("atrue");
});

test("a traditional for loop with a var initializer stays unsupported", () => {
  let ran = false;
  for (var i = 0; i < 1; i++) ran = true;
  expect(ran).toBe(false);
});
