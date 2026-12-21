/*---
description: Under warning recovery, a for-in head's var initializer (Annex B.3.5) runs and a traditional for loop is skipped
features: [compat-for-in-loop, compat-var, compat-non-strict-mode, regexp]
---*/

test("the initializer runs, without traditional for loops", () => {
  for (var a = 7 in { x: 0 });
  expect(a).toBe("x");
});

test("a traditional for loop with a var initializer is skipped", () => {
  let ran = false;
  for (var i = 0; i < 1; i++) ran = true;
  expect(ran).toBe(false);
});

test("a traditional for loop whose initializer has an in member name is skipped", () => {
  let ran = false;
  for (var j = ({ in: 0 }).in; j < 1; j++) ran = true;
  expect(ran).toBe(false);
});

test("a traditional for loop whose initializer has an in in a conditional's consequent is skipped", () => {
  let ran = false;
  for (var k = true ? "x" in {} : false; k !== 2; k = 2) ran = true;
  expect(ran).toBe(false);
});

test("for-in var initializer with shift assignment before a semicolon regular expression runs", () => {
  let p = 9;
  const keys = [];
  for (var x = p <<= /;/.source.length in { a: 1 }) {
    keys.push(x);
  }
  expect(p).toBe(18);
  expect(keys).toEqual(["a"]);
});
