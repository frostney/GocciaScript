/*---
description: In non-strict code a string that names a property, a binding pattern key or an enum member cooks legacy octal escapes, \8 and \9
features: [string-literals, non-strict-mode]
---*/

test("an object literal key cooks a legacy octal escape", () => {
  const o = { "a\1b": 1 };
  expect(Object.keys(o)).toEqual(["a" + String.fromCharCode(1) + "b"]);
});

test("an object literal key cooks \\8 and \\9 as the digits", () => {
  const o = { "\8": 1, "a\9": 2 };
  expect(Object.keys(o)).toEqual(["8", "a9"]);
});

test("an object literal key cooks \\07 and \\0 before a digit", () => {
  const o = { "a\07": 1, "\08": 2 };
  expect(Object.keys(o)).toEqual(["a" + String.fromCharCode(7), "\x00" + "8"]);
});

test("an object literal method, getter and setter are named by the cooked string", () => {
  let stored;
  const o = {
    "m\1"() { return 1; },
    get "g\2"() { return 2; },
    set "s\3"(value) { stored = value; },
  };
  o["s\x03"] = 3;
  expect(o["m\x01"]()).toBe(1);
  expect(o["g\x02"]).toBe(2);
  expect(stored).toBe(3);
});

test("a method named by a string with a legacy octal escape keeps its source text", () => {
  const o = { "a\1"() { return 1; } };
  expect(o["a\x01"].toString()).toBe('"a\\1"() { return 1; }');
});

test("a destructuring key cooks a legacy octal escape", () => {
  const { "a\1b": q } = { "a\x01b": 5 };
  expect(q).toBe(5);
});

test("an arrow parameter's destructuring key cooks a legacy octal escape", () => {
  const f = ({ "a\1b": q }) => q;
  expect(f({ "a\x01b": 6 })).toBe(6);
});

test("an assignment pattern's key cooks \\8", () => {
  let q;
  ({ "\8": q } = { 8: 7 });
  expect(q).toBe(7);
});

test("an enum member name cooks a legacy octal escape", () => {
  enum E { "a\1b" = 1 }
  expect(Object.keys(E)).toEqual(["a\x01b"]);
});
