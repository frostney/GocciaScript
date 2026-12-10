/*---
description: In strict code a string that names a property or a binding pattern key may hold every escape strict code allows, and keeps its cooked value
features: [object-literal, destructuring]
---*/

test("\\0 not followed by a digit names the key with a NUL", () => {
  const o = { "a\0": 1 };
  expect(Object.keys(o)).toEqual(["a" + String.fromCharCode(0)]);
});

test("an escaped backslash before a digit names the key with a backslash", () => {
  const o = { "\\1": 1 };
  expect(Object.keys(o)).toEqual([String.fromCharCode(92) + "1"]);
});

test("hexadecimal and Unicode escapes name the key with their characters", () => {
  const o = { "\x41": 1, "\u0042": 2, "\u{43}": 3 };
  expect(Object.keys(o)).toEqual(["A", "B", "C"]);
});

test("a line continuation adds nothing to the key", () => {
  const o = { "a\
b": 1 };
  expect(Object.keys(o)).toEqual(["ab"]);
});

test("a method, getter and setter are named by the cooked string", () => {
  let stored;
  const o = {
    "m\x41"() { return 1; },
    get "g\0"() { return 2; },
    set "s\\9"(value) { stored = value; },
  };
  o["s" + String.fromCharCode(92) + "9"] = 3;
  expect(o.mA()).toBe(1);
  expect(o["g\x00"]).toBe(2);
  expect(stored).toBe(3);
});

test("a method named by a string with escapes keeps its source text", () => {
  const o = { "a\x41"() { return 1; } };
  expect(o.aA.toString()).toBe('"a\\x41"() { return 1; }');
});

test("a destructuring key with an allowed escape reads the cooked name", () => {
  const { "\x41": a, "\\1": b, "\0": c } = { A: 1, "\\1": 2, "\0": 3 };
  expect([a, b, c]).toEqual([1, 2, 3]);
});
