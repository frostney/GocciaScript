/*---
description: A class member named by a string may hold every escape strict code allows, and is named by the cooked string
features: [class, class-fields-public, class-static-fields-public]
---*/

test("a method named by a string with \\0 and a hexadecimal escape", () => {
  class C { "a\0\x41"() { return 1; } }
  expect(Object.getOwnPropertyNames(C.prototype)).toEqual(["constructor", "a\x00A"]);
});

test("fields named by a string with an escaped backslash before a digit and a line continuation", () => {
  class C {
    static "s\\1" = 1;
    "i\
j" = 2;
  }
  expect(Object.keys(C)).toEqual(["s" + String.fromCharCode(92) + "1"]);
  expect(Object.keys(new C())).toEqual(["ij"]);
});

test("a getter named by a string with a Unicode escape", () => {
  class C { get "\u0067"() { return 3; } }
  expect(new C().g).toBe(3);
});

test("a method named by a string with escapes keeps its source text", () => {
  class C { "a\x41"() { return 1; } }
  expect(C.prototype.aA.toString()).toBe('"a\\x41"() { return 1; }');
});
