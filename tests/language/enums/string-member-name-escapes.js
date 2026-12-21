/*---
description: In strict code an enum member named by a string may hold every escape strict code allows, and is named by the cooked string
features: [enum-declaration]
---*/

test("enum member names cook \\0, an escaped backslash, hexadecimal escapes and a line continuation", () => {
  enum E { "a\0" = 1, "\\1" = 2, "\x41" = 3, "b\
c" = 4 }
  expect(Object.keys(E)).toEqual(["a\x00", String.fromCharCode(92) + "1", "A", "bc"]);
});
