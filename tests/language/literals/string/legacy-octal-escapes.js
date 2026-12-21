/*---
description: String legacy octal escape semantics
features: [string-literals]
---*/

test("sloppy strings cook legacy octal escapes", () => {
  expect("\1").toBe(String.fromCharCode(1));
  expect("\10").toBe(String.fromCharCode(8));
  expect("\377").toBe("\xff");
  expect("\400").toBe("\x20" + "0");
  expect("\08").toBe("\x00" + "8");
});

test("sloppy strings cook a legacy octal escape before a line continuation", () => {
  expect("\1\
x").toBe(String.fromCharCode(1) + "x");
});

test("sloppy strings cook \\8 after a line continuation", () => {
  expect("\
\8x").toBe("8x");
});
