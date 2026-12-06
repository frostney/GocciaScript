/*---
description: A control escape inside a RegExp character class matches its control character
features: [RegExp]
---*/

test("an upper-case control letter in a class matches its control character", () => {
  expect(/^[\cJ]$/.test("\n")).toBe(true);
});

test("a lower-case control letter in a class matches its control character", () => {
  expect(/^[\cj]$/.test("\n")).toBe(true);
});

test("a control letter in a class does not match the letter itself", () => {
  expect(/^[\cJ]$/.test("J")).toBe(false);
});

test("a control letter in a class matches in unicode mode", () => {
  expect(/^[\cJ]$/u.test("\n")).toBe(true);
});

test("control letters bound a class range", () => {
  expect(/^[\cA-\cC]$/.test("\x02")).toBe(true);
});

test("a digit after \\c in a class is a control escape outside unicode mode", () => {
  expect(/^[\c1]$/.test("\x11")).toBe(true);
});

test("an underscore after \\c in a class is a control escape outside unicode mode", () => {
  expect(/^[\c_]$/.test("\x1f")).toBe(true);
});

test("\\c before another character in a class matches a backslash and the letter c", () => {
  expect(/^[\c!]+$/.test("\\c!")).toBe(true);
});
