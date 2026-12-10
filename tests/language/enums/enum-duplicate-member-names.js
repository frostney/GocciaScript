/*---
description: An enum may not have two members of the same name, compared as string values
features: [enum-declaration]
---*/

// TC39 proposal-enum, Enum Member Names: "An enum may not have duplicate
// member names." The refused spellings (A and "A", escapes, reserved words,
// __proto__, three members of one name) are positioned SyntaxErrors in
// scripts/test-cli-parser.ts; this file covers a module that declares one and
// the names that look alike but are different strings.

test("a module that declares an enum with two members of one name fails to load with a SyntaxError", async () => {
  await expect(import("./helpers/duplicate-member-enum.js")).rejects.toThrow(SyntaxError);
});

test("no statement of a module with such an enum runs", async () => {
  try {
    await import("./helpers/duplicate-member-enum.js");
  } catch {}

  expect(globalThis.duplicateMemberEnumRan).toBe(undefined);
});

test("names that differ only in case are two members", () => {
  enum E { a = 1, A = 2 }

  expect([...E]).toEqual([["a", 1], ["A", 2]]);
});

test("a precomposed and a decomposed e with acute accent written as strings are two members", () => {
  enum E { "\u00e9" = 1, "e\u0301" = 2 }

  expect([...E]).toEqual([["\u00e9", 1], ["e\u0301", 2]]);
});

test("a precomposed and a decomposed e with acute accent written as identifiers are two members", () => {
  enum E { \u00e9 = 1, e\u0301 = 2 }

  expect([...E]).toEqual([["\u00e9", 1], ["e\u0301", 2]]);
});

test("numeric strings with different digits are two members", () => {
  enum E { "1" = 1, "01" = 2 }

  expect([...E]).toEqual([["1", 1], ["01", 2]]);
});

test("two different lone surrogates are two members", () => {
  enum E { "\uD800" = 1, "\uDC00" = 2 }

  expect([...E]).toEqual([["\uD800", 1], ["\uDC00", 2]]);
});

test("a member may have the name of a variable outside the enum", () => {
  const A = 5;
  enum E { A = 1, B = A + 1 }

  expect([A, ...E]).toEqual([5, ["A", 1], ["B", 2]]);
});

test("two enums may each have a member of the same name", () => {
  enum E { A = 1 }
  enum F { A = 2 }

  expect([E.A, F.A]).toEqual([1, 2]);
});
