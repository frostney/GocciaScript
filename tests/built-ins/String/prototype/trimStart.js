/*---
description: String.prototype.trimStart works correctly
features: [String.prototype.trimStart]
---*/

import { builtText, flatText, TEXT_LENGTH } from "./helpers/built-strings.js";

test("String.prototype.trimStart removes whitespace", () => {
  const str = "  hello world  ";
  expect(str.trimStart()).toBe("hello world  ");
  expect("".trimStart()).toBe("");
  expect(" ".trimStart()).toBe("");
  expect("  ".trimStart()).toBe("");
  expect("  hello world".trimStart()).toBe("hello world");
  expect("hello world  ".trimStart()).toBe("hello world  ");
});

test("String.prototype.trimStart removes ECMAScript Unicode whitespace", () => {
  const whitespace = "\u00A0\u1680\u2000\u2028\u2029\u202F\u205F\u3000\uFEFF";
  expect((whitespace + "hello" + whitespace).trimStart()).toBe(
    "hello" + whitespace
  );
});

test("String.prototype.trimStart coerces non-string receivers", () => {
  expect(String.prototype.trimStart.call(42)).toBe("42");
  expect(String.prototype.trimStart.call(true)).toBe("true");
});

test("String.prototype.trimLeft aliases trimStart", () => {
  expect(String.prototype.trimLeft).toBe(String.prototype.trimStart);
  expect("  hello  ".trimLeft()).toBe("hello  ");
});

test("String.prototype.trimStart of a string built by concatenation equals the flat string's", () => {
  const built = builtText(" \u3000\t");
  const trimmed = built.trimStart();
  expect(trimmed.length).toBe(TEXT_LENGTH);
  expect(trimmed).toBe(flatText(" \u3000\t").trimStart());
});

test("String.prototype.trimStart of a built string with nothing to trim is the same text", () => {
  expect(builtText().trimStart()).toBe(flatText());
});
