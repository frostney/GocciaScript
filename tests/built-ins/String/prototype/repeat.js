/*---
description: String.prototype.repeat works correctly
features: [String.prototype.repeat]
---*/

import { pattern } from "./helpers/built-strings.js";

test("String.prototype.repeat repeats strings", () => {
  expect("abc".repeat(3)).toBe("abcabcabc");
  expect("x".repeat(0)).toBe("");
  expect("x".repeat(-0)).toBe("");
  expect("x".repeat(0.9)).toBe("");
  expect("x".repeat(-0.9)).toBe("");
  expect("x".repeat(2.9)).toBe("xx");
  expect("test".repeat(1)).toBe("test");
  expect("".repeat(1)).toBe("");
});

test("String.prototype.repeat throws RangeError for negative count", () => {
  expect(() => "abc".repeat(-1)).toThrow(RangeError);
  expect(() => "x".repeat(-5)).toThrow(RangeError);
});

test("String.prototype.repeat throws RangeError for Infinity", () => {
  expect(() => "abc".repeat(Infinity)).toThrow(RangeError);
  expect(() => "x".repeat(-Infinity)).toThrow(RangeError);
});

test.each([2 ** 28, 2 ** 53, 2 ** 62, 2 ** 63, 2 ** 64, 1e300])("a string of %d copies is too long", (count) => {
  expect(() => "ab".repeat(count)).toThrow(RangeError);
  expect(() => "abc".repeat(count)).toThrow(RangeError);
  expect("".repeat(count)).toBe("");
});

test("String.prototype.repeat treats NaN as 0", () => {
  expect("abc".repeat(NaN)).toBe("");
});

// built in pieces: lengths around the 65,536 code units of one, and the copies of what is written already
test.each([1, 2, 3, 1000, 65535, 65536, 65537, 150001])("repeats a string of %i code units", (length) => {
  const text = pattern(length);
  const count = Math.ceil(200000 / length) + 1;
  const repeated = text.repeat(count);
  expect(repeated.length).toBe(length * count);
  const parts = Array.from({ length: count }, (_, i) => repeated.slice(i * length, (i + 1) * length));
  expect(parts.every((part) => part === text)).toBe(true);
});
