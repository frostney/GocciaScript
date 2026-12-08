/*---
description: String.prototype.endsWith works correctly
features: [String.prototype.endsWith]
---*/

import {
  createChurningPosition,
  createCoercedSearch,
  createCollectingPosition,
} from "./helpers/search-gc-fixtures.js";

describe("String.prototype.endsWith", () => {
  test("basic matching", () => {
    expect("hello world".endsWith("world")).toBe(true);
    expect("hello world".endsWith("hello")).toBe(false);
  });

  test("with endPosition argument", () => {
    expect("hello world".endsWith("hello", 5)).toBe(true);
    expect("hello world".endsWith("world", 5)).toBe(false);
  });

  test("empty search string always true", () => {
    expect("hello".endsWith("")).toBe(true);
    expect("".endsWith("")).toBe(true);
  });

  test("search string longer than string", () => {
    expect("a".endsWith("ab")).toBe(false);
  });

  test("case sensitive", () => {
    expect("Hello".endsWith("hello")).toBe(false);
  });

  test("entire string match", () => {
    expect("hello".endsWith("hello")).toBe(true);
  });

  test("throws TypeError for regexp argument", () => {
    expect(() => { "hello".endsWith(/lo/); }).toThrow(TypeError);
  });

  test("throws TypeError for object with Symbol.match truthy", () => {
    expect(() => { "hello".endsWith({ [Symbol.match]: true }); }).toThrow(TypeError);
  });

  test("allows object with Symbol.match false", () => {
    expect("hello".endsWith({ [Symbol.match]: false })).toBe(false);
  });

  test("treats a NaN endPosition as 0 and an undefined one as the length", () => {
    expect("abc".endsWith("c", NaN)).toBe(false);
    expect("abc".endsWith("", NaN)).toBe(true);
    expect("abc".endsWith("c", { valueOf() { return NaN; } })).toBe(false);
    expect("abc".endsWith("c", undefined)).toBe(true);
  });

  test("searches for \"undefined\" when called without a search string", () => {
    expect("undefined".endsWith()).toBe(true);
    expect("x".endsWith()).toBe(false);
  });

  test("keeps a runtime search string when converting endPosition runs garbage collection", () => {
    const haystack = "abc-s" + 10 + "-xyz";
    const { position, lastIndex } = createChurningPosition(haystack.length - 4);
    const search = "s" + 10;
    expect(haystack.endsWith(search, position)).toBe(true);
    expect(lastIndex()).toBe(199);
  });

  test("keeps a coerced non-string search argument when converting endPosition runs garbage collection", () => {
    const haystack = "abc-s" + 42 + "-xyz";
    const { position, lastSink } = createCollectingPosition(haystack.length - 4);
    const search = createCoercedSearch("s", 42);
    Goccia.gc();
    expect(haystack.endsWith(search, position)).toBe(true);
    expect(lastSink()).toBe("zzzzzzzz-1");
  });
});
