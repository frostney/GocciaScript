/*---
description: String.prototype.startsWith works correctly
features: [String.prototype.startsWith]
---*/

import {
  createChurningPosition,
  createCoercedSearch,
  createCollectingPosition,
} from "./helpers/search-gc-fixtures.js";

describe("String.prototype.startsWith", () => {
  test("basic matching", () => {
    expect("hello world".startsWith("hello")).toBe(true);
    expect("hello world".startsWith("world")).toBe(false);
  });

  test("with position argument", () => {
    expect("hello world".startsWith("world", 6)).toBe(true);
    expect("hello world".startsWith("hello", 1)).toBe(false);
  });

  test("empty search string always true", () => {
    expect("hello".startsWith("")).toBe(true);
    expect("".startsWith("")).toBe(true);
  });

  test("search string longer than string", () => {
    expect("a".startsWith("ab")).toBe(false);
  });

  test("case sensitive", () => {
    expect("Hello".startsWith("hello")).toBe(false);
  });

  test("throws TypeError for regexp argument", () => {
    expect(() => { "hello".startsWith(/hel/); }).toThrow(TypeError);
  });

  test("throws TypeError for object with Symbol.match truthy", () => {
    expect(() => { "hello".startsWith({ [Symbol.match]: true }); }).toThrow(TypeError);
  });

  test("allows object with Symbol.match false", () => {
    expect("hello".startsWith({ [Symbol.match]: false })).toBe(false);
  });

  test("treats a NaN position as 0", () => {
    expect("abc".startsWith("a", NaN)).toBe(true);
    expect("abc".startsWith("b", NaN)).toBe(false);
    expect("abc".startsWith("a", { valueOf() { return NaN; } })).toBe(true);
  });

  test("searches for \"undefined\" when called without a search string", () => {
    expect("undefined".startsWith()).toBe(true);
    expect("x".startsWith()).toBe(false);
  });

  test("keeps a runtime search string when converting position runs garbage collection", () => {
    const { position, lastIndex } = createChurningPosition(4);
    const haystack = "abc-s" + 10 + "-xyz";
    const search = "s" + 10;
    expect(haystack.startsWith(search, position)).toBe(true);
    expect(lastIndex()).toBe(199);
  });

  test("keeps a coerced non-string search argument when converting position runs garbage collection", () => {
    const { position, lastSink } = createCollectingPosition(4);
    const search = createCoercedSearch("s", 42);
    const haystack = "abc-s" + 42 + "-xyz";
    Goccia.gc();
    expect(haystack.startsWith(search, position)).toBe(true);
    expect(lastSink()).toBe("zzzzzzzz-1");
  });
});
