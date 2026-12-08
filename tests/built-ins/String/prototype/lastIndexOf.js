/*---
description: String.prototype.lastIndexOf works correctly
features: [String.prototype.lastIndexOf]
---*/

import {
  createChurningPosition,
  createCoercedSearch,
  createCollectingPosition,
} from "./helpers/search-gc-fixtures.js";

describe("String.prototype.lastIndexOf", () => {
  test("finds last occurrence", () => {
    expect("hello world hello".lastIndexOf("hello")).toBe(12);
    expect("hello world hello".lastIndexOf("world")).toBe(6);
  });

  test("returns -1 when not found", () => {
    expect("hello".lastIndexOf("xyz")).toBe(-1);
  });

  test("searches backwards from position", () => {
    expect("hello world hello".lastIndexOf("hello", 1)).toBe(0);
    expect("hello world hello".lastIndexOf("hello", 12)).toBe(12);
  });

  test("empty search string returns position or length", () => {
    expect("hello".lastIndexOf("")).toBe(5);
    expect("hello".lastIndexOf("", 3)).toBe(3);
  });

  test("single character search", () => {
    expect("abcabc".lastIndexOf("c")).toBe(5);
    expect("abcabc".lastIndexOf("a")).toBe(3);
  });

  test("empty string search in empty string", () => {
    expect("".lastIndexOf("")).toBe(0);
  });

  test("treats NaN position as searching from the end", () => {
    expect("ababa".lastIndexOf("a", NaN)).toBe(4);
    expect("ababa".lastIndexOf("ba", "not-a-number")).toBe(3);
  });

  test("clamps Infinity position to the end of the string", () => {
    expect("ababa".lastIndexOf("a", Infinity)).toBe(4);
    expect("ababa".lastIndexOf("ba", Infinity)).toBe(3);
  });

  test("clamps negative Infinity position to 0", () => {
    expect("ababa".lastIndexOf("a", -Infinity)).toBe(0);
    expect("ababa".lastIndexOf("b", -Infinity)).toBe(-1);
  });

  test("converts an object position through valueOf", () => {
    expect("ababa".lastIndexOf("a", { valueOf() { return 2; } })).toBe(2);
    expect("ababa".lastIndexOf("a", { valueOf() { return NaN; } })).toBe(4);
  });

  test("coerces a non-string search value to string", () => {
    expect("a123b123c".lastIndexOf(123)).toBe(5);
    expect("a123b123c".lastIndexOf({ toString() { return "123"; } }, 4)).toBe(1);
    expect("xxundefinedyy".lastIndexOf(undefined)).toBe(2);
  });

  test("searches for \"undefined\" when called without a search string", () => {
    expect("undefined".lastIndexOf()).toBe(0);
    expect("undefined undefined".lastIndexOf()).toBe(10);
    expect("x".lastIndexOf()).toBe(-1);
  });

  test("keeps a runtime search string when converting position runs garbage collection", () => {
    const { position, lastIndex } = createChurningPosition(100);
    const haystack = "abc-s" + 10 + "-xyz";
    const search = "s" + 10;
    expect(haystack.lastIndexOf(search, position)).toBe(4);
    expect(lastIndex()).toBe(199);
  });

  test("keeps a coerced non-string search argument when converting position runs garbage collection", () => {
    const { position, lastSink } = createCollectingPosition(100);
    const search = createCoercedSearch("s", 42);
    const haystack = "abc-s" + 42 + "-xyz";
    Goccia.gc();
    expect(haystack.lastIndexOf(search, position)).toBe(4);
    expect(lastSink()).toBe("zzzzzzzz-1");
  });
});
