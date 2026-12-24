/*---
description: String.prototype.includes works correctly
features: [String.prototype.includes]
---*/

import {
  createChurningPosition,
  createCoercedSearch,
  createCollectingPosition,
} from "./helpers/search-gc-fixtures.js";
import {
  buildDifferentialCorpus,
  fibonacciMiss,
  halfRepeatOneChange,
  periodicSingle,
  plainIncludes,
  range,
  searchGrowth,
} from "./helpers/search-cost-fixtures.js";

describe("String.prototype.includes", () => {
  test("finds substring", () => {
    expect("hello world".includes("hello")).toBe(true);
    expect("hello world".includes("world")).toBe(true);
    expect("hello world".includes("xyz")).toBe(false);
  });

  test("with position argument", () => {
    expect("hello world".includes("hello", 1)).toBe(false);
    expect("hello world".includes("world", 6)).toBe(true);
    expect("hello world".includes("o", 4)).toBe(true);
  });

  test("position beyond string length", () => {
    expect("hello world".includes("hello", 12)).toBe(false);
  });

  test("empty search string always found", () => {
    expect("hello".includes("")).toBe(true);
    expect("hello".includes("", 100)).toBe(true);
    expect("".includes("")).toBe(true);
  });

  test("case sensitive", () => {
    expect("Hello".includes("hello")).toBe(false);
  });

  test("empty string does not include non-empty", () => {
    expect("".includes("a")).toBe(false);
  });

  test("has correct name and length", () => {
    expect(String.prototype.includes.name).toBe("includes");
    expect(String.prototype.includes.length).toBe(1);
  });

  test("throws TypeError for regexp argument", () => {
    expect(() => { "hello".includes(/ell/); }).toThrow(TypeError);
  });

  test("throws TypeError for object with Symbol.match truthy", () => {
    expect(() => { "hello".includes({ [Symbol.match]: true }); }).toThrow(TypeError);
  });

  test("allows object with Symbol.match false", () => {
    expect("hello".includes({ [Symbol.match]: false })).toBe(false);
  });

  test("a position of 2^32 or more is past the end, never wrapped to 32 bits", () => {
    // ES2026 §22.1.3.8: the position is clamped to the string's length, so nothing is found past it
    expect("ababa".includes("ba", 4294967296)).toBe(false);
    expect("ababa".includes("ba", 4294967297)).toBe(false);
    expect("ababa".includes("ba", 2 ** 53)).toBe(false);
    expect("ababa".includes("", 4294967296)).toBe(true);
  });

  test("treats a NaN position as 0", () => {
    expect("abc".includes("a", NaN)).toBe(true);
    expect("abc".includes("a", { valueOf() { return NaN; } })).toBe(true);
  });

  test("searches for \"undefined\" when called without a search string", () => {
    expect("undefined".includes()).toBe(true);
    expect("x".includes()).toBe(false);
  });

  test("keeps a runtime search string when converting position runs garbage collection", () => {
    const { position, lastIndex } = createChurningPosition(0);
    const haystack = "abc-s" + 10 + "-xyz";
    const search = "s" + 10;
    expect(haystack.includes(search, position)).toBe(true);
    expect(lastIndex()).toBe(199);
  });

  test("keeps a coerced non-string search argument when converting position runs garbage collection", () => {
    const { position, lastSink } = createCollectingPosition(0);
    const search = createCoercedSearch("s", 42);
    const haystack = "abc-s" + 42 + "-xyz";
    Goccia.gc();
    expect(haystack.includes(search, position)).toBe(true);
    expect(lastSink()).toBe("zzzzzzzz-1");
  });

  test("matches a plain search over generated repetitive strings, lone surrogates, and all positions", () => {
    const corpus = buildDifferentialCorpus();
    for (const [text, search] of corpus) {
      const positions =
        text.length <= 25
          ? [-2, -1, ...range(text.length + 3), NaN, Infinity]
          : [-5, 0, Math.floor(text.length / 2), text.length - search.length, text.length + 5];
      for (const pos of positions) {
        expect(text.includes(search, pos)).toBe(plainIncludes(text, search, pos));
      }
      expect(text.includes("", -1)).toBe(true);
      expect(text.includes("", text.length + 5)).toBe(true);
    }
  });
});

describe.runIf(typeof Goccia !== "undefined")("String.prototype.includes search cost", () => {
  const run = (h, p) => h.includes(p);

  test("periodic single-character search stays linear", () => {
    expect(searchGrowth(periodicSingle, 5000, 50000, run)).toBeLessThan(30);
  });

  test("second-half-repeat with one change stays linear", () => {
    expect(searchGrowth(halfRepeatOneChange, 5000, 50000, run)).toBeLessThan(30);
  });

  test("Fibonacci word search stays linear", () => {
    expect(searchGrowth(fibonacciMiss, 5000, 50000, run)).toBeLessThan(30);
  });
});
