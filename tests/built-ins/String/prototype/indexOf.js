/*---
description: String.prototype.indexOf works correctly
features: [String.prototype.indexOf]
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
  middleChange,
  overlappingMatches,
  periodicDouble,
  periodicSingle,
  plainIndexOf,
  range,
  searchGrowth,
} from "./helpers/search-cost-fixtures.js";

describe("String.prototype.indexOf", () => {
  test("finds substring from beginning", () => {
    expect("hello world".indexOf("hello")).toBe(0);
    expect("hello world".indexOf("world")).toBe(6);
  });

  test("returns -1 when not found", () => {
    expect("hello world".indexOf("xyz")).toBe(-1);
  });

  test("searches from position", () => {
    expect("hello world".indexOf("hello", 1)).toBe(-1);
    expect("hello hello".indexOf("hello", 1)).toBe(6);
  });

  test("empty search string returns position", () => {
    expect("hello".indexOf("")).toBe(0);
    expect("hello".indexOf("", 3)).toBe(3);
  });

  test("empty search string beyond length returns length", () => {
    expect("hello".indexOf("", 100)).toBe(5);
  });

  test("negative position treated as 0", () => {
    expect("hello".indexOf("h", -5)).toBe(0);
  });

  test("position beyond length returns -1", () => {
    expect("hello".indexOf("h", 100)).toBe(-1);
  });

  test("finds single character", () => {
    expect("abcde".indexOf("c")).toBe(2);
    expect("aaa".indexOf("a")).toBe(0);
  });

  test("empty string indexOf empty string", () => {
    expect("".indexOf("")).toBe(0);
  });

  test("empty string indexOf non-empty returns -1", () => {
    expect("".indexOf("a")).toBe(-1);
  });

  test("a position of 2^32 or more is past the end, never wrapped to 32 bits", () => {
    // ES2026 §22.1.3.9: the position is clamped to the string's length, so nothing is found past it
    expect("ababa".indexOf("ba", 4294967296)).toBe(-1);
    expect("ababa".indexOf("ba", 4294967297)).toBe(-1);
    expect("ababa".indexOf("ba", 2 ** 53)).toBe(-1);
    expect("ababa".indexOf("", 4294967296)).toBe(5);
  });

  test("treats a NaN position as 0", () => {
    expect("abca".indexOf("a", NaN)).toBe(0);
    expect("abca".indexOf("a", { valueOf() { return NaN; } })).toBe(0);
  });

  test("searches for \"undefined\" when called without a search string", () => {
    expect("undefined".indexOf()).toBe(0);
    expect("an undefined".indexOf()).toBe(3);
    expect("x".indexOf()).toBe(-1);
  });

  test("keeps a runtime search string when converting position runs garbage collection", () => {
    const { position, lastIndex } = createChurningPosition(0);
    const haystack = "abc-s" + 10 + "-xyz";
    const search = "s" + 10;
    expect(haystack.indexOf(search, position)).toBe(4);
    expect(lastIndex()).toBe(199);
  });

  test("keeps a coerced non-string search argument when converting position runs garbage collection", () => {
    const { position, lastSink } = createCollectingPosition(0);
    const search = createCoercedSearch("s", 42);
    const haystack = "abc-s" + 42 + "-xyz";
    Goccia.gc();
    expect(haystack.indexOf(search, position)).toBe(4);
    expect(lastSink()).toBe("zzzzzzzz-1");
  });

  test("matches a plain search over generated repetitive strings, lone surrogates, and all positions", () => {
    const corpus = buildDifferentialCorpus();
    for (const [text, search] of corpus) {
      const positions =
        text.length <= 25
          ? [-2, -1, ...range(text.length + 3), NaN, Infinity, -Infinity]
          : [-5, 0, 1, Math.floor(text.length / 2), text.length - search.length, text.length, text.length + 5];
      for (const pos of positions) {
        expect(text.indexOf(search, pos)).toBe(plainIndexOf(text, search, pos));
      }
      expect(text.indexOf("", -1)).toBe(0);
      expect(text.indexOf("", text.length + 5)).toBe(text.length);
    }
  });
});

describe.runIf(typeof Goccia !== "undefined")("String.prototype.indexOf search cost", () => {
  const run = (h, p) => h.indexOf(p);

  test("periodic single-character search stays linear", () => {
    expect(searchGrowth(periodicSingle, 5000, 50000, run)).toBeLessThan(30);
  });

  test("periodic two-character search stays linear", () => {
    expect(searchGrowth(periodicDouble, 5000, 50000, run)).toBeLessThan(30);
  });

  test("middle-mismatch repetitive search stays linear", () => {
    expect(searchGrowth(middleChange, 5000, 50000, run)).toBeLessThan(30);
  });

  test("second-half-repeat with one change stays linear", () => {
    expect(searchGrowth(halfRepeatOneChange, 5000, 50000, run)).toBeLessThan(30);
  });

  test("Fibonacci word search stays linear", () => {
    expect(searchGrowth(fibonacciMiss, 5000, 50000, run)).toBeLessThan(30);
  });

  test("overlapping repetitive matches stay linear", () => {
    expect(searchGrowth(overlappingMatches, 5000, 50000, run)).toBeLessThan(30);
  });
});
