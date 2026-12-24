/*---
description: String.prototype.split works correctly
features: [String.prototype.split]
---*/

import { builtText, flatText, TEXT_LENGTH } from "./helpers/built-strings.js";
import {
  buildDifferentialCorpus,
  manyNearMatches,
  periodicSingle,
  plainSplit,
  searchGrowth,
} from "./helpers/search-cost-fixtures.js";

test("String.prototype.split splits strings", () => {
  const str = "hello world";
  expect(str.split(" ")).toEqual(["hello", "world"]);
  expect("a-b-c".split("-")).toEqual(["a", "b", "c"]);
  expect(str.split("")).toEqual([
    "h",
    "e",
    "l",
    "l",
    "o",
    " ",
    "w",
    "o",
    "r",
    "l",
    "d",
  ]);
  expect("  hello world  ".split(" ")).toEqual([
    "",
    "",
    "hello",
    "world",
    "",
    "",
  ]);
});

test("String.prototype.split with spaces and empty strings", () => {
  const str = "  hello world  ";
  expect(str.split(" ")).toEqual(["", "", "hello", "world", "", ""]);
  expect("".split("")).toEqual([]);
  expect("".split(" ")).toEqual([""]);
  expect(" ".split("")).toEqual([" "]);
  expect("  ".split("")).toEqual([" ", " "]);
});

test("String.prototype.split with limits", () => {
  expect("a,b,c,d".split(",", 2)).toEqual(["a", "b"]);
  expect("a,b,c,d".split(",", 0)).toEqual([]);
  expect("hello world".split("", 3)).toEqual(["h", "e", "l"]);
  expect("one-two-three".split("-", 1)).toEqual(["one"]);
});

test("String.prototype.split edge cases", () => {
  expect("hello".split(null)).toEqual(["hello"]);
  expect("hello".split(undefined)).toEqual(["hello"]);
  expect("hello".split(0)).toEqual(["hello"]);
  expect("hello".split(2)).toEqual(["hello"]);
  expect("hello".split(NaN)).toEqual(["hello"]);
  expect("hello".split(Infinity)).toEqual(["hello"]);
  expect("hello".split(-Infinity)).toEqual(["hello"]);
  expect("hello".split(true)).toEqual(["hello"]);
  expect("hello".split(false)).toEqual(["hello"]);
  expect("hello".split({})).toEqual(["hello"]);
  expect("hello".split([])).toEqual(["h", "e", "l", "l", "o"]);
});

test("String.prototype.split with limits and edge cases", () => {
  expect("".split("", 5)).toEqual([]);
  expect("abc".split("", 0)).toEqual([]);
  expect("a,b,c".split(",", 10)).toEqual(["a", "b", "c"]);
  expect("a,b,c".split(",", undefined)).toEqual(["a", "b", "c"]);
  expect("a,b,c".split(",", NaN)).toEqual([]);
  expect("a,b,c".split(",", Infinity)).toEqual([]);
  expect("a,b,c".split(",", -Infinity)).toEqual([]);
  expect("a,b,c".split(",", 4294967297)).toEqual(["a"]);
  expect("a,b,c".split(",", -4294967295)).toEqual(["a"]);
});

test("String.prototype.split converts large limits modulo 2^32 (ToUint32)", () => {
  const cases = [
    [2 ** 32, 0],
    [-(2 ** 32), 0],
    [2 ** 53, 0],
    [-(2 ** 53), 0],
    [2 ** 53 + 2, 2],
    [-(2 ** 53) - 2, 2],
    [2 ** 63, 0],
    [-(2 ** 63), 0],
    [2 ** 63 + 2048, 2],
    [-(2 ** 63) - 4096, 2],
    [2 ** 64, 0],
    [-(2 ** 64), 0],
    [Infinity, 0],
    [-Infinity, 0],
    [NaN, 0],
  ];
  for (const [limit, expectedLength] of cases) {
    expect("a,b".split(",", limit).length).toBe(expectedLength);
    expect(/,/[Symbol.split]("a,b", limit).length).toBe(expectedLength);
  }
});

test("String.prototype.split supports regex separators", () => {
  expect("a,b;c".split(/[;,]/)).toEqual(["a", "b", "c"]);
  expect("ab1cd2".split(/(\d)/)).toEqual(["ab", "1", "cd", "2", ""]);
  expect("a,b,c".split(/,/, 2)).toEqual(["a", "b"]);
  expect("a,b,c".split(/,/, undefined)).toEqual(["a", "b", "c"]);
  expect("a,b,c".split(/,/, Infinity)).toEqual([]);
  expect("ab".split(/(?:)/)).toEqual(["a", "b"]);
});

test("String.prototype.split dispatches through Symbol.split", () => {
  const splitter = {
    [Symbol.split](input, limit) {
      expect(input).toBe("abc");
      expect(limit).toBe(2);
      return ["custom", "split"];
    },
  };

  expect("abc".split(splitter, 2)).toEqual(["custom", "split"]);
});

test("Symbol.split fires before ToString on the receiver (ES2026 §22.1.3.23 step 2)", () => {
  let poisoned = false;
  let splitterFired = false;
  const poison = { toString() { poisoned = true; return ""; } };
  const splitter = {
    [Symbol.split]() { splitterFired = true; return []; },
  };
  "".split.call(poison, splitter);
  expect(splitterFired).toBe(true);
  expect(poisoned).toBe(false);
});

test("Symbol.split receives O directly, not a stringified copy", () => {
  const receiver = { tag: "unique-receiver" };
  let receivedThis;
  const splitter = {
    [Symbol.split](o) { receivedThis = o; return []; },
  };
  "".split.call(receiver, splitter);
  expect(receivedThis).toBe(receiver);
});

test("split throws TypeError when called on null or undefined", () => {
  expect(() => "".split.call(null, ",")).toThrow(TypeError);
  expect(() => "".split.call(undefined, ",")).toThrow(TypeError);
});

const hasGocciaGc =
  typeof Goccia !== "undefined" && typeof Goccia.gc === "function";

// Power-of-two UTF-16 string lengths for probing and filling the nursery without
// assuming the 8 MiB default. Each string cell is 24 + chars * 2 bytes; after 64
// cells of size C fit without collecting, the nursery holds at least 64 * C bytes,
// so the next size 2 * C stays below the 1/16 nursery direct-to-old-space cutoff.
const nurseryChunkChars = [
  8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096, 8192, 16384, 32768, 65536,
  131072, 262144, 524288, 1048576,
];
const nurseryChunkCharsDesc = [...nurseryChunkChars].reverse();
const nurseryBatch = Array.from({ length: 64 });
const nurseryRefinePasses = [1, 2, 3, 4];

const stringCellBytes = (chars) => 24 + chars * 2;

const fillNurseryBytes = (targetBytes, maxChunkBytes) => {
  if (targetBytes <= 0) return true;
  const start = Goccia.gc.bytesAllocated;
  let prev = start;
  for (const chars of nurseryChunkCharsDesc) {
    const size = stringCellBytes(chars);
    if (size > maxChunkBytes) continue;
    for (const _ of nurseryBatch) {
      if (prev - start + size > targetBytes) break;
      "x".repeat(chars);
      const cur = Goccia.gc.bytesAllocated;
      if (cur <= prev) return false;
      prev = cur;
    }
  }
  return true;
};

const measureNursery = () => {
  Goccia.gc();
  const base = Goccia.gc.bytesAllocated;
  let prev = base;
  let low = 0;
  let span = 0;
  let collected = false;

  for (const chars of nurseryChunkChars) {
    for (const _ of nurseryBatch) {
      "x".repeat(chars);
      const cur = Goccia.gc.bytesAllocated;
      if (cur <= prev) {
        low = prev - base;
        span = stringCellBytes(chars);
        collected = true;
        break;
      }
      prev = cur;
    }
    if (collected) break;
  }

  if (!collected || low < 1024) return { bytes: low, collected };

  // Narrow [low, low + span] to <= 64 bytes in at most four passes.
  for (const _ of nurseryRefinePasses) {
    if (span <= 64) break;
    const maxSafe = Math.floor(low / 32);
    const wantedStep = Math.max(40, Math.floor(span / 16));
    let stepChars = 8;
    for (const chars of nurseryChunkChars) {
      const size = stringCellBytes(chars);
      if (size <= maxSafe && size <= wantedStep) stepChars = chars;
    }
    Goccia.gc();
    const passBase = Goccia.gc.bytesAllocated;
    let passPrev = passBase;
    for (const chars of nurseryChunkCharsDesc) {
      const size = stringCellBytes(chars);
      if (size > maxSafe) continue;
      for (const _ of nurseryBatch) {
        if (passPrev - passBase + size > low) break;
        "x".repeat(chars);
        const cur = Goccia.gc.bytesAllocated;
        if (cur <= passPrev) {
          low = passPrev - passBase;
          span = size;
          passPrev = -1;
          break;
        }
        passPrev = cur;
      }
      if (passPrev < 0) break;
    }
    if (passPrev < 0) continue;
    for (const _ of nurseryBatch) {
      "x".repeat(stepChars);
      const cur = Goccia.gc.bytesAllocated;
      if (cur <= passPrev) {
        low = passPrev - passBase;
        span = stringCellBytes(stepChars);
        break;
      }
      passPrev = cur;
    }
  }

  return { bytes: low, collected };
};

// Tuned to RegExp split's nursery allocations:
// - 1024 B headroom for plain/limit splits fits the initial result array (~144 B)
//   before the loop starts, then overflows during the 50-60 8-char piece allocations
//   (~2.4-3.4 KiB).
// - 3200 B headroom for the capturing split lands inside the ~1.4 KiB band of
//   30-char capture allocations (88 B each) between the 64- and 128-element array
//   growths, so the collection happens inside the capture allocation rather than
//   before the capture loop re-reads the subject.
const plainSplitHeadroomBytes = 1024;
const captureSplitHeadroomBytes = 3200;
// Minimum measured nursery size (12 KiB) where freed dead filler (nursery - headroom)
// always exceeds the ~6.5 KiB live result so bytesAllocated strictly drops across
// split(). Below it, and under --gc-stress (where every allocation collects and
// measured bytes stay < 1024), the tests check only the split's output and may not
// reach a collection inside the split: a build that reads the subject's length
// through a stale pointer passes the capturing test at a 1 KiB nursery, and all
// three under --gc-stress, which promotes the subject before the split. A nursery
// too large to measure (above about 256 MiB) fails the `collected` assertion.
const minDropAssertNurseryBytes = 12288;

const captureSeparator = ":".repeat(30);
const captureSeparatorRegExp = new RegExp("(" + captureSeparator + ")");

// Splits base + "z" with the nursery filled to headroomBytes below its end, so a
// minor collection runs inside the split while the subject is still young, and
// asserts that it did where the nursery is large enough to tell.
const splitAfterFill = (base, separator, limit, headroomBytes) => {
  const nursery = measureNursery();
  expect(nursery.collected).toBe(true);
  Goccia.gc();
  const input = base + "z";
  const stayedYoung = fillNurseryBytes(
    nursery.bytes - headroomBytes,
    Math.floor(nursery.bytes / 32)
  );
  const before = Goccia.gc.bytesAllocated;
  const parts = input.split(separator, limit);
  const after = Goccia.gc.bytesAllocated;
  if (nursery.bytes >= minDropAssertNurseryBytes) {
    expect(stayedYoung).toBe(true);
    expect(after).toBeLessThan(before);
  }
  return parts;
};

test.runIf(hasGocciaGc)(
  "String.prototype.split with a RegExp returns all pieces when a collection runs mid-split",
  () => {
    const base = "abcdefgh,".repeat(60) + "abcdefgh,";
    const parts = splitAfterFill(base, /,/, undefined, plainSplitHeadroomBytes);
    expect(parts.length).toBe(62);
    expect(parts[0]).toBe("abcdefgh");
    expect(parts[60]).toBe("abcdefgh");
    expect(parts[61]).toBe("z");
  }
);

test.runIf(hasGocciaGc)(
  "String.prototype.split with a capturing RegExp returns all pieces and captures when a collection runs mid-split",
  () => {
    const unit = "a" + captureSeparator;
    const base = unit.repeat(45) + unit;
    const parts = splitAfterFill(
      base,
      captureSeparatorRegExp,
      undefined,
      captureSplitHeadroomBytes
    );
    expect(parts.length).toBe(93);
    expect(parts[0]).toBe("a");
    expect(parts[1]).toBe(captureSeparator);
    expect(parts[91]).toBe(captureSeparator);
    expect(parts[92]).toBe("z");
  }
);

test.runIf(hasGocciaGc)(
  "String.prototype.split with a RegExp and limit returns all pieces up to the limit when a collection runs mid-split",
  () => {
    const base = "abcdefgh,".repeat(60) + "abcdefgh,";
    const parts = splitAfterFill(base, /,/, 50, plainSplitHeadroomBytes);
    expect(parts.length).toBe(50);
    expect(parts[0]).toBe("abcdefgh");
    expect(parts[49]).toBe("abcdefgh");
  }
);

test("String.prototype.split of a string built by concatenation gives the flat string's parts", () => {
  const built = builtText() + "|" + builtText();
  const parts = built.split("|");
  expect(parts.length).toBe(2);
  expect(parts[0].length).toBe(TEXT_LENGTH);
  expect(parts).toEqual((flatText() + "|" + flatText()).split("|"));
});

test("String.prototype.split of a built string keeps the unpaired surrogates of each part", () => {
  const parts = builtText().split("e");
  expect(parts.length).toBe(41);
  expect(parts[0]).toBe("ab\u{1F600}c\uD800d\uDC00");
  expect(parts[39].charCodeAt(5)).toBe(0xd800);
});

test("String.prototype.split matches a plain search over generated repetitive strings and lone surrogates", () => {
  const corpus = buildDifferentialCorpus();
  for (const [text, sep] of corpus) {
    expect(text.split(sep)).toEqual(plainSplit(text, sep, undefined));
    expect(text.split(sep, 2)).toEqual(plainSplit(text, sep, 2));
    expect(text.split(sep, 0)).toEqual([]);
  }
});

describe.runIf(typeof Goccia !== "undefined")("String.prototype.split search cost", () => {
  const run = (h, p) => h.split(p);

  test("periodic single-character separator stays linear", () => {
    expect(searchGrowth(periodicSingle, 5000, 50000, run)).toBeLessThan(30);
  });

  test("a long near match before each match stays linear", () => {
    expect(searchGrowth(manyNearMatches, 5000, 50000, run)).toBeLessThan(30);
  });
});
