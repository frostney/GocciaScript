/*---
description: A search finds its first match wherever it starts, however the start positions before it are skipped
features: [RegExp, Goccia]
---*/

// The skip to the next start position reads several code units at a time, and a long one in blocks of 1,048,576: a
// match is found at each position in a group of code units and around the end of a block. Several of the characters
// before the matches share a byte with a character the search looks for, or come just before or after a line
// terminator.

const FILLS = ["x", "\t", "\u000e", "é", "\u010a", "\u2027", "\u202a", "\u0a0a", "\uff0d", "\u800a"];
const LENGTHS = Array.from({ length: 26 }, (_, i) => i);
const BLOCK_BORDERS = [1048568, 1048575, 1048576, 1048577, 2097152];

const indexes = (pattern, tail) =>
  FILLS.flatMap((fill) => LENGTHS.map((length) => {
    const before = fill.repeat(length);
    const match = pattern.exec(before + tail + before);
    return match === null ? "none" : match.index - length;
  })).filter((distance, i, all) => all.indexOf(distance) === i);

test("the text every match starts with is found at every distance", () => {
  expect(indexes(/from/, "frofrom")).toEqual([3]);
  expect(indexes(/ab/, "aab")).toEqual([1]);
  expect(indexes(/(?<!b)(a)b/u, "baab")).toEqual([2]);
  expect(indexes(/\u2028\u0100/, "\u2028\u2028\u0100")).toEqual([1]);
  expect(indexes(/from/, "fro")).toEqual(["none"]);
});

test("text that differs from the start of every match in one character is passed over", () => {
  expect(indexes(/from/, "xromfxomfrxmfroxfrom")).toEqual([16]);
  expect(indexes(/from/, "frofrfrxm")).toEqual(["none"]);
  expect(indexes(/aac/, "aaaaaac")).toEqual([4]);
  expect(indexes(/options/, "optics optixns options")).toEqual([15]);
});

test("one of a few characters, or of a large set, is found at every distance", () => {
  expect(indexes(/a/, "a")).toEqual([0]);
  expect(indexes(/\u0101/, "\u0101")).toEqual([0]);
  expect(indexes(/[ab]/, "b")).toEqual([0]);
  expect(indexes(/(?:abc|bcd|cde)/, "abbcd")).toEqual([2]);
  expect(indexes(/[a-f]z/, "fafz")).toEqual([2]);
  expect(indexes(/[\u3000-\u4000]/, "\u3000")).toEqual([0]);
  expect(indexes(/abc/i, "abABC")).toEqual([2]);
});

test("a match at the end of the text is found, and one cut off by it is not", () => {
  for (const length of LENGTHS) {
    const before = "x".repeat(length);
    expect(/ab/.exec(before + "ab").index).toBe(length);
    expect(/ab/.exec(before + "a")).toBe(null);
    expect(/a/.exec(before + "a").index).toBe(length);
    expect(/^ab/m.exec(before + "\nab").index).toBe(length + 1);
    expect(/^ab/m.exec(before + "\na")).toBe(null);
    expect(/^$/m.exec("x" + before + "\n").index).toBe(length + 2);
  }
});

test("under the m flag a line starts after each line terminator and nowhere else", () => {
  for (const terminator of ["\n", "\r", "\u2028", "\u2029"]) {
    expect(indexes(/^a/m, "ba" + terminator + "a")).toEqual([3]);
    expect(indexes(/^(?:ab|cd)/m, "a" + terminator + "cb" + terminator + "cd")).toEqual([5]);
    expect(indexes(/^[a-f]/m, "b" + terminator + "za" + terminator + "f").filter((distance) => distance > 0)).toEqual([5]);
  }
  for (const other of ["\v", "\f", "\u0085", "\u2027", "\u202a", "\u0a0a", "\u0d0d", "\u0a00", "\u280a"]) {
    expect(/^a/m.exec("x" + other + "a")).toBe(null);
  }
  expect("a\r\nb\u2028\u2028c\n".match(/^/gm).length).toBe(6);
  expect([..."a\r\nb\n\nc\n".matchAll(/^.?/gm)].map((match) => match.index)).toEqual([0, 2, 3, 5, 6, 8]);
});

test("an optional start, a lookahead and a lookbehind keep every start position", () => {
  expect(indexes(/b?a/, "ba")).toEqual([0]);
  expect(indexes(/(?=ab)[ab]+/, "bab")).toEqual([1]);
  expect(indexes(/(?<=b)a/, "aba")).toEqual([2]);
  expect("xaxb".match(/a?/g)).toEqual(["", "a", "", "", ""]);
  expect("aba".replace(/^b?/gm, "-")).toBe("-aba");
});

test("a unicode search starts at whole characters", () => {
  const pair = "\u{1F600}";
  for (const length of LENGTHS) {
    const before = pair.repeat(length);
    expect(/\ude00/u.exec(before + "a\ude00").index).toBe(length * 2 + 1);
    expect(/\ude00/u.exec(before)).toBe(null);
    expect(/[^\ud83d]a/u.exec(before + pair + "a").index).toBe(length * 2);
  }
});

test("a long skip finds a match around the end of a block", () => {
  for (const length of BLOCK_BORDERS) {
    const before = "x".repeat(length);
    expect(/ab/.exec(before + "aab").index).toBe(length + 1);
    expect(/a/.exec(before + "a").index).toBe(length);
    expect(/[a-f]z/.exec(before + "afz").index).toBe(length + 1);
    expect(/^a/m.exec(before + "\na").index).toBe(length + 1);
    expect(/^a/m.exec(before + "\nba")).toBe(null);
  }
});
