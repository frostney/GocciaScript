/*---
description: A character class matches each of its members, however many ranges it is written with and in whatever order
features: [RegExp, Unicode]
---*/

// ES2026 §22.2.2.9 CompileToCharSet sets no limit on a class. The compiler used
// to hold 4,096 ranges and drop a single character past them without an error,
// or refuse the pattern for a property past them (#3834).

// Every second code point from U+4E00, so that no two members touch.
const member = (i) => String.fromCodePoint(0x4e00 + 2 * i);
const neighbour = (i) => String.fromCodePoint(0x4e01 + 2 * i);
const COUNT = 6000;
const indexes = Array.from({ length: COUNT }, (_, i) => i);
const orders = [
  ["ascending", (i) => i],
  ["descending", (i) => COUNT - 1 - i],
  // 3,571 and 6,000 share no factor, so each index appears once.
  ["scattered", (i) => (i * 3571) % COUNT],
];
const flagSets = ["", "u", "v", "i", "iu", "iv"];

describe("a class of 6,000 single characters", () => {
  test.each(orders)("matches every member written %s", (_, place) => {
    const members = indexes.map((i) => member(place(i))).join("");
    for (const flags of flagSets) {
      const inside = new RegExp("^[" + members + "]$", flags);
      expect(indexes.filter((i) => !inside.test(member(i)))).toEqual([]);
      expect(indexes.filter((i) => inside.test(neighbour(i)))).toEqual([]);
      const outside = new RegExp("^[^" + members + "]$", flags);
      expect(indexes.filter((i) => outside.test(member(i)))).toEqual([]);
      expect(outside.test(neighbour(0))).toBe(true);
    }
  });

  test("matches a member written as a range, an escape or a class escape after them", () => {
    const members = indexes.map(member).join("");
    for (const flags of flagSets) {
      const pattern = new RegExp("^[" + members + "\\x61-\\x66\\d\\s]$", flags);
      expect(["a", "c", "f", "0", "9", " "].filter((c) => !pattern.test(c))).toEqual([]);
      expect(pattern.test("g")).toBe(false);
    }
  });

  test("keeps the characters that case folding adds", () => {
    const members = indexes.map(member).join("");
    expect(new RegExp("^[" + members + "k]$", "i").test("K")).toBe(true);
    expect(new RegExp("^[" + members + "k]$", "i").test("\u212A")).toBe(false);
    for (const flags of ["iu", "iv"]) {
      const pattern = new RegExp("^[" + members + "k]$", flags);
      expect(["k", "K", "\u212A"].filter((c) => !pattern.test(c))).toEqual([]);
    }
  });
});

describe("a class of many properties", () => {
  const properties =
    "\\p{L}\\p{N}\\p{P}\\p{S}\\p{Z}\\p{M}\\p{Alphabetic}\\p{ID_Start}\\p{ID_Continue}\\p{Lowercase}\\p{Uppercase}";

  test("compiles and matches in each unicode mode", () => {
    for (const flags of ["u", "v", "iu", "iv"]) {
      const inside = new RegExp("^[" + properties + "]$", flags);
      expect(["a", "Z", "0", "!", "+", " ", "\u0301", "\u4E00"].filter((c) => !inside.test(c))).toEqual([]);
      expect(inside.test("\0")).toBe(false);
      const outside = new RegExp("^[^" + properties + "]$", flags);
      expect(outside.test("a")).toBe(false);
      expect(outside.test("\0")).toBe(true);
    }
  });

  test("matches an emoji whether the emoji property stands first or last", () => {
    const emoji = "\u{1FAF8}";
    expect(new RegExp("^[" + properties + "\\p{RGI_Emoji}]$", "v").test(emoji)).toBe(true);
    expect(new RegExp("^[\\p{RGI_Emoji}" + properties + "]$", "v").test(emoji)).toBe(true);
  });

  test("a property named many times is the property", () => {
    const pattern = new RegExp("^[" + "\\p{L}\\P{L}".repeat(200) + "]$", "u");
    expect(pattern.test("a")).toBe(true);
    expect(pattern.test("\0")).toBe(true);
    const letters = new RegExp("^[" + "\\p{L}".repeat(200) + "]$", "u");
    expect(letters.test("a")).toBe(true);
    expect(letters.test("1")).toBe(false);
  });
});

describe("set operations on classes of 6,000 characters", () => {
  const members = indexes.map(member).join("");
  const even = indexes.filter((i) => i % 2 === 0).map(member).join("");

  test("an intersection keeps the shared members", () => {
    const both = new RegExp("^[[" + members + "]&&[" + even + "]]$", "v");
    expect(indexes.filter((i) => both.test(member(i)) !== (i % 2 === 0))).toEqual([]);
  });

  test("a subtraction drops the members on its right", () => {
    const rest = new RegExp("^[[" + members + "]--[" + even + "]]$", "v");
    expect(indexes.filter((i) => rest.test(member(i)) !== (i % 2 === 1))).toEqual([]);
  });

  test("a chain of 3,000 subtractions drops each operand", () => {
    const chain = indexes.filter((i) => i % 2 === 0).map((i) => "--" + member(i)).join("");
    for (const flags of ["v", "iv"]) {
      const rest = new RegExp("^[[" + members + "]" + chain + "]$", flags);
      expect(indexes.filter((i) => rest.test(member(i)) !== (i % 2 === 1))).toEqual([]);
    }
  });

  test("a complement nested in a class matches the characters outside it", () => {
    const pattern = new RegExp("^[[^" + members + "]" + member(5) + "]$", "v");
    expect(pattern.test(neighbour(0))).toBe(true);
    expect(pattern.test(member(5))).toBe(true);
    expect(pattern.test(member(6))).toBe(false);
  });
});

describe("set operations on 6,000 strings", () => {
  const string = (i) => member(i) + "x";
  const disjunction = (strings) => "\\q{" + strings.join("|") + "}";
  const isEven = (i) => i % 2 === 0;
  const all = indexes.map((i) => string((i * 3571) % COUNT));
  const even = indexes.filter(isEven).map(string).reverse();

  test("an intersection keeps the shared strings, a subtraction the others", () => {
    for (const flags of ["v", "iv"]) {
      const both = new RegExp("^[" + disjunction(all) + "&&" + disjunction(even) + "]$", flags);
      expect(indexes.filter((i) => both.test(string(i)) !== isEven(i))).toEqual([]);
      const rest = new RegExp("^[" + disjunction(all) + "--" + disjunction(even) + "]$", flags);
      expect(indexes.filter((i) => rest.test(string(i)) === isEven(i))).toEqual([]);
    }
  });

  test("a chain of 3,000 subtractions drops each string", () => {
    const chain = even.map((each) => "--" + disjunction([each])).join("");
    const rest = new RegExp("^[" + disjunction(all) + chain + "]$", "v");
    expect(indexes.filter((i) => rest.test(string(i)) === isEven(i))).toEqual([]);
  });
});

test("set operations on strings compare the whole string", () => {
  const subjects = ["", "a", "b", "ab", "ba", "abc", "abd", "ABC", "\u{1F600}\u{1F601}", "\u{1F600}\u{1F602}"];
  const matched = (source, flags = "v") => {
    const pattern = new RegExp("^" + source + "$", flags);
    return subjects.filter((each) => pattern.test(each));
  };
  const all = "\\q{abd|b||ab|abc|a|ba|ab|\\u{1F600}\\u{1F602}|\\u{1F600}\\u{1F601}}";
  expect(matched(`[${all}&&\\q{abc|ab|zz|a}]`)).toEqual(["a", "ab", "abc"]);
  expect(matched(`[${all}--\\q{abc|ab|zz|a}]`)).toEqual([
    "", "b", "ba", "abd", "\u{1F600}\u{1F601}", "\u{1F600}\u{1F602}",
  ]);
  expect(matched(`[${all}--\\q{\\u{1F600}\\u{1F601}|}]`)).toEqual([
    "a", "b", "ab", "ba", "abc", "abd", "\u{1F600}\u{1F602}",
  ]);
  expect(matched(`[${all}&&\\q{ab||ABC|ba}&&\\q{|ba|ab}&&\\q{ab|}]`)).toEqual(["", "ab"]);
  expect(matched(`[${all}&&\\q{ab||ABC|ba}]`, "iv")).toEqual(["", "ab", "ba", "abc", "ABC"]);
  expect(matched(`[${all}--\\q{ABC}--\\q{|abd}--[ab]]`, "iv")).toEqual([
    "ab", "ba", "\u{1F600}\u{1F601}", "\u{1F600}\u{1F602}",
  ]);
  expect(matched(`[${all}&&[a-z]]`)).toEqual(["a", "b"]);
});

test("the longest string left by a set operation is tried first", () => {
  expect(/[\q{a|ab|abc|abcd|x|abcde}--\q{abcd|x}]/v.exec("abcdx")[0]).toBe("abc");
  expect(/[\q{a|ab|abc|abcd}&&\q{abc|ab|a}]d?/v.exec("abcd")[0]).toBe("abcd");
  expect(/[\q{a|ab|abc|abcd}&&\q{abc|ab|a}]cd/v.exec("abcd")[0]).toBe("abcd");
});

test("set operations combine more than two operands", () => {
  const matched = (source, flags = "v") => {
    const pattern = new RegExp("^" + source + "$", flags);
    return ["a", "b", "c", "k", "K", "\u212A", "5", "_"].filter((c) => pattern.test(c)).join("");
  };
  expect(matched("[\\w&&[a-c5]&&[^b]]")).toBe("ac5");
  expect(matched("[\\w--[a-c]--\\d]")).toBe("kK_");
  expect(matched("[\\w--[a-c]--\\d]", "iv")).toBe("kK\u212A_");
  expect(matched("[\\w--k]", "iv")).toBe("abc5_");
  expect(matched("[\\w&&\\P{Lowercase}&&[^_]]")).toBe("K5");
  expect(matched("[a&&b]")).toBe("");
  expect(matched("[[]--a]")).toBe("");
});

test("a range keeps its ends whatever number of members stands before it", () => {
  for (const count of Array.from({ length: 70 }, (_, i) => i)) {
    const before = indexes.slice(0, count).map(member).join("");
    for (const flags of ["", "u"]) {
      const pattern = new RegExp("^[" + before + "a-\\x66\\x70-t\\d]$", flags);
      expect("abfpt05".split("").filter((c) => !pattern.test(c))).toEqual([]);
      expect("`gou".split("").filter((c) => pattern.test(c))).toEqual([]);
      expect(indexes.slice(0, count).filter((i) => !pattern.test(member(i)))).toEqual([]);
    }
  }
});

describe("a dash in a class", () => {
  const matched = (source) => {
    const pattern = new RegExp("^[" + source + "]$");
    return ["-", "0", "9", "a", "m", "z", ":"].filter((c) => pattern.test(c)).join("");
  };

  // ES2026 §B.1.2.8.1 CharacterRangeOrUnion(regexpRecord, charSet, otherSet)
  test.each([
    ["\\d-z", "-09z"],
    ["a-\\d", "-09a"],
    ["\\x61-\\d", "-09a"],
    ["\\d-\\d", "-09"],
  ])("without the u flag, [%s] has both sides and the dash", (source, expected) => {
    expect(matched(source)).toBe(expected);
  });

  test.each([
    ["\\d-a-z", "-09az"],
    ["a-\\d-z", "-09az"],
    ["\\d-\\d-z", "-09z"],
  ])("without the u flag, the second dash of [%s] makes no range", (source, expected) => {
    expect(matched(source)).toBe(expected);
  });

  test("is a member at the end of a class", () => {
    expect(matched("\\d-")).toBe("-09");
    expect(matched("a-")).toBe("-a");
  });

  test.each(["[\\d-z]", "[a-\\d]", "[\\x61-\\p{L}]"])(
    "with the u flag, %s is a SyntaxError",
    (source) => {
      expect(() => new RegExp(source, "u")).toThrow(SyntaxError);
    },
  );

  test("a range out of order is a SyntaxError", () => {
    expect(() => new RegExp("[z-\\x61]")).toThrow(SyntaxError);
  });
});
