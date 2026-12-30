/*---
description: RegExp v flag (unicodeSets) semantics
features: [RegExp, UnicodeSets]
---*/

// --- Flag acceptance and properties ---

test("v flag accepted in regex literal", () => {
  const re = /abc/v;
  expect(re.unicodeSets).toBe(true);
  expect(re.flags).toBe("v");
});

test("v flag accepted in RegExp constructor", () => {
  const re = new RegExp("abc", "v");
  expect(re.unicodeSets).toBe(true);
  expect(re.flags).toBe("v");
});

test("v flag implies unicode semantics", () => {
  expect(new RegExp("abc", "v").unicode).toBe(false);
  expect(new RegExp("abc", "v").unicodeSets).toBe(true);
});

test("v and u flags are mutually exclusive", () => {
  expect(() => new RegExp("abc", "uv")).toThrow(SyntaxError);
});

test("v flag combined with other flags", () => {
  const re = new RegExp("hello", "giv");
  expect(re.global).toBe(true);
  expect(re.ignoreCase).toBe(true);
  expect(re.unicodeSets).toBe(true);
  expect(re.flags).toBe("giv");
});

test("d and v flags together", () => {
  const re = /abc/dv;
  expect(re.hasIndices).toBe(true);
  expect(re.unicodeSets).toBe(true);
  expect(re.flags).toBe("dv");
});

// --- Basic matching with v flag ---

test("basic character matching with v flag", () => {
  expect(/hello/v.test("hello")).toBe(true);
  expect(/hello/v.test("HELLO")).toBe(false);
});

test("case-insensitive matching with v flag", () => {
  expect(/hello/iv.test("HELLO")).toBe(true);
});

test("character class matching with v flag", () => {
  expect(/^[a-z]+$/v.test("hello")).toBe(true);
  expect(/^[a-z]+$/v.test("HELLO")).toBe(false);
});

test("unicode property escape with v flag", () => {
  expect(new RegExp("^\\p{ASCII}+$", "v").test("hello123")).toBe(true);
  expect(new RegExp("^\\p{Letter}+$", "v").test("hello")).toBe(true);
  expect(new RegExp("\\p{Number}", "v").test("5")).toBe(true);
});

// --- Set intersection (&&) ---

test("intersection of ASCII and Letter matches ASCII letters only", () => {
  const re = new RegExp("[\\p{ASCII}&&\\p{Letter}]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("Z")).toBe(true);
  expect(re.test("1")).toBe(false);
  expect(re.test(" ")).toBe(false);
});

test("intersection of ranges", () => {
  const re = new RegExp("[[a-z]&&[a-f]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("f")).toBe(true);
  expect(re.test("g")).toBe(false);
  expect(re.test("z")).toBe(false);
});

test("intersection of digit ranges", () => {
  const re = new RegExp("[[0-9]&&[0-5]]", "v");
  expect(re.test("3")).toBe(true);
  expect(re.test("5")).toBe(true);
  expect(re.test("6")).toBe(false);
  expect(re.test("9")).toBe(false);
});

test("intersection with character class shorthand", () => {
  const re = new RegExp("[\\w&&[a-z]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("z")).toBe(true);
  expect(re.test("A")).toBe(false);
  expect(re.test("0")).toBe(false);
  expect(re.test("_")).toBe(false);
});

// --- Set subtraction (--) ---

test("subtraction removes vowels from lowercase", () => {
  const re = new RegExp("[[a-z]--[aeiou]]", "v");
  expect(re.test("b")).toBe(true);
  expect(re.test("c")).toBe(true);
  expect(re.test("z")).toBe(true);
  expect(re.test("a")).toBe(false);
  expect(re.test("e")).toBe(false);
  expect(re.test("i")).toBe(false);
  expect(re.test("o")).toBe(false);
  expect(re.test("u")).toBe(false);
});

test("subtraction of digit ranges", () => {
  const re = new RegExp("[[0-9]--[0-4]]", "v");
  expect(re.test("5")).toBe(true);
  expect(re.test("9")).toBe(true);
  expect(re.test("0")).toBe(false);
  expect(re.test("4")).toBe(false);
});

test("subtraction with property escapes", () => {
  const re = new RegExp("[\\p{ASCII}--\\p{Number}]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("!")).toBe(true);
  expect(re.test("5")).toBe(false);
});

// --- Nested character classes ---

test("nested class union", () => {
  const re = new RegExp("[[a-z][A-Z]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("A")).toBe(true);
  expect(re.test("1")).toBe(false);
});

test("nested class with multiple groups", () => {
  const re = new RegExp("[[a-f][0-3]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("f")).toBe(true);
  expect(re.test("0")).toBe(true);
  expect(re.test("3")).toBe(true);
  expect(re.test("g")).toBe(false);
  expect(re.test("4")).toBe(false);
});

test("nested class inside intersection", () => {
  const re = new RegExp("[[a-z]&&[a-f0-9]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("f")).toBe(true);
  expect(re.test("g")).toBe(false);
  expect(re.test("5")).toBe(false);
});

test("nested class inside subtraction", () => {
  const re = new RegExp("[[a-z]--[aeiou]]", "v");
  expect(re.test("b")).toBe(true);
  expect(re.test("a")).toBe(false);
});

// --- String disjunction \q{} ---

test("\\q{} matches multi-codepoint strings", () => {
  const re = new RegExp("[\\q{abc|def}]", "v");
  expect(re.test("abc")).toBe(true);
  expect(re.test("def")).toBe(true);
  expect(re.test("ab")).toBe(false);
  expect(re.test("a")).toBe(false);
});

test("\\q{} with single-codepoint alternatives", () => {
  const re = new RegExp("[\\q{a|b|c}]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("b")).toBe(true);
  expect(re.test("c")).toBe(true);
  expect(re.test("d")).toBe(false);
});

test("\\q{} mixed single and multi-codepoint", () => {
  const re = new RegExp("[\\q{abc|x|yz}]", "v");
  expect(re.test("abc")).toBe(true);
  expect(re.test("x")).toBe(true);
  expect(re.test("yz")).toBe(true);
  expect(re.test("a")).toBe(false);
  expect(re.test("y")).toBe(false);
});

test("large \\q{} string sets backtrack from prefix alternatives", () => {
  const extras = Array.from({ length: 130 }, (_, i) => "z" + i);

  const re = new RegExp("^[\\q{ab|a|" + extras.join("|") + "}]b$", "v");

  expect(re.test("ab")).toBe(true);
});

// --- Properties of strings ---

test("\\p{Emoji_Keycap_Sequence} matches keycap sequences", () => {
  const re = new RegExp("[\\p{Emoji_Keycap_Sequence}]", "v");
  expect(re.test("1️⃣")).toBe(true);
  expect(re.test("1")).toBe(false);
});

test("\\p{Basic_Emoji} matches emoji code points", () => {
  const re = new RegExp("[\\p{Basic_Emoji}]", "v");
  expect(re.test("❤️")).toBe(true);
  expect(re.test("⌚")).toBe(true);
  expect(re.test("a")).toBe(false);
});

test("\\p{RGI_Emoji} matches string and code point emoji", () => {
  const re = new RegExp("[\\p{RGI_Emoji}]", "v");
  expect(re.test("1️⃣")).toBe(true);
  expect(re.test("⌚")).toBe(true);
  expect(re.test("a")).toBe(false);
});

test("\\P{} rejected for properties of strings", () => {
  expect(() => new RegExp("[\\P{Basic_Emoji}]", "v")).toThrow(SyntaxError);
  expect(() => new RegExp("[\\P{Emoji_Keycap_Sequence}]", "v")).toThrow(SyntaxError);
});

// --- Negated v-mode classes ---

test("negated v-mode class inverts code point set", () => {
  const re = new RegExp("[^a-z]", "v");
  expect(re.test("A")).toBe(true);
  expect(re.test("1")).toBe(true);
  expect(re.test("a")).toBe(false);
  expect(re.test("z")).toBe(false);
});

test("negated class with strings throws", () => {
  expect(() => new RegExp("[^\\q{abc}]", "v")).toThrow(SyntaxError);
});

// --- \\P{} (negated property) inside v-mode class ---

test("\\P{Letter} matches non-letters in v-mode class", () => {
  const re = new RegExp("[\\P{Letter}]", "v");
  expect(re.test("1")).toBe(true);
  expect(re.test("!")).toBe(true);
  expect(re.test("a")).toBe(false);
  expect(re.test("Z")).toBe(false);
});

// --- v-mode syntax restrictions ---

test("unescaped special chars in v-mode class throw", () => {
  expect(() => new RegExp("[(]", "v")).toThrow(SyntaxError);
  expect(() => new RegExp("[)]", "v")).toThrow(SyntaxError);
  expect(() => new RegExp("[/]", "v")).toThrow(SyntaxError);
  expect(() => new RegExp("[|]", "v")).toThrow(SyntaxError);
});

test("escaped special chars in v-mode class are accepted", () => {
  expect(new RegExp("[\\(]", "v").test("(")).toBe(true);
  expect(new RegExp("[\\)]", "v").test(")")).toBe(true);
  expect(new RegExp("[\\|]", "v").test("|")).toBe(true);
});

// --- v flag with exec and match ---

test("v flag with exec returns match array", () => {
  const re = new RegExp("[\\p{ASCII}&&\\p{Letter}]+", "v");
  const result = re.exec("abc123");
  expect(result[0]).toBe("abc");
  expect(result.index).toBe(0);
});

test("v flag with String.match", () => {
  const re = new RegExp("[\\p{ASCII}&&\\p{Letter}]+", "gv");
  const matches = "abc 123 def".match(re);
  expect(matches).toEqual(["abc", "def"]);
});

test("v flag with String.replace", () => {
  const re = new RegExp("[[a-z]--[aeiou]]", "gv");
  const result = "hello".replace(re, "*");
  expect(result).toBe("*e**o");
});

// --- Edge cases ---

test("empty intersection yields no matches", () => {
  const re = new RegExp("[[a-z]&&[0-9]]", "v");
  expect(re.test("a")).toBe(false);
  expect(re.test("5")).toBe(false);
});

test("subtracting everything yields no matches", () => {
  const re = new RegExp("[[a-z]--[a-z]]", "v");
  expect(re.test("a")).toBe(false);
  expect(re.test("m")).toBe(false);
});

test("intersection with same set is identity", () => {
  const re = new RegExp("[[a-z]&&[a-z]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("z")).toBe(true);
  expect(re.test("A")).toBe(false);
});

test("subtraction of empty set is identity", () => {
  const re = new RegExp("[[a-z]--[]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("z")).toBe(true);
});

test("\\q{} with empty alternative", () => {
  const re = new RegExp("[\\q{|abc}]", "v");
  expect(re.test("abc")).toBe(true);
});

test("an empty \\q{} string matches empty where no other member fits", () => {
  const m = /[\q{ab|}]/v.exec("cc");
  expect([...m]).toEqual([""]);
  expect(m.index).toBe(0);
  expect(/[\q{}a-c]/v.exec("z")[0]).toBe("");
  expect(/a[\q{}]?b/v.exec("ab")[0]).toBe("ab");
});

test("a class whose only members are empty strings matches empty", () => {
  expect([.../^[\q{}]$/v.exec("")]).toEqual([""]);
  expect([.../x[\q{}]{2}y/v.exec("xy")]).toEqual(["xy"]);
  expect([.../^[\q{|}]+$/v.exec("")]).toEqual([""]);
  expect(/^[\q{}]$/v.test("a")).toBe(false);
});

test("the empty \\q{} string is the last member tried", () => {
  expect(/[\q{ab|}]/v.exec("ab")[0]).toBe("ab");
  expect(/[\q{|a}]/v.exec("a")[0]).toBe("a");
  expect([.../^([\q{a|}])*$/v.exec("aa")]).toEqual(["aa", "a"]);
  expect([.../([\q{a|}])+b/v.exec("b")]).toEqual(["b", ""]);
  expect(/^[\q{ab|}]{3,}$/v.test("abab")).toBe(true);
});

test("an empty \\q{} string matches empty inside a lookbehind", () => {
  expect(/(?<=x[\q{a|}])y/v.exec("xy").index).toBe(1);
  expect(/(?<=x[\q{a|}])y/v.exec("xay").index).toBe(2);
});

test("set operations keep or remove the empty string like any other", () => {
  expect(/[\q{|a}--\q{}]/v.test("b")).toBe(false);
  expect(/[\q{|a}--\q{}]/v.exec("a")[0]).toBe("a");
  expect(/[\q{|ab}&&\q{}]/v.exec("ab")[0]).toBe("");
  expect(/[[\q{}]&&[\q{|x}]]/v.exec("z")[0]).toBe("");
});

test("a large string set with an empty string matches empty", () => {
  const extras = Array.from({ length: 140 }, (_, i) => "s" + String(i).padStart(3, "0"));
  const re = new RegExp("^[\\q{" + extras.join("|") + "|}]+$", "v");
  expect(re.exec("s001s002")[0]).toBe("s001s002");
  expect(new RegExp("[\\q{" + extras.join("|") + "|}]", "v").exec("zz")[0]).toBe("");
});

test("\\q{} tries its strings longest first, whatever their order", () => {
  expect(/[\q{abc|ab}]/v.exec("abc")[0]).toBe("abc");
  expect(/[\q{ab|abc|abcd|a}]/v.exec("abcd")[0]).toBe("abcd");
  expect(/[\q{ab}\q{abc}]/v.exec("abc")[0]).toBe("abc");
  expect(/(?<=([\q{cab|ab}]))d/v.exec("xcabd")[1]).toBe("cab");
  expect(/(?<=([\q{ab|cab}]))d/v.exec("xcabd")[1]).toBe("cab");
  const extras = Array.from({ length: 140 }, (_, i) => "s" + String(i).padStart(3, "0"));
  expect(new RegExp("[\\q{s13|" + extras.join("|") + "}]", "v").exec("s139")[0]).toBe("s139");
  expect(new RegExp("[\\q{" + extras.join("|") + "|s13}]", "v").exec("s139")[0]).toBe("s139");
});

// --- Chained operators ---

test("chained intersection narrows progressively", () => {
  const re = new RegExp("[[a-z]&&[a-m]&&[a-f]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("f")).toBe(true);
  expect(re.test("g")).toBe(false);
  expect(re.test("m")).toBe(false);
  expect(re.test("z")).toBe(false);
});

test("chained subtraction removes multiple sets", () => {
  const re = new RegExp("[[a-z]--[aeiou]--[xyz]]", "v");
  expect(re.test("b")).toBe(true);
  expect(re.test("w")).toBe(true);
  expect(re.test("a")).toBe(false);
  expect(re.test("e")).toBe(false);
  expect(re.test("x")).toBe(false);
  expect(re.test("z")).toBe(false);
});

test("mixing && and -- at the same level throws", () => {
  expect(() => new RegExp("[[a-z]&&[a-f]--[abc]]", "v")).toThrow(SyntaxError);
  expect(() => new RegExp("[[a-z]--[abc]&&[a-f]]", "v")).toThrow(SyntaxError);
});

// --- Nested negated classes ---

test("nested negated class computes complement", () => {
  const re = new RegExp("[[^0-9]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("!")).toBe(true);
  expect(re.test("5")).toBe(false);
});

test("nested negated class in intersection", () => {
  const re = new RegExp("[[^0-9]&&[a-z]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("z")).toBe(true);
  expect(re.test("5")).toBe(false);
  expect(re.test("A")).toBe(false);
});

test("nested negated class in subtraction", () => {
  const re = new RegExp("[[a-z]--[^b-y]]", "v");
  expect(re.test("b")).toBe(true);
  expect(re.test("y")).toBe(true);
  expect(re.test("a")).toBe(false);
  expect(re.test("z")).toBe(false);
});

// --- \\q{} in set operations ---

test("\\q{} string intersection retains common strings", () => {
  const re = new RegExp("[\\q{abc|def|ghi}&&\\q{abc|ghi|xyz}]", "v");
  expect(re.test("abc")).toBe(true);
  expect(re.test("ghi")).toBe(true);
  expect(re.test("def")).toBe(false);
  expect(re.test("xyz")).toBe(false);
});

test("\\q{} string subtraction removes matched strings", () => {
  const re = new RegExp("[\\q{abc|def|ghi}--\\q{def}]", "v");
  expect(re.test("abc")).toBe(true);
  expect(re.test("ghi")).toBe(true);
  expect(re.test("def")).toBe(false);
});

describe("a set operation on \\q{} strings of several lengths", () => {
  const strings = "\\q{abd|b||ab|abc|a|ba|ab|\\u{1F600}\\u{1F602}|\\u{1F600}\\u{1F601}}";
  const smile = "\u{1F600}\u{1F601}";
  const laugh = "\u{1F600}\u{1F602}";
  const subjects = ["", "a", "b", "ab", "ba", "abc", "abd", "ABC", smile, laugh];

  test.each([
    ["an intersection keeps the strings of both", "&&\\q{abc|ab|zz|a}", "v", ["a", "ab", "abc"]],
    ["an intersection with characters keeps the characters", "&&[a-z]", "v", ["a", "b"]],
    ["a chain of intersections keeps the strings of all", "&&\\q{ab||ABC|ba}&&\\q{|ba|ab}&&\\q{ab|}", "v", ["", "ab"]],
    ["an intersection folds case with iv", "&&\\q{ab||ABC|ba}", "iv", ["", "ab", "ba", "abc", "ABC"]],
    ["a subtraction drops the strings of the second", "--\\q{abc|ab|zz|a}", "v", ["", "b", "ba", "abd", smile, laugh]],
    ["a subtraction drops the empty string", "--\\q{\\u{1F600}\\u{1F601}|}", "v", ["a", "b", "ab", "ba", "abc", "abd", laugh]],
    ["a chain of subtractions folds case with iv", "--\\q{ABC}--\\q{|abd}--[ab]", "iv", ["ab", "ba", smile, laugh]],
    [
      "a chain goes on after a subtraction of more strings than the first has",
      "--\\q{abc|c1|c2|c3|c4|c5|c6|c7|c8|c9|c10}--\\q{ab}--\\q{ba|abd}",
      "v",
      ["", "a", "b", smile, laugh],
    ],
  ])("%s", (_, operation, flags, expected) => {
    const pattern = new RegExp("^[" + strings + operation + "]$", flags);
    expect(subjects.filter((each) => pattern.test(each))).toEqual(expected);
  });
});

test("the longest string that a set operation leaves is tried first", () => {
  expect(/[\q{a|ab|abc|abcd|x|abcde}--\q{abcd|x}]/v.exec("abcdx")[0]).toBe("abc");
  expect(/[\q{a|ab|abc|abcd}&&\q{abc|ab|a}]/v.exec("abcd")[0]).toBe("abc");
});

test("a shorter string that a set operation leaves is tried when the rest fails", () => {
  expect(/[\q{a|ab|abc|abcd}&&\q{abc|ab|a}]cd/v.exec("abcd")[0]).toBe("abcd");
});

// --- Bytecode mode ---

test("v flag works in bytecode mode", () => {
  const re = new RegExp("[\\p{ASCII}&&\\p{Letter}]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("1")).toBe(false);
});

test("set subtraction works in bytecode mode", () => {
  const re = new RegExp("[[a-z]--[aeiou]]", "v");
  expect(re.test("b")).toBe(true);
  expect(re.test("a")).toBe(false);
});

test("\\q{} works in bytecode mode", () => {
  const re = new RegExp("[\\q{abc|def}]", "v");
  expect(re.test("abc")).toBe(true);
  expect(re.test("a")).toBe(false);
});

// --- Nested set operators inside nested classes ---

test("nested class with set operators", () => {
  const re = new RegExp("[[[a-z]&&[a-f]]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("f")).toBe(true);
  expect(re.test("g")).toBe(false);
});

test("nested class with subtraction operator", () => {
  const re = new RegExp("[[[a-z]--[aeiou]]]", "v");
  expect(re.test("b")).toBe(true);
  expect(re.test("a")).toBe(false);
});

test("deeply nested set operators", () => {
  const re = new RegExp("[[[[a-z]&&[a-m]]&&[a-f]]]", "v");
  expect(re.test("a")).toBe(true);
  expect(re.test("f")).toBe(true);
  expect(re.test("g")).toBe(false);
});

// --- Character class escapes rejected as range endpoints ---

test("\\d as range start throws in v-mode", () => {
  expect(() => new RegExp("[\\d-a]", "v")).toThrow(SyntaxError);
});

test("\\w as range start throws in v-mode", () => {
  expect(() => new RegExp("[\\w-z]", "v")).toThrow(SyntaxError);
});

test("\\p{} as range endpoint throws in v-mode", () => {
  expect(() => new RegExp("[a-\\p{Letter}]", "v")).toThrow(SyntaxError);
});

// --- Case-insensitive string matching ---

test("\\q{} respects case-insensitive flag", () => {
  const re = new RegExp("[\\q{ABC|def}]", "iv");
  expect(re.test("abc")).toBe(true);
  expect(re.test("ABC")).toBe(true);
  expect(re.test("DEF")).toBe(true);
  expect(re.test("def")).toBe(true);
  expect(re.test("xyz")).toBe(false);
});

describe("a back reference matched backwards with v compares whole characters", () => {
  // U+1F600 is the surrogate pair U+D83D U+DE00; LOW is its second half alone.
  const PAIR = String.fromCodePoint(0x1f600);
  const LOW = String.fromCharCode(0xde00);

  test("it does not start inside a surrogate pair", () => {
    expect(/(?<=\1(.))x/v.exec(PAIR + LOW + "x")).toBe(null);
  });

  test("it does not start inside a pair with ignoreCase", () => {
    expect(/(?<=\1(.))x/iv.exec(PAIR + LOW + "x")).toBe(null);
  });

  test("a named back reference does not start inside a pair", () => {
    expect(/(?<=\k<a>(?<a>.))x/v.exec(PAIR + LOW + "x")).toBe(null);
  });

  test("a negative lookbehind matches where the pair is not the capture", () => {
    const m = /(?<!\1(.))x/v.exec(PAIR + LOW + "x");
    expect(m.index).toBe(3);
    expect(m[1]).toBe(undefined);
  });
});
