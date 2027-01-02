/*---
description: A greedy loop over one kind of character gives back to the next character that what follows it can start with
features: [RegExp]
---*/

// A greedy loop such as .* takes its whole run. When what follows it fails, the matcher goes back to the next character
// that can start what follows, several code units at a time and, in a long run, in parts of 1,048,576 code units.

const LENGTHS = Array.from({ length: 26 }, (_, i) => i);
const text = (length, fill = "x") => fill.repeat(length);
const found = (pattern, string) => {
  const match = pattern.exec(string);
  return match && [match.index, ...match];
};

test("the last place is found at every distance from the end of the run", () => {
  for (const before of LENGTHS)
    for (const after of LENGTHS) {
      const string = "<" + text(before) + "ab" + text(after);
      expect(found(/<(.*)ab/, string)).toEqual([0, "<" + text(before) + "ab", text(before)]);
      expect(found(/<([^;]*)b/, string)).toEqual([0, "<" + text(before) + "ab", text(before) + "a"]);
      expect(found(/<(.*)[abc]/, string)).toEqual([0, "<" + text(before) + "ab", text(before) + "a"]);
      expect(found(/<(.*)[a-h]/, string)).toEqual([0, "<" + text(before) + "ab", text(before) + "a"]);
      expect(found(/<(.*)ac/, string)).toBe(null);
      expect(found(/<(.*)[0-9]/, string)).toBe(null);
    }
});

test("the last of several places that lets the rest match wins", () => {
  expect(found(/(.*)a(.)c/, "abc-aXc-aYd")).toEqual([0, "abc-aXc", "abc-", "X"]);
  expect(found(/^(.*)(\d+)$/, "ab123")).toEqual([0, "ab123", "ab12", "3"]);
  expect(found(/^(.*)(a|b)\2/, "aabbab")).toEqual([0, "aabb", "aa", "b"]);
  expect(found(/"(.*)"(?!,)/, '"a","b","c"')).toEqual([0, '"a","b","c"', 'a","b","c']);
  expect(found(/"(.*)",/, '"a","b","c"')).toEqual([0, '"a","b",', 'a","b']);
});

test("what follows begins right after the run, or at its first character", () => {
  expect(found(/a([^\n]*)[\nb]c/, "abbbb\nc")).toEqual([0, "abbbb\nc", "bbbb"]);
  expect(found(/a([^\n]*)[\nb]b/, "abbbb\nc")).toEqual([0, "abbbb", "bb"]);
  expect(found(/a(b*)bc/, "abc")).toEqual([0, "abc", ""]);
  expect(found(/a(b+)bc/, "abc")).toBe(null);
  expect(found(/a(b*)b/, "ab")).toEqual([0, "ab", ""]);
});

test("more than one loop gives back", () => {
  expect(found(/(.*)a(.*)b(.*)c/, "xaybzc-abc-a")).toEqual([0, "xaybzc-abc", "xaybzc-", "", ""]);
  expect(found(/(\w*)1(\w*)2(\w*)$/, "a1b2c1d2e")).toEqual([0, "a1b2c1d2e", "a1b2c", "d", "e"]);
  expect(found(/(?:(.*),)*(.*);/, "a,b,c;d")).toEqual([0, "a,b,c;", "a,b", "c"]);
  expect("k1=v1;k2=v2;".replace(/([^=]*)=(\w*);/g, "[$1|$2]")).toBe("[k1|v1][k2|v2]");
});

test("what follows may match nothing, or look around", () => {
  expect(found(/(.*)b?/, "aab")).toEqual([0, "aab", "aab"]);
  expect(found(/(.*)(?=b)/, "aabab")).toEqual([0, "aaba", "aaba"]);
  expect(found(/(.*)(?<=b)a/, "aabaa")).toEqual([0, "aaba", "aab"]);
  expect(found(/(.*)\bfoo/, "foo foo xfoo")).toEqual([0, "foo foo", "foo "]);
  expect(found(/(?<=(.*)b)c/, "aabcbc")).toEqual([3, "c", "aa"]);
  expect(found(/(a)?(.*)\1c/, "abac-c")).toEqual([0, "abac", "a", "b"]);
});

test("a unicode loop gives back whole characters", () => {
  const face = "\u{1f600}";
  for (const length of LENGTHS) {
    const string = text(length, face);
    expect(found(/(.*)\u{1f600}/u, string + face)).toEqual([0, string + face, string]);
    expect(found(/(.*)\ude00/u, string + face)).toBe(null);
    expect(found(/(.*)\ude00/, string + face)).toEqual([0, string + face, string + "\ud83d"]);
    expect(found(/(.*)\ude00/u, string + "\ude00" + string)).toEqual([0, string + "\ude00", string]);
    expect(found(/(.*)[^x]y/u, string + face + "y" + string)).toEqual([0, string + face + "y", string]);
    expect(found(/([^]*)x/v, string + "x" + string)).toEqual([0, string + "x", string]);
  }
  expect(found(/(.*)\u212a/iu, "aakbb")).toEqual([0, "aak", "aa"]);
  expect(found(/(.*)S/iu, "aa\u017fbb")).toEqual([0, "aa\u017f", "aa"]);
  expect(found(/(.*)\u0100/, "a\u0100b\u0200c")).toEqual([0, "a\u0100", "a"]);
});

test("a long run gives back to where it has to", () => {
  for (const length of [1048574, 1048575, 1048576, 1048577, 1048578, 2200000]) {
    const string = "ab" + text(length);
    expect(/a(.*)b/.exec(string)[1]).toBe("");
    expect(/(.*)b/.exec(string)[1]).toBe("a");
    expect(/^(.*)[bc]x/.exec(string)[1]).toBe("a");
    expect(/^(.*)ba/.exec(string)).toBe(null);
  }
});

test("global matches go on after what was given back", () => {
  const lines = Array.from({ length: 40 }, (_, i) => (i % 3 === 0 ? `a${i} options b` : `a${i} none`)).join("\n");
  expect(lines.match(/^.*options.*$/gm).length).toBe(14);
  expect([...lines.matchAll(/(.*)\bo\w*/g)].map((match) => match[1]).slice(0, 2)).toEqual(["a0 ", "a3 "]);
  expect("f(a) g(b options) h(c)".match(/\([^)]*options/g)).toEqual(["(b options"]);
});

test("a loop that only scans does not reach the step limit before its work is large", () => {
  // each a starts a scan to the end of the text and back: 100 million code units in all
  expect(/^(?:(?:a.*c)?a)*$/.test("a".repeat(10000))).toBe(true);
});
