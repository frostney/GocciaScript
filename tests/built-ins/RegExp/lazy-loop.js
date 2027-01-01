/*---
description: A lazy loop of one character instruction stops where its exit first matches, however the characters before it are passed
features: [RegExp, Goccia]
---*/

// A lazy loop such as [^;]*? tries what follows it before each character. Where the next character is none that can
// follow, the matcher goes past it without trying, several code units at a time and, in a long text, in parts that end
// at its next look at the run's limits.

const LENGTHS = Array.from({ length: 26 }, (_, i) => i);
const text = (length, fill = "x") => fill.repeat(length);

test("the shortest match is found at every distance", () => {
  for (const length of LENGTHS) {
    for (const fill of ["x", "é", "\u0101", "\u{1F600}", "a"]) {
      const body = text(length, fill);
      expect(/<([^>]*?)>/.exec("<" + body + ">>")[1]).toBe(body);
      expect(/<(.*?)b/.exec("<" + body + "bb")[1]).toBe(body);
      expect(/<(.*?)b/u.exec("<" + body + "bb")[1]).toBe(body);
      expect(/<([^]*?)from/.exec("<" + body + "fro\nfromfrom")[1]).toBe(body + "fro\n");
      expect(/<(.+?)b/.exec("<b" + body + "b")[1]).toBe("b" + body);
    }
  }
});

test("a character the loop rejects ends the attempt, and the search goes on", () => {
  for (const length of LENGTHS) {
    const body = text(length);
    expect(/a[^;]*?b/.exec("a" + body + ";b")).toBe(null);
    expect(/a[^;]*?b/.exec("a" + body + ";a" + body + "b").index).toBe(length + 2);
    for (const terminator of ["\n", "\r", "\u2028", "\u2029"]) {
      expect(/a.*?b/.exec("a" + body + terminator + "b")).toBe(null);
      expect(/a.*?b/s.exec("a" + body + terminator + "b").index).toBe(0);
    }
    expect(/a\w*?b/.exec("a" + body + "-b")).toBe(null);
    expect(/a[x\u0101]*?b/.exec("a" + body + "\u0101\u0101b")[0].length).toBe(length + 4);
    expect(/a[x\u0101]*?b/.exec("a" + body + "\u0102b")).toBe(null);
  }
});

test("what follows the loop decides where it stops: an assertion, a choice, a lookahead, an end", () => {
  const words = "import { a, fromage } xfrom from 'b';";
  expect(/^import\b[^;]*?\bfrom\b/.exec(words)[0]).toBe("import { a, fromage } xfrom from");
  expect(/^import\b[^;]*?from/.exec(words)[0]).toBe("import { a, from");
  expect(/a.*?(?:cd|ce|f)/.exec("axxcxxcexxf")[0]).toBe("axxcxxce");
  expect(/a.*?(?=c)/.exec("axxbc")[0]).toBe("axxb");
  expect(/a.*?(?=c)b/.exec("axxbc")).toBe(null);
  expect(/a.*?(?!b)c/.exec("axxbc")[0]).toBe("axxbc");
  expect(/a.*?$/.exec("axxb")[0]).toBe("axxb");
  expect(/a.*?$/m.exec("axx\nb")[0]).toBe("axx");
  expect(/a.*?/.exec("axxb")[0]).toBe("a");
  expect(/a.*?(?:b|)/.exec("axxb")[0]).toBe("a");
  expect(/(b)a.*?\1/.exec("baxxcb")[0]).toBe("baxxcb");
  expect(/(c)?a.*?\1x/.exec("abbx")[0]).toBe("abbx");
});

test("loops after one another, in a group and in a lookaround keep their captures", () => {
  expect(/(a[^;]*?)(b[^;]*?)(c)/.exec("axbxbxc").slice(1)).toEqual(["ax", "bxbx", "c"]);
  expect(/(?:<(.*?)>)+/.exec("<a><bb>")[1]).toBe("bb");
  expect(/(?:<(.*?)>)+?;/.exec("<a><bb>;").slice()).toEqual(["<a><bb>;", "bb"]);
  expect(/(?=a(.*?)c)a/.exec("abbc")[1]).toBe("bb");
  expect(/(?<=(a.*?)c)d/.exec("aabcd")[1]).toBe("ab");
  expect([..."a1b a22b ab".matchAll(/a(.*?)b/g)].map((match) => match[1])).toEqual(["1", "22", ""]);
});

test("a case-insensitive loop stops at each case of what follows it", () => {
  expect(/a[^;]*?FROM/i.exec("Axxfrofrom")[0]).toBe("Axxfrofrom");
  expect(/a.*?k/iu.exec("axx\u212a")[0]).toBe("axx\u212a");
  expect(/a.*?s/iu.exec("axx\u017fs")[0]).toBe("axx\u017f");
});

test("a unicode loop passes whole characters", () => {
  const pair = "\u{1F600}";
  expect(/a.*?\ude00/u.exec("a" + pair + "\ude00")[0]).toBe("a" + pair + "\ude00");
  expect(/a.*?\ude00/.exec("a" + pair + "\ude00")[0]).toBe("a" + pair);
  expect(/a[^\ude00]*?b/u.exec("a" + pair + "b")[0]).toBe("a" + pair + "b");
  expect(/a[^\ude00]*?b/.exec("a" + pair + "b")).toBe(null);
});

test("a loop over a long text ends where it has to", () => {
  for (const length of [65535, 65536, 65537, 200000, 1048558, 1048560, 1048561, 1048574, 1048576, 1048577, 2200000]) {
    const body = text(length);
    expect(/a[^;]*?b/.exec("a" + body + "bb")[0].length).toBe(length + 2);
    expect(/a(.*?)from/.exec("a" + body + "fromfrom")[1].length).toBe(length);
    expect(/a[^;]*?b/.exec("a" + body + ";b")).toBe(null);
    expect(/a[^;]*?b/.exec("a" + body)).toBe(null);
  }
});

test("a loop that only scans does not reach the step limit before its work is large", () => {
  // each a starts a scan of the rest of the text: 50 million code units in all
  expect(/^(?:(?:a.*?c)?a)*$/.test("a".repeat(10000))).toBe(true);
});

test("a unicode loop over surrogate pairs takes no more of the step limit than trying its exit at each", () => {
  // the limit is 100 steps per code unit here, and each of the 40 alternatives runs over the whole text
  const pattern = "^(?:" + Array(40).fill(".*?x").join("|") + ")";
  const pairs = "\u{1F600}".repeat(60000);
  expect(new RegExp(pattern, "u").test(pairs)).toBe(false);
  expect(new RegExp(pattern, "v").test(pairs)).toBe(false);
});
