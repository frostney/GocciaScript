/*---
description: RegExp Unicode mode semantics
features: [RegExp, Unicode]
---*/

test("u flag is accepted and exposed", () => {
  const regex = /abc/u;
  expect(regex.unicode).toBe(true);
  expect(regex.flags).toBe("u");
});

test("u flag with basic matching", () => {
  expect(/hello/u.test("hello")).toBe(true);
  expect(/hello/u.test("HELLO")).toBe(false);
});

test("u flag with case-insensitive matching", () => {
  expect(/hello/iu.test("HELLO")).toBe(true);
});

test("u flag with ignoreCase uses Unicode simple case folding", () => {
  expect(/[a-z]/iu.test("ſ")).toBe(true);
  expect(/[a-z]/iu.test("K")).toBe(true);
  expect(/[ω]/iu.test("Ω")).toBe(true);
  expect(/[Ω]/iu.test("Ω")).toBe(true);
  expect(/[ß]/iu.test("ẞ")).toBe(true);
});

test("u flag with ignoreCase does not use full case folding expansions", () => {
  expect(/ß/iu.test("SS")).toBe(false);
  expect(/ẞ/iu.test("ss")).toBe(false);
});

test("u flag with ignoreCase applies folding before negated class checks", () => {
  expect(/[^a-z]/iu.test("ſ")).toBe(false);
  expect(/[^ω]/iu.test("Ω")).toBe(false);
});

test("u flag with ignoreCase applies property complement before folding", () => {
  expect(new RegExp("\\P{Lowercase_Letter}", "iu").test("a")).toBe(true);
  expect(new RegExp("\\P{Lowercase_Letter}", "iu").test("A")).toBe(true);
  expect(new RegExp("\\P{ASCII}", "iu").test("k")).toBe(true);
  expect(new RegExp("\\P{ASCII}", "iu").test("K")).toBe(true);
});

test("u flag with ignoreCase applies Unicode folding to backreferences", () => {
  expect(/([ſ])\1/iu.test("ſs")).toBe(true);
  expect(/([Ω])\1/iu.test("Ωω")).toBe(true);
  expect(/([ß])\1/iu.test("ßẞ")).toBe(true);
});

test("ignoreCase without u flag uses Unicode uppercase equivalence", () => {
  expect(/[ω]/i.test("Ω")).toBe(true);
  expect(/[Ω]/i.test("ω")).toBe(true);
  expect(/[é]/i.test("É")).toBe(true);
  expect(/[å]/i.test("Å")).toBe(true);
});

test("ignoreCase without u flag does not fold non-ASCII code points to ASCII or casefold-only peers", () => {
  expect(/[a-z]/i.test("ſ")).toBe(false);
  expect(/[a-z]/i.test("K")).toBe(false);
  expect(/[ω]/i.test("Ω")).toBe(false);
  expect(/[ß]/i.test("ẞ")).toBe(false);
});

test("u flag with dot matches single character", () => {
  expect(/^.$/u.test("a")).toBe(true);
});

test("u flag with global matching", () => {
  const matches = "abc".match(/./gu);
  expect(matches).toEqual(["a", "b", "c"]);
});

test("unicode escape \\u{} syntax in pattern", () => {
  expect(new RegExp("\\u{41}", "u").test("A")).toBe(true);
  expect(new RegExp("\\u{61}", "u").test("a")).toBe(true);
});

test("unicode escape \\u{} does not match wrong character", () => {
  expect(new RegExp("\\u{41}", "u").test("B")).toBe(false);
});

test("oversized unicode escape \\u{} throws SyntaxError", () => {
  expect(() => {
    new RegExp("\\u{FFFFFFFFFFFFFFFF}", "u");
  }).toThrow(SyntaxError);
});

test("unicode four-digit escape \\uHHHH syntax", () => {
  expect(new RegExp("\\u0041", "u").test("A")).toBe(true);
  expect(new RegExp("\\u0061", "u").test("a")).toBe(true);
});

test("unicode property escape \\p{ASCII}", () => {
  expect(new RegExp("^\\p{ASCII}+$", "u").test("hello123")).toBe(true);
});

test("unicode property escape \\p{ASCII_Hex_Digit}", () => {
  expect(new RegExp("^\\p{ASCII_Hex_Digit}+$", "u").test("0123456789abcdefABCDEF")).toBe(true);
  expect(new RegExp("\\p{ASCII_Hex_Digit}", "u").test("g")).toBe(false);
});

test("negated unicode property escape \\P{ASCII}", () => {
  expect(new RegExp("\\P{ASCII}", "u").test("hello")).toBe(false);
});

test("unicode property \\p{Letter}", () => {
  expect(new RegExp("^\\p{Letter}+$", "u").test("hello")).toBe(true);
  expect(new RegExp("\\p{Letter}", "u").test("123")).toBe(false);
});

test("unicode property \\p{Number}", () => {
  expect(new RegExp("^\\p{Number}+$", "u").test("123")).toBe(true);
  expect(new RegExp("\\p{Number}", "u").test("abc")).toBe(false);
});

test("unicode property \\p{Uppercase_Letter}", () => {
  expect(new RegExp("^\\p{Uppercase_Letter}+$", "u").test("ABC")).toBe(true);
  expect(new RegExp("\\p{Uppercase_Letter}", "u").test("abc")).toBe(false);
});

test("unicode property \\p{Lowercase_Letter}", () => {
  expect(new RegExp("^\\p{Lowercase_Letter}+$", "u").test("abc")).toBe(true);
  expect(new RegExp("\\p{Lowercase_Letter}", "u").test("ABC")).toBe(false);
});

test("\\p{Lu} shorthand for Uppercase_Letter", () => {
  expect(new RegExp("^\\p{Lu}+$", "u").test("ABC")).toBe(true);
  expect(new RegExp("\\p{Lu}", "u").test("abc")).toBe(false);
});

test("\\p{Ll} shorthand for Lowercase_Letter", () => {
  expect(new RegExp("^\\p{Ll}+$", "u").test("abc")).toBe(true);
  expect(new RegExp("\\p{Ll}", "u").test("ABC")).toBe(false);
});

test("unicode property \\p{White_Space}", () => {
  expect(new RegExp("\\p{White_Space}", "u").test(" ")).toBe(true);
  expect(new RegExp("\\p{White_Space}", "u").test("\t")).toBe(true);
  expect(new RegExp("\\p{White_Space}", "u").test("a")).toBe(false);
});

test("u flag zero-width match advances correctly", () => {
  const matches = "abc".match(/(?:)/gu);
  expect(matches.length).toBe(4);
});

test("u flag with exec leaves lastIndex at the empty match end", () => {
  const regex = /(?:)/gu;
  const result1 = regex.exec("ab");
  expect(result1.index).toBe(0);
  expect(regex.lastIndex).toBe(0);

  const result2 = regex.exec("ab");
  expect(result2.index).toBe(0);
  expect(regex.lastIndex).toBe(0);
});

test("\\p{L} shorthand for Letter", () => {
  expect(new RegExp("^\\p{L}+$", "u").test("hello")).toBe(true);
  expect(new RegExp("\\p{L}", "u").test("123")).toBe(false);
});

test("\\p{N} shorthand for Number", () => {
  expect(new RegExp("^\\p{N}+$", "u").test("42")).toBe(true);
});

test("\\p{Nd} for Decimal_Number", () => {
  expect(new RegExp("^\\p{Nd}+$", "u").test("42")).toBe(true);
});

test("\\p{Punctuation}", () => {
  expect(new RegExp("\\p{Punctuation}", "u").test("!")).toBe(true);
  expect(new RegExp("\\p{Punctuation}", "u").test(".")).toBe(true);
  expect(new RegExp("\\p{Punctuation}", "u").test("a")).toBe(false);
});

test("\\p{P} shorthand for Punctuation", () => {
  expect(new RegExp("\\p{P}", "u").test("!")).toBe(true);
});

test("\\p{Control}", () => {
  expect(new RegExp("\\p{Control}", "u").test("\x00")).toBe(true);
  expect(new RegExp("\\p{Control}", "u").test("a")).toBe(false);
});

test("\\p{Cc} shorthand for Control", () => {
  expect(new RegExp("\\p{Cc}", "u").test("\x00")).toBe(true);
});

test("invalid unicode property throws SyntaxError", () => {
  expect(() => {
    new RegExp("\\p{Invalid_Property_Name}", "u");
  }).toThrow(SyntaxError);
});

test("invalid hex digits in \\u{} escape throw SyntaxError", () => {
  expect(() => {
    new RegExp("\\u{ZZZZ}", "u");
  }).toThrow(SyntaxError);
});

test("u flag combined with other flags", () => {
  const regex = new RegExp("hello", "giu");
  expect(regex.global).toBe(true);
  expect(regex.ignoreCase).toBe(true);
  expect(regex.unicode).toBe(true);
  expect(regex.test("HELLO")).toBe(true);
});

test("u flag does not affect non-unicode patterns", () => {
  expect(/^[a-z]+$/u.test("hello")).toBe(true);
  expect(/^[a-z]+$/u.test("HELLO")).toBe(false);
  expect(/^\d+$/u.test("123")).toBe(true);
  expect(/^\w+$/u.test("hello_123")).toBe(true);
});

test("u flag with multiline mode", () => {
  const regex = new RegExp("^hello$", "mu");
  expect(regex.test("hello\nworld")).toBe(true);
});

test("u flag with dotAll mode", () => {
  const regex = new RegExp("hello.world", "su");
  expect(regex.test("hello\nworld")).toBe(true);
});

test("u flag with sticky mode", () => {
  const regex = new RegExp("hello", "yu");
  expect(regex.test("hello world")).toBe(true);
  expect(regex.test("hello world")).toBe(false);
});

test("\\p{Symbol}", () => {
  expect(new RegExp("\\p{Symbol}", "u").test("+")).toBe(true);
  expect(new RegExp("\\p{Symbol}", "u").test("=")).toBe(true);
  expect(new RegExp("\\p{Symbol}", "u").test("a")).toBe(false);
});

test("\\p{S} shorthand for Symbol", () => {
  expect(new RegExp("\\p{S}", "u").test("+")).toBe(true);
});

test("\\p{Separator}", () => {
  expect(new RegExp("\\p{Separator}", "u").test(" ")).toBe(true);
  expect(new RegExp("\\p{Separator}", "u").test("a")).toBe(false);
});

test("\\p{Z} shorthand for Separator", () => {
  expect(new RegExp("\\p{Z}", "u").test(" ")).toBe(true);
});

// --- Multi-byte UTF-8 code point handling ---

test("dot matches multi-byte BMP characters in dotAll mode", () => {
  expect(/^.$/s.test(" ")).toBe(true);
  expect(/^.$/s.test(" ")).toBe(true);
  expect(/^.$/s.test("")).toBe(true);
});

test("dot rejects line terminators without dotAll", () => {
  expect(/^.$/.test(" ")).toBe(false);
  expect(/^.$/.test(" ")).toBe(false);
  expect(/^.$/.test("\n")).toBe(false);
  expect(/^.$/.test("\r")).toBe(false);
});

test("multiline ^ matches after newline in multi-byte context", () => {
  expect(/^abc/m.test("xyz\nabc")).toBe(true);
  expect(/^abc/m.test("é\nabc")).toBe(true);
});

test("multiline $ matches before newline in multi-byte context", () => {
  expect(/abc$/m.test("abc\nxyz")).toBe(true);
  expect(/abc$/m.test("abc\né")).toBe(true);
});

// --- Unicode mode syntax restrictions ---

test("\\c without letter throws SyntaxError in unicode mode", () => {
  expect(() => { new RegExp("\\c", "u"); }).toThrow(SyntaxError);
  expect(() => { new RegExp("\\c1", "u"); }).toThrow(SyntaxError);
});

test("quantified assertion throws SyntaxError in unicode mode", () => {
  expect(() => { new RegExp("(?=.)*", "u"); }).toThrow(SyntaxError);
  expect(() => { new RegExp("(?=.)+", "u"); }).toThrow(SyntaxError);
  expect(() => { new RegExp("(?!.){2}", "u"); }).toThrow(SyntaxError);
});

test("\\c inside character class without letter throws SyntaxError in unicode mode", () => {
  expect(() => { new RegExp("[\\c]", "u"); }).toThrow(SyntaxError);
  expect(() => { new RegExp("[\\c1]", "u"); }).toThrow(SyntaxError);
});

test("\\p{ASCII} matches on large input without hitting step limit", () => {
  const s = "abcdefghij0123456789".repeat(50);
  expect(new RegExp("^\\p{ASCII}+$", "u").test(s)).toBe(true);
});

test("a lead surrogate escape before a braced escape is its own atom with u", () => {
  // the trail of a \uXXXX pair is another \uXXXX escape only
  expect(new RegExp("^\\uD83D\\u{41}$", "u").test("\uD83DA")).toBe(true);
  expect(new RegExp("\\uD83D\\u{DC38}+", "u").source).toBe("\\uD83D\\u{DC38}+");
});

describe("a back reference matched backwards with u compares whole characters", () => {
  // U+1F600 is the surrogate pair U+D83D U+DE00; LOW is its second half alone.
  const PAIR = String.fromCodePoint(0x1f600);
  const LOW = String.fromCharCode(0xde00);

  test("it does not start inside a surrogate pair", () => {
    expect(/(?<=\1(.))x/u.exec(PAIR + LOW + "x")).toBe(null);
  });

  test("it does not start inside a pair with ignoreCase", () => {
    expect(/(?<=\1(.))x/iu.exec(PAIR + LOW + "x")).toBe(null);
  });

  test("it does not start inside a pair before more of the lookbehind", () => {
    expect(/(?<=\1(.)a)x/u.exec(PAIR + LOW + "ax")).toBe(null);
  });

  test("a named back reference does not start inside a pair", () => {
    expect(/(?<=\k<a>(?<a>.))x/u.exec(PAIR + LOW + "x")).toBe(null);
  });

  test("a negative lookbehind matches where the pair is not the capture", () => {
    const m = /(?<!\1(.))x/u.exec(PAIR + LOW + "x");
    expect(m.index).toBe(3);
    expect(m[1]).toBe(undefined);
  });

  test("an unpaired surrogate before another still matches", () => {
    const m = /(?<=\1(.))x/u.exec(LOW + LOW + "x");
    expect(m.index).toBe(2);
    expect(m[1]).toBe(LOW);
  });

  test("an unpaired high surrogate before the capture still lets it match", () => {
    const HIGH = String.fromCharCode(0xd83d);
    const m = /(?<=\1(.))x/u.exec(HIGH + "aax");
    expect(m.index).toBe(3);
    expect(m[1]).toBe("a");
  });

  test("a whole pair before another still matches", () => {
    const m = /(?<=\1(.))x/u.exec(PAIR + PAIR + "x");
    expect(m.index).toBe(4);
    expect(m[1]).toBe(PAIR);
  });

  test("without u it compares code units", () => {
    const m = /(?<=\1(.))x/.exec(PAIR + LOW + "x");
    expect(m.index).toBe(3);
    expect(m[1]).toBe(LOW);
  });

  test("an unpaired surrogate after another character still matches", () => {
    const m = /(?<=\1(.))x/u.exec("a" + LOW + LOW + "x");
    expect(m.index).toBe(3);
    expect(m[1]).toBe(LOW);
  });
});

describe("the empty pattern with u or v does not match inside a surrogate pair", () => {
  // U+1F600 is the surrogate pair U+D83D U+DE00: index 1 of PAIR is its second half.
  const PAIR = String.fromCodePoint(0x1f600);
  const LOW = String.fromCharCode(0xde00);

  const execFrom = (re, text, start) => {
    re.lastIndex = start;
    const m = re.exec(text);
    return [m.index, re.lastIndex];
  };

  test("exec with g and u starts at the pair", () => {
    expect(execFrom(/(?:)/gu, PAIR, 1)).toEqual([0, 0]);
  });

  test("exec with g and v starts at the pair", () => {
    expect(execFrom(/(?:)/gv, "a" + PAIR, 2)).toEqual([1, 1]);
  });

  test("exec with y and u starts at the pair", () => {
    expect(execFrom(/(?:)/uy, "a" + PAIR, 2)).toEqual([1, 1]);
  });

  test("exec with y and v starts at the pair", () => {
    expect(execFrom(/(?:)/vy, PAIR + PAIR, 3)).toEqual([2, 2]);
  });

  test("the RegExp constructor's empty group starts at the pair", () => {
    expect(execFrom(new RegExp("(?:)", "gu"), PAIR, 1)).toEqual([0, 0]);
  });

  test("test leaves lastIndex at the pair", () => {
    const re = /(?:)/gu;
    re.lastIndex = 1;
    expect(re.test(PAIR)).toBe(true);
    expect(re.lastIndex).toBe(0);
  });

  test("matchAll from inside a pair starts at the pair", () => {
    const re = /(?:)/gu;
    re.lastIndex = 1;
    expect([...(PAIR + "a").matchAll(re)].map((m) => m.index)).toEqual([0, 2, 3]);
  });

  test("from the start, replace steps over the pair", () => {
    expect((PAIR + "a").replace(/(?:)/gu, "-")).toBe("-" + PAIR + "-a-");
  });

  test("from the start, split steps over the pair", () => {
    expect((PAIR + "a").split(/(?:)/u)).toEqual([PAIR, "a"]);
  });

  test("from the start, match steps over the pair", () => {
    expect((PAIR + "a").match(/(?:)/gu)).toEqual(["", "", ""]);
  });

  test("an empty source from the RegExp constructor starts at the pair", () => {
    expect(execFrom(new RegExp("", "gu"), PAIR, 1)).toEqual([0, 0]);
  });

  test("an empty capture group starts at the pair", () => {
    expect(execFrom(/()/gu, PAIR, 1)).toEqual([0, 0]);
  });

  test("the d flag's indices start at the pair", () => {
    const re = /(?:)/dgu;
    re.lastIndex = 1;
    expect(re.exec(PAIR).indices[0]).toEqual([0, 0]);
  });

  test("RegExp.leftContext ends before the pair", () => {
    const re = /(?:)/uy;
    re.lastIndex = 2;
    re.exec("x" + PAIR);
    expect(RegExp.leftContext).toBe("x");
  });

  test("a sticky replace from inside a pair replaces at the pair", () => {
    const re = /(?:)/uy;
    re.lastIndex = 1;
    expect(PAIR.replace(re, "-")).toBe("-" + PAIR);
    expect(re.lastIndex).toBe(0);
  });

  test("a lone second half is a character of its own", () => {
    expect(execFrom(/(?:)/gu, "a" + LOW, 1)).toEqual([1, 1]);
  });

  test("without u or v it matches between the two halves", () => {
    expect(execFrom(/(?:)/g, PAIR, 1)).toEqual([1, 1]);
  });

  test("without u or v split takes the two halves apart", () => {
    expect((PAIR + "a").split(/(?:)/)).toEqual([PAIR[0], PAIR[1], "a"]);
  });
});
