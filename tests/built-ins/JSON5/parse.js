import * as JSON5 from "goccia:json5";

describe("JSON5.parse", () => {
  test("parses comments, trailing commas, and unquoted keys", () => {
    const value = JSON5.parse(`
{
  // comment
  unquoted: 'goccia',
  trailing: [1, 2, 3,],
  nested: {
    enabled: true,
  },
}
`);

    expect(value.unquoted).toBe("goccia");
    expect(value.trailing.length).toBe(3);
    expect(value.trailing[2]).toBe(3);
    expect(value.nested.enabled).toBe(true);
  });

  test("parses JSON5 numeric extensions", () => {
    const value = JSON5.parse(`
{
  hex: 0xdecaf,
  largeHex: 0x20000000000001,
  leadingDot: .5,
  trailingDot: 5.,
  positive: +1,
  infinite: Infinity,
  negativeInfinite: -Infinity,
  nanValue: NaN,
  negativeZero: -0,
}
`);

    expect(value.hex).toBe(0xdecaf);
    expect(value.largeHex).toBe(9007199254740992);
    expect(value.leadingDot).toBe(0.5);
    expect(value.trailingDot).toBe(5);
    expect(value.positive).toBe(1);
    expect(value.infinite).toBe(Infinity);
    expect(value.negativeInfinite).toBe(-Infinity);
    expect(Number.isNaN(value.nanValue)).toBe(true);
    expect(Object.is(value.negativeZero, -0)).toBe(true);
  });

  test("parses escapes, line continuations, and identifier escapes", () => {
    const value = JSON5.parse(`
{
  lineBreaks: "Look, Mom! \\
No \\\\n's!",
  escapedKey\\u0031: '\\x41\\v\\0',
  ùńîċõďë: 9,
}
`);

    expect(value.lineBreaks).toBe("Look, Mom! No \\n's!");
    expect(value.escapedKey1).toBe(String.fromCodePoint(65, 11, 0));
    expect(value["ùńîċõďë"]).toBe(9);
  });

  test("preserves __proto__ as data", () => {
    const value = JSON5.parse("{__proto__: 1}");
    expect(value["__proto__"]).toBe(1);
  });

  test("supports reviver transforms", () => {
    const value = JSON5.parse(
      "{answer: 21, nested: { count: 1 }}",
      (key, item) => {
        if (typeof item === "number") {
          return item * 2;
        }
        return item;
      },
    );

    expect(value.answer).toBe(42);
    expect(value.nested.count).toBe(2);
  });

  test("reviver can remove object properties and array elements", () => {
    const objectValue = JSON5.parse("{keep: 1, drop: 2}", (key, item) => {
      if (key === "drop") {
        return undefined;
      }
      return item;
    });
    const arrayValue = JSON5.parse("[1, 2, 3]", (key, item) => {
      if (key === "1") {
        return undefined;
      }
      return item;
    });

    expect(objectValue.keep).toBe(1);
    expect(objectValue.drop).toBeUndefined();
    expect(arrayValue.length).toBe(3);
    expect(1 in arrayValue).toBe(false);
  });

  test("throws on malformed JSON5 syntax", () => {
    expect(() => JSON5.parse("{")).toThrow(SyntaxError);
    expect(() => JSON5.parse("{a:}")).toThrow(SyntaxError);
    expect(() => JSON5.parse("{a: 0x}")).toThrow(SyntaxError);
    expect(() => JSON5.parse("{a: '\\1'}")).toThrow(SyntaxError);
    expect(() => JSON5.parse("{\\u0021: 1}")).toThrow(SyntaxError);
    expect(() => JSON5.parse("{\\u00A0: 1}")).toThrow(SyntaxError);
    expect(() => JSON5.parse("/*")).toThrow(SyntaxError);
  });

  const expectParseError = (input, expectedMessage, expectedLine, expectedColumn) => {
    let caught = null;
    try {
      JSON5.parse(input);
    } catch (error) {
      caught = error;
    }
    expect(caught).toBeInstanceOf(SyntaxError);
    expect(caught.message).toBe(expectedMessage);
    expect(caught.lineNumber).toBe(expectedLine);
    expect(caught.columnNumber).toBe(expectedColumn);
  };

  test("counts LF, CR, CRLF, U+2028, and U+2029 as line terminators in error positions", () => {
    expectParseError("1\n\n}", "JSON5: invalid character '}' at 3:1", 3, 1);
    expectParseError("1\r\n\r\n}", "JSON5: invalid character '}' at 3:1", 3, 1);
    expectParseError("1\r\r}", "JSON5: invalid character '}' at 3:1", 3, 1);
    expectParseError("1\u2028\u2028}", "JSON5: invalid character '}' at 3:1", 3, 1);
    expectParseError("1\u2029\u2029}", "JSON5: invalid character '}' at 3:1", 3, 1);

    expectParseError("1\n\r}", "JSON5: invalid character '}' at 3:1", 3, 1);
    expectParseError("1\r\r\n}", "JSON5: invalid character '}' at 3:1", 3, 1);
  });

  test("counts line terminators inside single-line and multi-line comments", () => {
    expectParseError("//c\r}", "JSON5: invalid character '}' at 2:1", 2, 1);
    expectParseError("//c\r\n}", "JSON5: invalid character '}' at 2:1", 2, 1);
    expectParseError("//c\u2028}", "JSON5: invalid character '}' at 2:1", 2, 1);
    expectParseError("//c\u2029}", "JSON5: invalid character '}' at 2:1", 2, 1);

    expectParseError("/*\r\r*/}", "JSON5: invalid character '}' at 3:3", 3, 3);
    expectParseError("/*\r\n\u2028*/}", "JSON5: invalid character '}' at 3:3", 3, 3);
    expectParseError("/*\r", "JSON5: invalid end of input at 2:1", 2, 1);
    expectParseError("/*\r\n", "JSON5: invalid end of input at 2:1", 2, 1);
    expectParseError("/*\u2028", "JSON5: invalid end of input at 2:1", 2, 1);
    expectParseError("/*\u2029", "JSON5: invalid end of input at 2:1", 2, 1);
  });

  test("counts line terminators in string line continuations and unescaped U+2028/U+2029", () => {
    expectParseError('"a\\\rb" }', "JSON5: invalid character '}' at 2:4", 2, 4);
    expectParseError('"a\\\r\nb" }', "JSON5: invalid character '}' at 2:4", 2, 4);
    expectParseError('"a\\\u2028b" }', "JSON5: invalid character '}' at 2:4", 2, 4);
    expectParseError('"a\\\u2029b" }', "JSON5: invalid character '}' at 2:4", 2, 4);
    expectParseError('"a\\\r', "JSON5: invalid end of input at 2:1", 2, 1);
    expectParseError('"a\\\r\n', "JSON5: invalid end of input at 2:1", 2, 1);

    expectParseError("'\u2028'}", "JSON5: invalid character '}' at 2:2", 2, 2);
    expectParseError("'\u2029'}", "JSON5: invalid character '}' at 2:2", 2, 2);
  });

  test("reports errors on a line terminator on the line it ends", () => {
    expectParseError('"\n"', "JSON5: invalid character '\\x0a' at 1:2", 1, 2);
    expectParseError('"\r"', "JSON5: invalid character '\\x0d' at 1:2", 1, 2);
    expectParseError('"x\r\ny"', "JSON5: invalid character '\\x0d' at 1:3", 1, 3);
    expectParseError("tru\ne", "JSON5: invalid character '\\x0a' at 1:4", 1, 4);
    expectParseError("tru\r\ne", "JSON5: invalid character '\\x0d' at 1:4", 1, 4);
    expectParseError('"a\\\rb\nc"', "JSON5: invalid character '\\x0a' at 2:2", 2, 2);
  });

  test("reports invalid unicode escapes in property names at the backslash", () => {
    expectParseError("{\\u0021:1}", "JSON5: invalid identifier character at 1:2", 1, 2);
    expectParseError("{a\\u0021:1}", "JSON5: invalid identifier character at 1:3", 1, 3);
    expectParseError("{\\u200C:1}", "JSON5: invalid identifier character at 1:2", 1, 2);
    expectParseError("{\\uD800:1}", "JSON5: invalid identifier character at 1:2", 1, 2);
    expectParseError("{\\u0061\\u0021:1}", "JSON5: invalid identifier character at 1:8", 1, 8);
    expectParseError("{\u{1D49C}\\u0021:1}", "JSON5: invalid identifier character at 1:4", 1, 4);

    expectParseError("{\r\\u0021:1}", "JSON5: invalid identifier character at 2:1", 2, 1);
    expectParseError("{\r\n\\u0021:1}", "JSON5: invalid identifier character at 2:1", 2, 1);
    expectParseError("{\u2028a\\u0021:1}", "JSON5: invalid identifier character at 2:2", 2, 2);
    expectParseError("{\u2029\\u0061\\u0021:1}", "JSON5: invalid identifier character at 2:7", 2, 7);
  });

  test("reports non-unicode and malformed hex property-name escapes at the invalid character", () => {
    expectParseError("{\\a:1}", "JSON5: invalid character 'a' at 1:3", 1, 3);
    expectParseError("{a\\a:1}", "JSON5: invalid character 'a' at 1:4", 1, 4);
    expectParseError("{\\", "JSON5: invalid end of input at 1:3", 1, 3);
    expectParseError("{\\u000g:1}", "JSON5: invalid character 'g' at 1:7", 1, 7);
    expectParseError("{a\\u000g:1}", "JSON5: invalid character 'g' at 1:8", 1, 8);
  });

  test("counts error columns in UTF-16 code units", () => {
    expectParseError('"\u{1F600}" }', "JSON5: invalid character '}' at 1:6", 1, 6);
  });

  test("names a refused character of the Basic Multilingual Plane", () => {
    expectParseError("[\u00A9]", "JSON5: invalid character '\u00A9' at 1:2", 1, 2);
    expectParseError("[\u2603]", "JSON5: invalid character '\u2603' at 1:2", 1, 2);
  });

  test("names a refused character outside the Basic Multilingual Plane whole where an array element is expected", () => {
    expectParseError("[\u{1F600}]", "JSON5: invalid character '\u{1F600}' at 1:2", 1, 2);
  });

  test("names a refused character outside the Basic Multilingual Plane whole where a value is expected", () => {
    expectParseError("\u{1F600}", "JSON5: invalid character '\u{1F600}' at 1:1", 1, 1);
  });

  test("names a refused character outside the Basic Multilingual Plane whole as an unquoted property name", () => {
    expectParseError("{\u{1F600}:1}", "JSON5: invalid character '\u{1F600}' at 1:2", 1, 2);
  });

  test("names a refused character outside the Basic Multilingual Plane whole after a backslash in a property name", () => {
    expectParseError("{\\\u{1F600}:1}", "JSON5: invalid character '\u{1F600}' at 1:3", 1, 3);
  });

  test("names a refused character outside the Basic Multilingual Plane whole in a property name's unicode escape", () => {
    expectParseError("{\\u000\u{1F600}:1}", "JSON5: invalid character '\u{1F600}' at 1:7", 1, 7);
  });

  test("names a refused character outside the Basic Multilingual Plane whole where a property's colon is expected", () => {
    expectParseError("{a\u{1F600}:1}", "JSON5: invalid character '\u{1F600}' at 1:3", 1, 3);
  });

  test("names a refused character outside the Basic Multilingual Plane whole after a property's value", () => {
    expectParseError("{a:1 \u{1F600}}", "JSON5: invalid character '\u{1F600}' at 1:6", 1, 6);
  });

  test("names a refused character outside the Basic Multilingual Plane whole after an array element", () => {
    expectParseError("[1 \u{1F600}]", "JSON5: invalid character '\u{1F600}' at 1:4", 1, 4);
  });

  test("names a refused character outside the Basic Multilingual Plane whole inside a literal", () => {
    expectParseError("tru\u{1F600}", "JSON5: invalid character '\u{1F600}' at 1:4", 1, 4);
  });

  test("names a refused character outside the Basic Multilingual Plane whole after a number's sign", () => {
    expectParseError("-\u{1F600}", "JSON5: invalid character '\u{1F600}' at 1:2", 1, 2);
  });

  test("names a refused character outside the Basic Multilingual Plane whole in a number's exponent", () => {
    expectParseError("1e\u{1F600}", "JSON5: invalid character '\u{1F600}' at 1:3", 1, 3);
  });

  test("names a refused character outside the Basic Multilingual Plane whole in a hexadecimal number", () => {
    expectParseError("0x\u{1F600}", "JSON5: invalid character '\u{1F600}' at 1:3", 1, 3);
  });

  test("names a refused character outside the Basic Multilingual Plane whole in the input left after a number", () => {
    expectParseError("1 \u{1F600}", "JSON5: invalid character '\u{1F600}' at 1:3", 1, 3);
  });

  test("counts a refused character's column in UTF-16 code units after one outside the Basic Multilingual Plane", () => {
    expectParseError('"\u{1F600}" \u{1F600}', "JSON5: invalid character '\u{1F600}' at 1:6", 1, 6);
  });

  test("names an unpaired surrogate by its code point", () => {
    expectParseError("[\uD83D]", "JSON5: invalid character 'U+D83D' at 1:2", 1, 2);
    expectParseError("[\uDE00]", "JSON5: invalid character 'U+DE00' at 1:2", 1, 2);
  });

  test("reviver receives context with source for primitives", () => {
    const sources = {};
    JSON5.parse(
      "{a: 42, b: 'hello', c: true, d: null}",
      (key, value, context) => {
        if (key !== "" && context.source !== undefined) {
          sources[key] = context.source;
        }
        return value;
      },
    );
    expect(sources.a).toBe("42");
    expect(sources.b).toBe("'hello'");
    expect(sources.c).toBe("true");
    expect(sources.d).toBe("null");
  });

  test("reviver context has no source for objects and arrays", () => {
    const results = [];
    JSON5.parse("{obj: {x: 1}, arr: [2]}", (key, value, context) => {
      if (key !== "") {
        results.push({ key, has: "source" in context });
      }
      return value;
    });
    expect(results).toEqual([
      { key: "x", has: true },
      { key: "obj", has: false },
      { key: "0", has: true },
      { key: "arr", has: false },
    ]);
  });

  test("reviver source preserves raw JSON5 text", () => {
    const sources = {};
    JSON5.parse(
      "{a: Infinity, b: NaN, c: 0xFF, d: +1}",
      (key, value, context) => {
        if (key !== "" && context.source !== undefined) {
          sources[key] = context.source;
        }
        return value;
      },
    );
    expect(sources.a).toBe("Infinity");
    expect(sources.b).toBe("NaN");
    expect(sources.c).toBe("0xFF");
    expect(sources.d).toBe("+1");
  });

  // #2649: the parser's scans (comments, spaces, identifiers, numbers) match no RegExp a script can see
  test("leaves the script's RegExp match state alone, parsed or refused", () => {
    /(keep)/.exec("xkeepx");
    const value = JSON5.parse("{a: 0x1F, // c\n b: [1.5e3, +Infinity], 'c': \"d\"}");
    let refused = 0;
    try { JSON5.parse("{a: 01}"); } catch (e) { refused = refused + 1; }
    const seen = [RegExp.$1, RegExp.lastMatch, RegExp.input, value.a, refused];
    expect(seen).toEqual(["keep", "keep", "xkeepx", 31, 1]);
  });

  test("leaves the script's RegExp match state alone when a .json5 module is imported", async () => {
    /(keep)/.exec("xkeepx");
    const mod = await import("./helpers/legacy-statics.json5");
    const seen = [RegExp.$1, RegExp.lastMatch, RegExp.input, mod.n];
    expect(seen).toEqual(["keep", "keep", "xkeepx", 31]);
  });

  test("reads a letter Unicode 18.0.0 adds as an unquoted key", () => {
    // U+A7DD LATIN CAPITAL LETTER CLOSED OMEGA, raw and escaped
    expect(JSON5.parse("{\uA7DD:1}")).toEqual({ "\uA7DD": 1 });
    expect(JSON5.parse("{\\uA7DD:1}")).toEqual({ "\uA7DD": 1 });
    expect(JSON5.parse("{a\u1ADE:1}")).toEqual({ "a\u1ADE": 1 });
  });
});
