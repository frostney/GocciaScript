import * as TOML from "goccia:toml";

describe("TOML.parse", () => {
  test("parses scalars, strings, arrays, tables, and arrays of tables", () => {
    const value = TOML.parse(`
title = "TOML Example"
enabled = true
count = 42
ratio = 3.1415
createdAt = 1979-05-27T07:32:00Z
alarmAt = 07:32
tags = ["alpha", "beta", { nested = true }]

[database]
server = "192.168.1.1"
ports = [8001, 8001, 8002]

[[products]]
name = "Hammer"
sku = 738594937

[[products]]
name = "Nail"
sku = 284758393
color = "gray"
`);

    expect(value.title).toBe("TOML Example");
    expect(value.enabled).toBe(true);
    expect(value.count).toBe(42);
    expect(value.ratio).toBe(3.1415);
    expect(value.createdAt).toBe("1979-05-27T07:32:00Z");
    expect(value.alarmAt).toBe("07:32");
    expect(value.tags.length).toBe(3);
    expect(value.tags[2].nested).toBe(true);
    expect(value.database.server).toBe("192.168.1.1");
    expect(value.database.ports[2]).toBe(8002);
    expect(value.products.length).toBe(2);
    expect(value.products[0].name).toBe("Hammer");
    expect(value.products[1].color).toBe("gray");
  });

  test("parses dotted keys, quoted keys, and inline tables", () => {
    const value = TOML.parse(`
fruit.name = "apple"
fruit.color = "red"
"google.com" = true
site."example.org".enabled = false
point = { x = 1, y = 2, meta = { label = "origin" } }
`);

    expect(value.fruit.name).toBe("apple");
    expect(value.fruit.color).toBe("red");
    expect(value["google.com"]).toBe(true);
    expect(value.site["example.org"].enabled).toBe(false);
    expect(value.point.x).toBe(1);
    expect(value.point.meta.label).toBe("origin");
  });

  test("parses multiline basic and literal strings", () => {
    const value = TOML.parse(
      [
        'basic = """',
        "Roses are red",
        "Violets are blue",
        '"""',
        'joined = """',
        "The quick brown \\",
        "",
        "  fox jumps over \\",
        "    the lazy dog.",
        '"""',
        "literal = '''",
        "C:\\Users\\nodejs\\templates",
        "Line two",
        "'''",
        "",
      ].join("\n"),
    );

    expect(value.basic).toBe("Roses are red\nViolets are blue\n");
    expect(value.joined).toBe("The quick brown fox jumps over the lazy dog.\n");
    expect(value.literal).toBe("C:\\Users\\nodejs\\templates\nLine two\n");
  });

  test("normalizes CRLF multiline strings to LF", () => {
    const value = TOML.parse(
      'basic = """\r\nRoses are red\r\nViolets are blue\r\n"""\r\n' +
        "literal = '''\r\nC:\\Users\\nodejs\\templates\r\nLine two\r\n'''\r\n",
    );

    expect(value.basic).toBe("Roses are red\nViolets are blue\n");
    expect(value.literal).toBe("C:\\Users\\nodejs\\templates\nLine two\n");
  });

  test("parses integer bases and special floats", () => {
    const value = TOML.parse(`
decimal = 1_000
hex = 0xDEAD_BEEF
octal = 0o755
binary = 0b11010110
positiveInfinity = inf
negativeInfinity = -inf
nanValue = nan
`);

    expect(value.decimal).toBe(1000);
    expect(value.hex).toBe(0xdeadbeef);
    expect(value.octal).toBe(493);
    expect(value.binary).toBe(214);
    expect(value.positiveInfinity).toBe(Infinity);
    expect(value.negativeInfinity).toBe(-Infinity);
    expect(Number.isNaN(value.nanValue)).toBe(true);
  });

  test.each([
    ["decimal", "9223372036854775807"],
    ["hexadecimal", "0x7fffffffffffffff"],
    ["octal", "0o777777777777777777777"],
    ["binary", "0b" + "1".repeat(63)],
  ])("reads the largest 64-bit integer in %s", (_, text) => {
    expect(TOML.parse(`a = ${text}\n`).a).toBe(2 ** 63);
  });

  test("reads the smallest 64-bit integer", () => {
    expect(TOML.parse("a = -9223372036854775808\n").a).toBe(-(2 ** 63));
  });

  test("reads the largest 64-bit integer after a plus sign", () => {
    expect(TOML.parse("a = +9223372036854775807\n").a).toBe(2 ** 63);
  });

  // 2^63, 2^64 and 2^64 + 5 in each base. TOML: "If an integer cannot be represented losslessly, an error must be thrown."
  test.each([
    ["decimal 2^63", "9223372036854775808"],
    ["decimal 2^63 with a plus sign", "+9223372036854775808"],
    ["decimal 2^64", "18446744073709551616"],
    ["decimal below -2^63", "-9223372036854775809"],
    ["decimal -2^64", "-18446744073709551616"],
    ["hexadecimal 2^63", "0x8000000000000000"],
    ["hexadecimal 2^64", "0x10000000000000000"],
    ["hexadecimal 2^64 + 5", "0x10000000000000005"],
    ["octal 2^63", "0o1000000000000000000000"],
    ["octal 2^64", "0o2000000000000000000000"],
    ["octal 2^64 + 5", "0o2000000000000000000005"],
    ["binary 2^63", "0b1" + "0".repeat(63)],
    ["binary 2^64", "0b1" + "0".repeat(64)],
    ["binary 2^64 + 5", "0b1" + "0".repeat(61) + "101"],
  ])("throws on an integer past 64 bits: %s", (_, text) => {
    expect(() => TOML.parse(`a = ${text}\n`)).toThrow(SyntaxError);
  });

  test.each([["0x", "f", 15], ["0o", "7", 7], ["0b", "1", 1]])(
    "leading zeros after %s never change an integer",
    (prefix, digit, value) => {
      for (const zeros of [1, 20, 254, 300, 5000]) {
        expect(TOML.parse(`a = ${prefix}${"0".repeat(zeros)}${digit}\n`).a).toBe(value);
        expect(TOML.parse(`a = ${prefix}${"0_".repeat(zeros)}${digit}\n`).a).toBe(value);
      }
    },
  );

  test("throws on duplicate keys and incompatible redefinitions", () => {
    expect(() =>
      TOML.parse(`
name = "first"
name = "second"
`),
    ).toThrow(SyntaxError);

    expect(() =>
      TOML.parse(`
fruit.apple = 1
fruit.apple.smooth = true
`),
    ).toThrow(SyntaxError);

    expect(() =>
      TOML.parse(`
point = { x = 1 }
point.y = 2
`),
    ).toThrow(SyntaxError);

    expect(() =>
      TOML.parse(`
items = [{ name = "first" }]
[items.metadata]
enabled = true
`),
    ).toThrow(SyntaxError);

    expect(() =>
      TOML.parse(`
items = []
[[items.metadata]]
`),
    ).toThrow(SyntaxError);

    expect(() =>
      TOML.parse(`
items = []
items.metadata = true
`),
    ).toThrow(SyntaxError);
  });

  test("throws on an error after a key of 300,000 parts", () => {
    // Freeing one nested table inside the other overflowed the native stack here on arm64 macOS and ended the
    // process. Goccia.TOML.Test.pas has the same rule for a smaller stack.
    expect(() => TOML.parse(`${"a.".repeat(299999)}a = 1\n!`)).toThrow(SyntaxError);
  });

  test("throws on invalid literals", () => {
    expect(() => TOML.parse("flag = TRUE")).toThrow(SyntaxError);
    expect(() => TOML.parse("value = .7")).toThrow(SyntaxError);
    expect(() => TOML.parse("value = 7.")).toThrow(SyntaxError);
    expect(() => TOML.parse("value = 01")).toThrow(SyntaxError);
    expect(() => TOML.parse("value = 0x_FF")).toThrow(SyntaxError);
    expect(() => TOML.parse("value = INF")).toThrow(SyntaxError);
    expect(() => TOML.parse("value = NAN")).toThrow(SyntaxError);
    expect(() => TOML.parse('text = "\\q"')).toThrow(SyntaxError);
  });

  test("duplicate table error message preserves U+FFFF and U+FFFE", () => {
    let caught = null;
    try {
      TOML.parse('["\uFFFF\uFFFE"]\n["\uFFFF\uFFFE"]');
    } catch (error) {
      caught = error;
    }
    expect(caught instanceof SyntaxError).toBe(true);
    expect(caught.message).toContain('"\uFFFF\uFFFE"');
  });

  test("parses long strings and comment runs spanning multiple limit polls", () => {
    const body = "x".repeat(10000);
    const comments = "# c\n".repeat(2000);
    const parsed = TOML.parse(
      `${comments}basic = "${body}"\nliteral = '${body}'\nmultiBasic = """\n${body}"""\nmultiLiteral = '''\n${body}'''\n`,
    );
    expect(parsed.basic).toBe(body);
    expect(parsed.literal).toBe(body);
    expect(parsed.multiBasic).toBe(body);
    expect(parsed.multiLiteral).toBe(body);
  });

  test("rejects a control character past multiple limit polls", () => {
    expect(() => TOML.parse(" ".repeat(10000) + "\x01")).toThrow(SyntaxError);
  });
});
