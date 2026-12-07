/*---
description: String.prototype.startsWith works correctly
features: [String.prototype.startsWith]
---*/

describe("String.prototype.startsWith", () => {
  test("basic matching", () => {
    expect("hello world".startsWith("hello")).toBe(true);
    expect("hello world".startsWith("world")).toBe(false);
  });

  test("with position argument", () => {
    expect("hello world".startsWith("world", 6)).toBe(true);
    expect("hello world".startsWith("hello", 1)).toBe(false);
  });

  test("empty search string always true", () => {
    expect("hello".startsWith("")).toBe(true);
    expect("".startsWith("")).toBe(true);
  });

  test("search string longer than string", () => {
    expect("a".startsWith("ab")).toBe(false);
  });

  test("case sensitive", () => {
    expect("Hello".startsWith("hello")).toBe(false);
  });

  test("throws TypeError for regexp argument", () => {
    expect(() => { "hello".startsWith(/hel/); }).toThrow(TypeError);
  });

  test("throws TypeError for object with Symbol.match truthy", () => {
    expect(() => { "hello".startsWith({ [Symbol.match]: true }); }).toThrow(TypeError);
  });

  test("allows object with Symbol.match false", () => {
    expect("hello".startsWith({ [Symbol.match]: false })).toBe(false);
  });

  test("keeps a runtime search string when converting position runs garbage collection", () => {
    let sink = null;
    const position = {
      valueOf() {
        Goccia.gc();
        for (const i of Array.from({ length: 200 }, (_, k) => k)) {
          sink = { i, pad: [i, i + 1, i + 2] };
        }
        return 4;
      },
    };
    const haystack = "abc-s" + 10 + "-xyz";
    const search = "s" + 10;
    expect(haystack.startsWith(search, position)).toBe(true);
    expect(sink.i).toBe(199);
  });

  test("keeps a coerced non-string search argument when converting position runs garbage collection", () => {
    let sink = "";
    const position = {
      valueOf() {
        Goccia.gc();
        sink = "zzzzzzzz-" + 1;
        return 4;
      },
    };
    const search = {
      toString() {
        return "s" + 42;
      },
    };
    const haystack = "abc-s" + 42 + "-xyz";
    Goccia.gc();
    expect(haystack.startsWith(search, position)).toBe(true);
    expect(sink).toBe("zzzzzzzz-1");
  });
});
