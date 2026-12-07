/*---
description: String.prototype.endsWith works correctly
features: [String.prototype.endsWith]
---*/

describe("String.prototype.endsWith", () => {
  test("basic matching", () => {
    expect("hello world".endsWith("world")).toBe(true);
    expect("hello world".endsWith("hello")).toBe(false);
  });

  test("with endPosition argument", () => {
    expect("hello world".endsWith("hello", 5)).toBe(true);
    expect("hello world".endsWith("world", 5)).toBe(false);
  });

  test("empty search string always true", () => {
    expect("hello".endsWith("")).toBe(true);
    expect("".endsWith("")).toBe(true);
  });

  test("search string longer than string", () => {
    expect("a".endsWith("ab")).toBe(false);
  });

  test("case sensitive", () => {
    expect("Hello".endsWith("hello")).toBe(false);
  });

  test("entire string match", () => {
    expect("hello".endsWith("hello")).toBe(true);
  });

  test("throws TypeError for regexp argument", () => {
    expect(() => { "hello".endsWith(/lo/); }).toThrow(TypeError);
  });

  test("throws TypeError for object with Symbol.match truthy", () => {
    expect(() => { "hello".endsWith({ [Symbol.match]: true }); }).toThrow(TypeError);
  });

  test("allows object with Symbol.match false", () => {
    expect("hello".endsWith({ [Symbol.match]: false })).toBe(false);
  });

  test("keeps a runtime search string when converting endPosition runs garbage collection", () => {
    let sink = null;
    const haystack = "abc-s" + 10 + "-xyz";
    const endPosition = {
      valueOf() {
        Goccia.gc();
        for (const i of Array.from({ length: 200 }, (_, k) => k)) {
          sink = { i, pad: [i, i + 1, i + 2] };
        }
        return haystack.length - 4;
      },
    };
    const search = "s" + 10;
    expect(haystack.endsWith(search, endPosition)).toBe(true);
    expect(sink.i).toBe(199);
  });

  test("keeps a coerced non-string search argument when converting endPosition runs garbage collection", () => {
    let sink = "";
    const haystack = "abc-s" + 42 + "-xyz";
    const endPosition = {
      valueOf() {
        Goccia.gc();
        sink = "zzzzzzzz-" + 1;
        return haystack.length - 4;
      },
    };
    const search = {
      toString() {
        return "s" + 42;
      },
    };
    Goccia.gc();
    expect(haystack.endsWith(search, endPosition)).toBe(true);
    expect(sink).toBe("zzzzzzzz-1");
  });
});
