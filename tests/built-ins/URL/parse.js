/*---
description: URL.parse static method
features: [URL]
---*/

describe("URL.parse", () => {
  test("is an enumerable, writable, configurable static method", () => {
    const desc = Object.getOwnPropertyDescriptor(URL, "parse");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("parse");
    expect(desc.value.length).toBe(1);
  });

  test("returns a URL object for a valid absolute URL", () => {
    const url = URL.parse("https://example.com/path");
    expect(url).not.toBe(null);
    expect(url.href).toBe("https://example.com/path");
  });

  test("returns null for an invalid URL", () => {
    const result = URL.parse("not-a-url");
    expect(result).toBe(null);
  });

  test("returns null for empty string", () => {
    expect(URL.parse("")).toBe(null);
  });

  test("returns null for relative URL without base", () => {
    expect(URL.parse("/path")).toBe(null);
  });

  test("works with a string base URL", () => {
    const url = URL.parse("/path", "https://example.com");
    expect(url).not.toBe(null);
    expect(url.href).toBe("https://example.com/path");
  });

  test("works with a URL object as base", () => {
    const base = new URL("https://example.com/dir/");
    const url = URL.parse("file.html", base);
    expect(url).not.toBe(null);
    expect(url.href).toBe("https://example.com/dir/file.html");
  });

  test("returns null when base is invalid", () => {
    const result = URL.parse("/path", "not-valid");
    expect(result).toBe(null);
  });

  test("returned object has correct components", () => {
    const url = URL.parse("https://example.com:9000/search?q=hello#section");
    expect(url.hostname).toBe("example.com");
    expect(url.port).toBe("9000");
    expect(url.pathname).toBe("/search");
    expect(url.search).toBe("?q=hello");
    expect(url.hash).toBe("#section");
  });

  test("percent-encodes non-ASCII code points as UTF-8", () => {
    expect(URL.parse("http://h/éĀ?é#é").href).toBe(
      "http://h/%C3%A9%C4%80?%C3%A9#%C3%A9",
    );
  });
});

describe("URL.parse's argument conversion (Web IDL USVString)", () => {
  test("a Symbol in either position is a TypeError", () => {
    expect(() => URL.parse(Symbol("x"), "https://example.com/")).toThrow(TypeError);
    expect(() => URL.parse("https://example.com/", Symbol("b"))).toThrow(TypeError);
    expect(() => URL.parse(Object(Symbol("x")))).toThrow(TypeError);
  });

  test("an error from an argument's toString reaches the caller instead of null", () => {
    expect(() => URL.parse({ toString() { throw new RangeError("bad"); } }, "https://example.com/")).toThrow(RangeError);
    expect(() => URL.parse("a", { toString() { throw new RangeError("bad"); } })).toThrow(RangeError);
  });

  test("url converts before base, once each", () => {
    const log = [];
    const arg = (name, s) => ({ toString() { log.push(name); return s; } });
    expect(URL.parse(arg("url", "p"), arg("base", "https://example.com/")).href).toBe("https://example.com/p");
    expect(log).toEqual(["url", "base"]);
  });

  test("text that does not parse still gives null, after converting", () => {
    expect(URL.parse({ toString() { return "nope"; } })).toBe(null);
    expect(URL.parse("a", { toString() { return "nope"; } })).toBe(null);
  });
});
