/*---
description: URL.canParse static method
features: [URL]
---*/

describe("URL.canParse", () => {
  test("is an enumerable, writable, configurable static method", () => {
    const desc = Object.getOwnPropertyDescriptor(URL, "canParse");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("canParse");
    expect(desc.value.length).toBe(1);
  });

  test("returns true for a valid absolute URL", () => {
    expect(URL.canParse("https://example.com")).toBe(true);
  });

  test("returns true for URL with all components", () => {
    expect(URL.canParse("https://user:pass@example.com:8080/path?q=1#hash")).toBe(true);
  });

  test("returns false for an invalid URL without base", () => {
    expect(URL.canParse("not-a-url")).toBe(false);
  });

  test("returns false for empty string", () => {
    expect(URL.canParse("")).toBe(false);
  });

  test("returns true for valid relative URL with base", () => {
    expect(URL.canParse("/path", "https://example.com")).toBe(true);
  });

  test("returns true for relative URL with base URL object", () => {
    const base = new URL("https://example.com/foo/");
    expect(URL.canParse("bar", base)).toBe(true);
  });

  test("returns false for relative URL with invalid base string", () => {
    expect(URL.canParse("/path", "not-valid")).toBe(false);
  });

  test("returns false for relative path without base", () => {
    expect(URL.canParse("/path")).toBe(false);
  });

  test("returns true for http URL", () => {
    expect(URL.canParse("http://example.com/page")).toBe(true);
  });

  test("returns true for file URL", () => {
    expect(URL.canParse("file:///home/user/file.txt")).toBe(true);
  });

  test("returns true for a URL with non-ASCII path, query and fragment", () => {
    expect(URL.canParse("http://h/éĀ?é#\u{1F600}")).toBe(true);
  });

  test("returns true for IPv4 and IPv6 hosts in any form the host parser reads", () => {
    expect(URL.canParse("http://0x7f.1/")).toBe(true);
    expect(URL.canParse("http://[::127.0.0.1]/")).toBe(true);
  });

  test("returns false for a host the host parser refuses", () => {
    expect(URL.canParse("http://256.256.256.256/")).toBe(false);
    expect(URL.canParse("http://foo.0x4/")).toBe(false);
    expect(URL.canParse("http://[0::0::0]/")).toBe(false);
    expect(URL.canParse("http://a%2541/x")).toBe(false);
    expect(URL.canParse("http://ho%01st/")).toBe(false);
    expect(URL.canParse("foo://:80/")).toBe(false);
  });
});

describe("URL.canParse's argument conversion (Web IDL USVString)", () => {
  test("a Symbol in either position is a TypeError", () => {
    expect(() => URL.canParse(Symbol("x"), "https://example.com/")).toThrow(TypeError);
    expect(() => URL.canParse("https://example.com/", Symbol("b"))).toThrow(TypeError);
    expect(() => URL.canParse(Object(Symbol("x")))).toThrow(TypeError);
  });

  test("an error from an argument's toString reaches the caller", () => {
    expect(() => URL.canParse({ toString() { throw new RangeError("bad"); } })).toThrow(RangeError);
    expect(() => URL.canParse("a", { toString() { throw new RangeError("bad"); } })).toThrow(RangeError);
  });

  test("text that does not parse still gives false", () => {
    expect(URL.canParse({ toString() { return "nope"; } })).toBe(false);
  });
});
