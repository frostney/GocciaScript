/*---
description: URLSearchParams constructor
features: [URLSearchParams]
---*/

describe("URLSearchParams constructor", () => {
  test("no arguments creates empty params", () => {
    const params = new URLSearchParams();
    expect(params.size).toBe(0);
  });

  test("string argument parses key=value pairs", () => {
    const params = new URLSearchParams("a=1&b=2");
    expect(params.get("a")).toBe("1");
    expect(params.get("b")).toBe("2");
    expect(params.size).toBe(2);
  });

  test("string with leading question mark strips it", () => {
    const params = new URLSearchParams("?a=1&b=2");
    expect(params.get("a")).toBe("1");
    expect(params.get("b")).toBe("2");
  });

  test("array of pairs initializes params", () => {
    const params = new URLSearchParams([["a", "1"], ["b", "2"]]);
    expect(params.get("a")).toBe("1");
    expect(params.get("b")).toBe("2");
  });

  test("array allows duplicate keys", () => {
    const params = new URLSearchParams([["a", "1"], ["a", "2"]]);
    expect(params.getAll("a")).toEqual(["1", "2"]);
  });

  test("object initializes params from own enumerable properties", () => {
    const params = new URLSearchParams({ a: "1", b: "2" });
    expect(params.get("a")).toBe("1");
    expect(params.get("b")).toBe("2");
  });

  test("copy from another URLSearchParams", () => {
    const source = new URLSearchParams("x=10&y=20");
    const copy = new URLSearchParams(source);
    expect(copy.get("x")).toBe("10");
    expect(copy.get("y")).toBe("20");
  });

  test("empty string creates empty params", () => {
    const params = new URLSearchParams("");
    expect(params.size).toBe(0);
  });

  test("string with encoded characters is decoded", () => {
    const params = new URLSearchParams("a=hello%20world");
    expect(params.get("a")).toBe("hello world");
  });

  test("plus sign in string is decoded as space", () => {
    const params = new URLSearchParams("a=hello+world");
    expect(params.get("a")).toBe("hello world");
  });

  test("malformed pair with fewer than 2 elements throws", () => {
    expect(() => {
      new URLSearchParams([["only-name"]]);
    }).toThrow(TypeError);
  });

  test("malformed pair with no elements throws", () => {
    expect(() => {
      new URLSearchParams([[]]);
    }).toThrow(TypeError);
  });

  test("malformed pair with more than 2 elements throws", () => {
    expect(() => {
      new URLSearchParams([["a", "1", "extra"]]);
    }).toThrow(TypeError);
  });

  test("numeric argument is coerced to string and parsed", () => {
    // URLSearchParams(123) coerces 123 to "123" then parses as form-encoded
    const params = new URLSearchParams(123);
    // "123" (no "=") parses as key "123" with empty value → "123="
    expect(params.toString()).toBe("123=");
  });

  test("explicit undefined init creates empty params", () => {
    const params = new URLSearchParams(undefined);
    expect(params.size).toBe(0);
    expect(params.toString()).toBe("");
  });

  test("names and values from an object or a sequence have lone surrogates replaced", () => {
    expect(new URLSearchParams({ "\ud800": "\udc00" }).get("�")).toBe("�");
    expect(new URLSearchParams([["\ud800", "\udc00"]]).get("�")).toBe("�");
  });

  test("object keys that become the same USVString are one entry holding the later value", () => {
    const params = new URLSearchParams({ "\ud800": "a", b: "x", "�": "c" });
    expect(params.size).toBe(2);
    expect(params.toString()).toBe("%EF%BF%BD=c&b=x");
  });

  test("sequence pairs that become the same USVString stay separate", () => {
    const params = new URLSearchParams([["\ud800", "a"], ["�", "b"]]);
    expect(params.size).toBe(2);
    expect(params.getAll("�")).toEqual(["a", "b"]);
  });

  test("string value preserves raw U+FFFF", () => {
    const value = new URLSearchParams("a=\uFFFF").get("a");
    expect(value).toBe("\uFFFF");
    expect(value.codePointAt(0)).toBe(0xffff);
  });

  test("string value preserves raw U+FFFE", () => {
    const value = new URLSearchParams("a=\uFFFE").get("a");
    expect(value).toBe("\uFFFE");
    expect(value.codePointAt(0)).toBe(0xfffe);
  });

  test("string value preserves percent-encoded U+FFFF", () => {
    const value = new URLSearchParams("a=%EF%BF%BF").get("a");
    expect(value).toBe("\uFFFF");
    expect(value.codePointAt(0)).toBe(0xffff);
  });

  test("string value preserves percent-encoded U+FFFE", () => {
    const value = new URLSearchParams("a=%EF%BF%BE").get("a");
    expect(value).toBe("\uFFFE");
    expect(value.codePointAt(0)).toBe(0xfffe);
  });

  test("string name preserves raw U+FFFF", () => {
    const params = new URLSearchParams("\uFFFF=1");
    expect([...params.keys()]).toEqual(["\uFFFF"]);
    expect(params.get("\uFFFF")).toBe("1");
  });

  test("string name preserves raw U+FFFE", () => {
    const params = new URLSearchParams("\uFFFE=1");
    expect([...params.keys()]).toEqual(["\uFFFE"]);
    expect(params.get("\uFFFE")).toBe("1");
  });

  test("string name preserves percent-encoded U+FFFF", () => {
    const params = new URLSearchParams("%EF%BF%BF=1");
    expect([...params.keys()]).toEqual(["\uFFFF"]);
    expect(params.get("\uFFFF")).toBe("1");
  });

  test("string name preserves percent-encoded U+FFFE", () => {
    const params = new URLSearchParams("%EF%BF%BE=1");
    expect([...params.keys()]).toEqual(["\uFFFE"]);
    expect(params.get("\uFFFE")).toBe("1");
  });

  test("object initializer preserves U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams({ a: "\uFFFF", "\uFFFE": "1" });
    expect(params.get("a")).toBe("\uFFFF");
    expect(params.get("\uFFFE")).toBe("1");
  });

  test("string preserves other noncharacters and replacement character", () => {
    const params = new URLSearchParams(
      "a=%EF%BF%BD&b=%EF%B7%90&c=%F0%9F%BF%BE&d=%F4%8F%BF%BF"
    );
    expect(params.get("a")).toBe("\uFFFD");
    expect(params.get("b")).toBe("\uFDD0");
    expect(params.get("c")).toBe("\u{1FFFE}");
    expect(params.get("d")).toBe("\u{10FFFF}");
  });

  test("string replaces malformed percent-encoded UTF-8 sequences with U+FFFD", () => {
    const params = new URLSearchParams("a=%EF%BF&b=%FF");
    expect(params.get("a")).toBe("\uFFFD");
    expect(params.get("b")).toBe("\uFFFD");
  });
});
