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

  test("string value preserves raw U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams("a=\uFFFF&b=\uFFFE");
    expect(params.get("a")).toBe("\uFFFF");
    expect(params.get("b")).toBe("\uFFFE");
  });

  test("string value preserves percent-encoded U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams("a=%EF%BF%BF&b=%EF%BF%BE");
    expect(params.get("a")).toBe("\uFFFF");
    expect(params.get("b")).toBe("\uFFFE");
  });

  test("string name preserves raw U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams("\uFFFF=1&\uFFFE=2");
    expect([...params.keys()]).toEqual(["\uFFFF", "\uFFFE"]);
  });

  test("string name preserves percent-encoded U+FFFE and U+FFFF", () => {
    const params = new URLSearchParams("%EF%BF%BF=1&%EF%BF%BE=2");
    expect([...params.keys()]).toEqual(["\uFFFF", "\uFFFE"]);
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

  test("string replaces a truncated percent-encoded U+FFFF with U+FFFD", () => {
    const params = new URLSearchParams("a=%EF%BF");
    expect(params.get("a")).toBe("\uFFFD");
  });
});

describe("URLSearchParams's operations, as Web IDL defines them", () => {
  test.each([
    ["append", 2],
    ["delete", 1],
    ["get", 1],
    ["getAll", 1],
    ["has", 1],
    ["set", 2],
    ["sort", 0],
    ["entries", 0],
    ["keys", 0],
    ["values", 0],
    ["forEach", 1],
    ["toString", 0],
  ])("URLSearchParams.prototype.%s is an enumerable, writable, configurable method", (key, length) => {
    const desc = Object.getOwnPropertyDescriptor(URLSearchParams.prototype, key);
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe(key);
    expect(desc.value.length).toBe(length);
  });

  test.each([
    ["append"],
    ["delete"],
    ["get"],
    ["getAll"],
    ["has"],
    ["set"],
    ["sort"],
    ["entries"],
    ["keys"],
    ["values"],
    ["forEach"],
    ["toString"],
  ])("an instance has no own %s", (key) => {
    expect(Object.hasOwn(new URLSearchParams("a=1"), key)).toBe(false);
  });

  test("its iterators' next is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(new URLSearchParams("a=1").keys()), "next");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("next");
    expect(desc.value.length).toBe(0);
  });

  test("Object.keys lists the prototype's members in the order they are defined", () => {
    expect(Object.keys(URLSearchParams.prototype)).toEqual(["size", "append", "delete", "get", "getAll", "has", "set", "sort", "toString", "forEach", "keys", "values", "entries"]);
  });

  test("Object.keys lists the static operations in the order they are defined", () => {
    expect(Object.keys(URLSearchParams)).toEqual([]);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(URLSearchParams.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(URLSearchParams.prototype.propertyIsEnumerable(Symbol.iterator)).toBe(false);
    expect(URLSearchParams.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });
});
