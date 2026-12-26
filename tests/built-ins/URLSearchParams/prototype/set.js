/*---
description: URLSearchParams.prototype.set
features: [URLSearchParams]
---*/

describe("URLSearchParams.prototype.set", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(URLSearchParams.prototype, "set");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("set");
    expect(desc.value.length).toBe(2);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new URLSearchParams("a=1"), "set")).toBe(false);
  });

  test("setting via url.searchParams updates url.search", () => {
    const url = new URL("https://example.com/?a=1&b=2");
    url.searchParams.set("a", "99");
    expect(url.search).toBe("?a=99&b=2");
  });

  test("sets a new key-value pair", () => {
    const params = new URLSearchParams();
    params.set("a", "1");
    expect(params.get("a")).toBe("1");
  });

  test("updates the first occurrence of an existing key", () => {
    const params = new URLSearchParams("a=old");
    params.set("a", "new");
    expect(params.get("a")).toBe("new");
  });

  test("removes duplicates, leaving only the updated first occurrence", () => {
    const params = new URLSearchParams("a=1&b=x&a=2&a=3");
    params.set("a", "99");
    expect(params.getAll("a")).toEqual(["99"]);
  });

  test("position of the first occurrence is preserved", () => {
    const params = new URLSearchParams("a=1&b=2&a=3");
    params.set("a", "99");
    const keys = [];
    for (const [k] of params.entries()) {
      keys.push(k);
    }
    expect(keys[0]).toBe("a");
    expect(keys[1]).toBe("b");
  });

  test("size is correct after set removes duplicates", () => {
    const params = new URLSearchParams("a=1&a=2&a=3");
    params.set("a", "x");
    expect(params.size).toBe(1);
  });

  test("set with empty string value", () => {
    const params = new URLSearchParams("a=1");
    params.set("a", "");
    expect(params.get("a")).toBe("");
  });

  test("set encodes value with special characters", () => {
    const params = new URLSearchParams();
    params.set("q", "hello world");
    expect(params.get("q")).toBe("hello world");
    expect(params.toString()).toContain("q=hello+world");
  });

  test("setting a name with a lone surrogate replaces the parsed entry", () => {
    const params = new URLSearchParams("\ud800=x");
    params.set("\ud800", "y\udc00");
    expect(params.toString()).toBe("%EF%BF%BD=y%EF%BF%BD");
  });
});

describe("URLSearchParams.prototype.set's argument conversion (Web IDL USVString)", () => {
  test("a Symbol name or value is a TypeError, and nothing changes", () => {
    const p = new URLSearchParams("a=1");
    expect(() => p.set(Symbol("k"), "v")).toThrow(TypeError);
    expect(() => p.set("k", Symbol("v"))).toThrow(TypeError);
    expect(() => p.set(Object(Symbol("k")), "v")).toThrow(TypeError);
    expect(p.toString()).toBe("a=1");
  });

  test("name converts before value, once each", () => {
    const log = [];
    const arg = (s) => ({ toString() { log.push(s); return s; } });
    const p = new URLSearchParams();
    p.set(arg("k"), arg("v"));
    expect(log).toEqual(["k", "v"]);
    expect(p.toString()).toBe("k=v");
  });

  test("an error from name's conversion wins, and value is not converted", () => {
    const log = [];
    const p = new URLSearchParams();
    expect(() => p.set({ toString() { throw new RangeError("name"); } }, { toString() { log.push("value"); return "v"; } })).toThrow(RangeError);
    expect(log).toEqual([]);
  });
});
