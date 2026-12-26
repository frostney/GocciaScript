/*---
description: URLSearchParams.prototype.delete
features: [URLSearchParams]
---*/

describe("URLSearchParams.prototype.delete", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(URLSearchParams.prototype, "delete");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("delete");
    expect(desc.value.length).toBe(1);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new URLSearchParams("a=1"), "delete")).toBe(false);
  });

  test("deleting via url.searchParams updates url.search", () => {
    const url = new URL("https://example.com/?a=1&a=2&b=3");
    url.searchParams.delete("a");
    expect(url.search).toBe("?b=3");
  });

  test("deletes all entries with the given name", () => {
    const params = new URLSearchParams("a=1&b=2&a=3");
    params.delete("a");
    expect(params.has("a")).toBe(false);
    expect(params.get("b")).toBe("2");
  });

  test("deleting nonexistent key does nothing", () => {
    const params = new URLSearchParams("a=1");
    params.delete("z");
    expect(params.size).toBe(1);
  });

  test("size decreases after delete", () => {
    const params = new URLSearchParams("a=1&b=2");
    params.delete("a");
    expect(params.size).toBe(1);
  });

  test("delete with value removes only matching entry", () => {
    const params = new URLSearchParams("a=1&a=2&a=3");
    params.delete("a", "2");
    expect(params.getAll("a")).toEqual(["1", "3"]);
  });

  test("delete with value does nothing if value not found", () => {
    const params = new URLSearchParams("a=1&a=2");
    params.delete("a", "99");
    expect(params.getAll("a")).toEqual(["1", "2"]);
  });

  test("delete with value removes all matching pairs", () => {
    const params = new URLSearchParams("a=1&a=1&b=2");
    params.delete("a", "1");
    expect(params.getAll("a")).toEqual([]);
    expect(params.size).toBe(1);
  });

  test("delete last entry results in empty params", () => {
    const params = new URLSearchParams("a=1");
    params.delete("a");
    expect(params.size).toBe(0);
    expect(params.toString()).toBe("");
  });
});

describe("URLSearchParams.prototype.delete's argument conversion (Web IDL USVString)", () => {
  test("a Symbol name or value is a TypeError, and nothing is matched", () => {
    const p = new URLSearchParams("Symbol(k)=Symbol(v)");
    expect(() => p.delete(Symbol("k"))).toThrow(TypeError);
    expect(() => p.delete("Symbol(k)", Symbol("v"))).toThrow(TypeError);
    expect(() => p.delete(Object(Symbol("k")))).toThrow(TypeError);
    expect(p.toString()).toBe("Symbol%28k%29=Symbol%28v%29");
  });

  test("name converts before value, once each", () => {
    const log = [];
    const arg = (s) => ({ toString() { log.push(s); return s; } });
    new URLSearchParams("k=v").delete(arg("k"), arg("v"));
    expect(log).toEqual(["k", "v"]);
  });
});
