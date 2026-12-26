/*---
description: URLSearchParams.prototype.has
features: [URLSearchParams]
---*/

describe("URLSearchParams.prototype.has", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(URLSearchParams.prototype, "has");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("has");
    expect(desc.value.length).toBe(1);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new URLSearchParams("a=1"), "has")).toBe(false);
  });

  test("returns true for an existing key", () => {
    const params = new URLSearchParams("a=1");
    expect(params.has("a")).toBe(true);
  });

  test("returns false for a nonexistent key", () => {
    const params = new URLSearchParams("a=1");
    expect(params.has("b")).toBe(false);
  });

  test("returns false for empty params", () => {
    const params = new URLSearchParams();
    expect(params.has("a")).toBe(false);
  });

  test("is case-sensitive", () => {
    const params = new URLSearchParams("Key=value");
    expect(params.has("Key")).toBe(true);
    expect(params.has("key")).toBe(false);
  });

  test("has with value returns true when name and value match", () => {
    const params = new URLSearchParams("a=1&a=2");
    expect(params.has("a", "1")).toBe(true);
    expect(params.has("a", "2")).toBe(true);
  });

  test("has with value returns false when value does not match", () => {
    const params = new URLSearchParams("a=1");
    expect(params.has("a", "99")).toBe(false);
  });

  test("has with value returns false for nonexistent key", () => {
    const params = new URLSearchParams("a=1");
    expect(params.has("b", "1")).toBe(false);
  });

  test("returns true when key has empty string value and checked with empty string", () => {
    const params = new URLSearchParams("a=");
    expect(params.has("a", "")).toBe(true);
  });

  test("returns true after appending key", () => {
    const params = new URLSearchParams();
    params.append("x", "y");
    expect(params.has("x")).toBe(true);
  });

  test("returns false after deleting key", () => {
    const params = new URLSearchParams("a=1");
    params.delete("a");
    expect(params.has("a")).toBe(false);
  });

  test("a name with a lone surrogate matches the name the constructor parsed", () => {
    const params = new URLSearchParams("\ud800=x");
    expect(params.has("\ud800")).toBe(true);
    expect(params.has("\ud800", "x")).toBe(true);
  });
});

describe("URLSearchParams.prototype.has's argument conversion (Web IDL USVString)", () => {
  test("a Symbol name or value is a TypeError, and nothing is matched", () => {
    const p = new URLSearchParams("Symbol(k)=Symbol(v)");
    expect(() => p.has(Symbol("k"))).toThrow(TypeError);
    expect(() => p.has("Symbol(k)", Symbol("v"))).toThrow(TypeError);
    expect(() => p.has(Object(Symbol("k")))).toThrow(TypeError);
    expect(p.toString()).toBe("Symbol%28k%29=Symbol%28v%29");
  });

  test("name converts before value, once each", () => {
    const log = [];
    const arg = (s) => ({ toString() { log.push(s); return s; } });
    new URLSearchParams("k=v").has(arg("k"), arg("v"));
    expect(log).toEqual(["k", "v"]);
  });
});
