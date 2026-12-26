/*---
description: URLSearchParams.prototype.append
features: [URLSearchParams]
---*/

describe("URLSearchParams.prototype.append", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(URLSearchParams.prototype, "append");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("append");
    expect(desc.value.length).toBe(2);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new URLSearchParams("a=1"), "append")).toBe(false);
  });

  test("appends a new key-value pair", () => {
    const params = new URLSearchParams();
    params.append("a", "1");
    expect(params.get("a")).toBe("1");
  });

  test("appending to existing key adds another entry", () => {
    const params = new URLSearchParams("a=1");
    params.append("a", "2");
    expect(params.getAll("a")).toEqual(["1", "2"]);
  });

  test("size increases with each append", () => {
    const params = new URLSearchParams();
    params.append("a", "1");
    params.append("b", "2");
    expect(params.size).toBe(2);
  });

  test("appending duplicate key does not remove first", () => {
    const params = new URLSearchParams("a=1");
    params.append("a", "2");
    expect(params.size).toBe(2);
    expect(params.get("a")).toBe("1");
  });

  test("appended value is accessible via getAll", () => {
    const params = new URLSearchParams();
    params.append("color", "red");
    params.append("color", "blue");
    params.append("color", "green");
    expect(params.getAll("color")).toEqual(["red", "blue", "green"]);
  });

  test("append encodes special characters", () => {
    const params = new URLSearchParams();
    params.append("q", "hello world");
    expect(params.get("q")).toBe("hello world");
    expect(params.toString()).toContain("q=hello+world");
  });

  test("append with empty string value", () => {
    const params = new URLSearchParams();
    params.append("key", "");
    expect(params.get("key")).toBe("");
  });

  test("appending a non-ASCII value updates a URL's query as UTF-8", () => {
    const url = new URL("http://h/");
    url.searchParams.append("k", "éĀ");
    expect(url.search).toBe("?k=%C3%A9%C4%80");
  });
});

describe("URLSearchParams.prototype.append's argument conversion (Web IDL USVString)", () => {
  test("a Symbol name or value is a TypeError, and nothing changes", () => {
    const p = new URLSearchParams("a=1");
    expect(() => p.append(Symbol("k"), "v")).toThrow(TypeError);
    expect(() => p.append("k", Symbol("v"))).toThrow(TypeError);
    expect(() => p.append(Object(Symbol("k")), "v")).toThrow(TypeError);
    expect(p.toString()).toBe("a=1");
  });

  test("name converts before value, once each", () => {
    const log = [];
    const arg = (s) => ({ toString() { log.push(s); return s; } });
    const p = new URLSearchParams();
    p.append(arg("k"), arg("v"));
    expect(log).toEqual(["k", "v"]);
    expect(p.toString()).toBe("k=v");
  });

  test("an error from name's conversion wins, and value is not converted", () => {
    const log = [];
    const p = new URLSearchParams();
    expect(() => p.append({ toString() { throw new RangeError("name"); } }, { toString() { log.push("value"); return "v"; } })).toThrow(RangeError);
    expect(log).toEqual([]);
  });

  test("both arguments convert before the pair is added, so a conversion that changes the list keeps it", () => {
    const p = new URLSearchParams("a=1");
    p.append({ toString() { p.delete("a"); return "k"; } }, "v");
    expect(p.toString()).toBe("k=v");
  });
});
