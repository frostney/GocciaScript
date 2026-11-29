/*---
description: Headers constructor
features: [fetch]
---*/

describe("Headers constructor", () => {
  test("creates empty Headers with no arguments", () => {
    const h = new Headers();
    expect(h).toBeInstanceOf(Headers);
    expect(h.has("x")).toBe(false);
  });

  test("creates Headers from a plain object", () => {
    const h = new Headers({ "Content-Type": "text/html", Accept: "application/json" });
    expect(h.get("content-type")).toBe("text/html");
    expect(h.get("accept")).toBe("application/json");
  });

  test("creates Headers from another Headers instance", () => {
    const original = new Headers({ "X-Custom": "value" });
    const copy = new Headers(original);
    expect(copy.get("x-custom")).toBe("value");
  });

  test("creates Headers from a sequence of name/value pairs", () => {
    const h = new Headers([["X-One", "1"], ["x-one", "2"], ["X-Two", " 3 "]]);
    expect(h.get("x-one")).toBe("1, 2");
    expect(h.get("x-two")).toBe("3");
  });

  test("reads a record's own enumerable keys only", () => {
    const init = { "X-Shown": "yes" };
    Object.defineProperty(init, "X-Hidden", { value: "no", enumerable: false });
    const h = new Headers(init);
    expect(h.get("x-shown")).toBe("yes");
    expect(h.has("x-hidden")).toBe(false);
  });

  test("throws TypeError for null", () => {
    expect(() => new Headers(null)).toThrow(TypeError);
  });

  test("throws TypeError for a pair that is not two items", () => {
    expect(() => new Headers([["X-One"]])).toThrow(TypeError);
  });

  test("throws TypeError for a value that is not a ByteString", () => {
    expect(() => new Headers({ "X-One": "\u0100" })).toThrow(TypeError);
  });

  test("throws TypeError for an enumerable Symbol key", () => {
    expect(() => new Headers({ [Symbol("k")]: "v" })).toThrow(TypeError);
  });

  test("toString tag is Headers", () => {
    const h = new Headers();
    expect(Object.prototype.toString.call(h)).toBe("[object Headers]");
  });
});
