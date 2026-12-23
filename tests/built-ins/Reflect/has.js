/*---
description: Reflect.has
features: [Reflect]
---*/

describe("Reflect.has", () => {
  test("returns true for own property", () => {
    const obj = { x: 1 };
    expect(Reflect.has(obj, "x")).toBe(true);
  });

  test("returns false for missing property", () => {
    const obj = { x: 1 };
    expect(Reflect.has(obj, "y")).toBe(false);
  });

  test("checks prototype chain", () => {
    const proto = { inherited: true };
    const obj = Object.create(proto);
    expect(Reflect.has(obj, "inherited")).toBe(true);
  });

  test("works with arrays and length", () => {
    const arr = [1, 2, 3];
    expect(Reflect.has(arr, "length")).toBe(true);
  });

  test("works with symbol keys", () => {
    const sym = Symbol("myKey");
    const obj = { [sym]: "value" };
    expect(Reflect.has(obj, sym)).toBe(true);
    expect(Reflect.has(obj, Symbol("other"))).toBe(false);
  });

  test("throws TypeError if target is not an object", () => {
    expect(() => Reflect.has(42, "x")).toThrow(TypeError);
    expect(() => Reflect.has("str", "x")).toThrow(TypeError);
    expect(() => Reflect.has(null, "x")).toThrow(TypeError);
  });

  test("finds a symbol key on the prototype chain", () => {
    const key = Symbol("key");
    expect(Reflect.has([], Symbol.iterator)).toBe(true);
    expect(Reflect.has(Object.create({ [key]: 1 }), key)).toBe(true);
    expect(Reflect.has(Object.create(null), key)).toBe(false);
  });

  test("sees prototype on unread generator methods and classes, and stays false on callables without one", () => {
    const genMethod = ({ *m() {} }).m;
    Object.setPrototypeOf(genMethod, null);
    expect(Reflect.has(genMethod, "prototype")).toBe(true);
    expect(Reflect.has(Object.create(genMethod), "prototype")).toBe(true);
    expect(Reflect.has(new Proxy(genMethod, {}), "prototype")).toBe(true);
    expect(typeof genMethod.prototype).toBe("object");

    const asyncGenMethod = ({ async *m() {} }).m;
    Object.setPrototypeOf(asyncGenMethod, null);
    expect(Reflect.has(asyncGenMethod, "prototype")).toBe(true);
    expect(Reflect.has(Object.create(asyncGenMethod), "prototype")).toBe(true);

    class Example {}
    expect(Reflect.has(Example, "prototype")).toBe(true);
    expect(Reflect.has(Object.create(Example), "prototype")).toBe(true);

    expect(Reflect.has(() => {}, "prototype")).toBe(false);
    expect(Reflect.has(({ m() {} }).m, "prototype")).toBe(false);
    expect(Reflect.has(({ async m() {} }).m, "prototype")).toBe(false);
    expect(Reflect.has(Example.bind(null), "prototype")).toBe(false);
  });

  test("sees length and index properties of String objects", () => {
    const str = new String("hi");
    expect(Reflect.has(str, "length")).toBe(true);
    expect(Reflect.has(str, "0")).toBe(true);
    expect(Reflect.has(str, "1")).toBe(true);
    expect(Reflect.has(str, "2")).toBe(false);
  });
});
