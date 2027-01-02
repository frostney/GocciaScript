/*---
description: spyOn defines the spy in the property's place, and mockRestore takes it away again
features: [Goccia]
---*/

import { spyOn as imported } from "goccia:test";

const original = () => "original";
const attributes = (object) => {
  const { enumerable, configurable, writable, set } = Object.getOwnPropertyDescriptor(object, "read");
  return { enumerable, configurable, writable, set };
};

describe.each([
  ["the global", spyOn],
  ["goccia:test's", imported],
])("spyOn: %s", (_, spyOn) => {
  const sets = [];
  const pair = (attributes = {}) => {
    let read = original;
    return Object.defineProperty({}, "read", {
      get: () => read,
      set: (value) => { sets.push(value); read = value; },
      enumerable: true,
      configurable: true,
      ...attributes,
    });
  };
  const getter = { get read() { return original; } };
  const proxy = () => new Proxy({ read: original }, {
    getPrototypeOf() { throw new Error("the prototype is not asked for"); },
  });
  class Reader {
    read() { return "original"; }
  }

  test.each([
    ["a method", () => ({ read: original })],
    ["a method that is not enumerable", () => Object.defineProperty({}, "read", { value: original, writable: true, configurable: true })],
    ["a read-only method", () => Object.defineProperty({}, "read", { value: original, configurable: true })],
    ["a writable method that is not configurable", () => Object.defineProperty({}, "read", { value: original, writable: true })],
    ["a class's method", () => new Reader()],
    ["a frozen object's method", () => Object.create(Object.freeze({ read: original }))],
    ["a getter and setter", pair],
    ["a getter and setter that are not enumerable", () => pair({ enumerable: false })],
    ["an inherited getter and setter", () => Object.create(pair())],
    ["an inherited getter and setter that are not configurable", () => Object.create(pair({ configurable: false }))],
    ["a getter", () => ({ get read() { return original; } })],
    ["an inherited getter", () => Object.create(getter)],
    ["a getter from further up", () => Object.create(Object.create(getter))],
    ["a proxy's method", proxy],
    ["a method inherited from a proxy", () => Object.create(proxy())],
  ])("%s", (_, make) => {
    const target = make();
    const own = Object.getOwnPropertyDescriptor(target, "read");
    const keys = Object.keys(target);
    const before = target.read;
    sets.length = 0;

    const spy = spyOn(target, "read");

    expect(target.read).toBe(spy);
    expect(target.read("a")).toBe("original");
    expect(spy.mock.calls).toEqual([["a"]]);
    if (own !== undefined) {
      const { enumerable, configurable, writable, set } = own;
      expect(attributes(target)).toEqual({ enumerable, configurable, writable, set });
    }
    spy.mockReturnValue("mocked");
    expect(target.read()).toBe("mocked");

    spy.mockRestore();

    expect(target.read).toBe(before);
    expect(Object.getOwnPropertyDescriptor(target, "read")).toEqual(own);
    expect(Object.keys(target)).toEqual(keys);
    expect(sets).toEqual([]);
  });

  test("an inherited method keeps its attributes on the object, where it can be removed again", () => {
    const reader = new Reader();
    spyOn(reader, "read");
    expect(Object.keys(reader)).toEqual([]);
    expect(attributes(reader)).toEqual({ enumerable: false, configurable: true, writable: true, set: undefined });

    const base = pair({ configurable: false });
    const derived = Object.create(base);
    spyOn(derived, "read");
    expect(attributes(derived)).toEqual({ ...attributes(base), configurable: true });
    expect(base.read).toBe(original);
  });

  test("the getter is called on the object", () => {
    const target = { inner: original, get read() { return this.inner; } };
    const spy = spyOn(target, "read");
    expect(target.read()).toBe("original");
    spy.mockRestore();
    expect(target.read).toBe(original);
  });

  test.each([
    ["a getter and setter that are not configurable", () => pair({ configurable: false })],
    ["a frozen object's own method", () => Object.freeze({ read: original })],
  ])("%s cannot be spied on", (_, make) => {
    const target = make();
    expect(() => spyOn(target, "read")).toThrow(TypeError);
    expect(target.read).toBe(original);
  });
});
