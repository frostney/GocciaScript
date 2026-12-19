/*---
description: PromiseRejectionEvent's attributes are enumerable accessors on the prototype, as Web IDL defines them
features: [PromiseRejectionEvent]
---*/

// Web IDL's "define the regular attributes" gives each attribute of an interface an accessor property on the interface
// prototype object: a getter, no setter for a read only attribute, [[Enumerable]] true and [[Configurable]] true. The
// getter checks that its this value is a PromiseRejectionEvent.
const attributes = ["promise", "reason"];
const make = () => new PromiseRejectionEvent("ping", { promise: Promise.resolve(), reason: "r" });

describe("PromiseRejectionEvent's attributes, as Web IDL defines them", () => {
  for (const name of attributes) {
    test(`${name} is an enumerable, configurable accessor with a getter only`, () => {
      const descriptor = Object.getOwnPropertyDescriptor(PromiseRejectionEvent.prototype, name);
      expect(typeof descriptor.get).toBe("function");
      expect(descriptor.get.name).toBe(`get ${name}`);
      expect(descriptor.get.length).toBe(0);
      expect(descriptor.set).toBe(undefined);
      expect(descriptor.enumerable).toBe(true);
      expect(descriptor.configurable).toBe(true);
    });

    test(`${name} is not an own property of an instance`, () => {
      expect(Object.hasOwn(make(), name)).toBe(false);
    });

    test(`${name}'s getter refuses an Event that is not a PromiseRejectionEvent`, () => {
      const { get } = Object.getOwnPropertyDescriptor(PromiseRejectionEvent.prototype, name);
      expect(() => get.call(new Event("ping"))).toThrow(TypeError);
      expect(() => get.call({})).toThrow(TypeError);
    });
  }

  test("Object.keys of the prototype lists each attribute", () => {
    const keys = Object.keys(PromiseRejectionEvent.prototype);
    for (const name of attributes) expect(keys.includes(name)).toBe(true);
  });
});
