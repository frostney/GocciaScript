/*---
description: Event's attributes are enumerable accessors on the prototype, as Web IDL defines them
features: [Event]
---*/

// Web IDL's "define the regular attributes" gives each attribute of an interface an accessor property on the interface
// prototype object: a getter, a setter only when the attribute is not read only, [[Enumerable]] true and
// [[Configurable]] true.
const attributes = [
  ["type", false],
  ["target", false],
  ["srcElement", false],
  ["currentTarget", false],
  ["eventPhase", false],
  ["bubbles", false],
  ["cancelable", false],
  ["composed", false],
  ["defaultPrevented", false],
  ["returnValue", true],
  ["cancelBubble", true],
  ["timeStamp", false],
];

describe("Event's attributes, as Web IDL defines them", () => {
  for (const [name, writable] of attributes) {
    test(`${name} is an enumerable, configurable accessor with a getter${writable ? " and a setter" : " only"}`, () => {
      const descriptor = Object.getOwnPropertyDescriptor(Event.prototype, name);
      expect(typeof descriptor.get).toBe("function");
      expect(descriptor.get.name).toBe(`get ${name}`);
      expect(descriptor.get.length).toBe(0);
      if (writable) {
        expect(typeof descriptor.set).toBe("function");
        expect(descriptor.set.name).toBe(`set ${name}`);
        expect(descriptor.set.length).toBe(1);
      } else {
        expect(descriptor.set).toBe(undefined);
      }
      expect(descriptor.enumerable).toBe(true);
      expect(descriptor.configurable).toBe(true);
    });

    test(`${name} is not an own property of an instance`, () => {
      expect(Object.hasOwn(new Event("ping"), name)).toBe(false);
    });
  }

  test("Object.keys of the prototype lists each attribute", () => {
    const keys = Object.keys(Event.prototype);
    for (const [name] of attributes) expect(keys.includes(name)).toBe(true);
  });
});
