/*---
description: Event.prototype.composedPath as a member of the interface prototype object
features: [Event]
---*/

describe("Event.prototype.composedPath", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(Event.prototype, "composedPath");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("composedPath");
    expect(desc.value.length).toBe(0);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new Event("ping"), "composedPath")).toBe(false);
  });
});
