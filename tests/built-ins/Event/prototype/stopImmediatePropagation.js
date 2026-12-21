/*---
description: Event.prototype.stopImmediatePropagation as a member of the interface prototype object
features: [Event]
---*/

describe("Event.prototype.stopImmediatePropagation", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(Event.prototype, "stopImmediatePropagation");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("stopImmediatePropagation");
    expect(desc.value.length).toBe(0);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(new Event("ping"), "stopImmediatePropagation")).toBe(false);
  });
});
