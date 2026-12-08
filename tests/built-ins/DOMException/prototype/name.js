/*---
description: DOMException.prototype.name getter behavior
features: [DOMException]
---*/

describe("DOMException.prototype.name", () => {
  test("is an enumerable configurable getter on DOMException.prototype", () => {
    const desc = Object.getOwnPropertyDescriptor(DOMException.prototype, "name");
    expect(desc).toBeDefined();
    expect(typeof desc.get).toBe("function");
    expect(desc.set).toBeUndefined();
    expect(desc.enumerable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.get.name).toBe("get name");
    expect(desc.get.length).toBe(0);
  });

  test("returns the constructed name after own name is reassigned", () => {
    const e = new DOMException("original", "AbortError");
    e.name = "ChangedName";
    const nameGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "name").get;
    expect(nameGetter.call(e)).toBe("AbortError");
  });

  test("returns the constructed name after own name is deleted", () => {
    const e = new DOMException("original", "AbortError");
    delete e.name;
    expect(e.name).toBe("AbortError");
  });

  test("throws TypeError for a receiver that is not an object", () => {
    const nameGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "name").get;
    for (const receiver of [null, undefined, 42, "str"]) {
      expect(() => nameGetter.call(receiver)).toThrow(TypeError);
    }
  });

  test("throws TypeError for an object that is not a DOMException", () => {
    const nameGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "name").get;
    for (const receiver of [{}, new Error("x"), DOMException.prototype, Object.create(DOMException.prototype)]) {
      expect(() => nameGetter.call(receiver)).toThrow(TypeError);
    }
  });
});
