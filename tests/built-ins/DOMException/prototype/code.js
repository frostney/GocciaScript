/*---
description: DOMException.prototype.code getter behavior
features: [DOMException]
---*/

describe("DOMException.prototype.code", () => {
  test("is an enumerable configurable getter on DOMException.prototype", () => {
    const desc = Object.getOwnPropertyDescriptor(DOMException.prototype, "code");
    expect(desc).toBeDefined();
    expect(typeof desc.get).toBe("function");
    expect(desc.set).toBeUndefined();
    expect(desc.enumerable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.get.name).toBe("get code");
    expect(desc.get.length).toBe(0);
  });

  test("returns the legacy code after own code is reassigned", () => {
    const e = new DOMException("original", "AbortError");
    e.code = 999;
    const codeGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "code").get;
    expect(codeGetter.call(e)).toBe(20);
  });

  test("returns the legacy code after own code is deleted", () => {
    const e = new DOMException("original", "AbortError");
    delete e.code;
    expect(e.code).toBe(20);
  });

  test("returns legacy code 10 for InUseAttributeError after own code is deleted", () => {
    const e = new DOMException("in use", "InUseAttributeError");
    delete e.code;
    expect(e.code).toBe(10);
  });

  test("returns 0 for Object.prototype property names after own code is deleted", () => {
    const e = new DOMException("m", "toString");
    delete e.code;
    expect(e.code).toBe(0);
  });

  test("throws TypeError for a receiver that is not an object", () => {
    const codeGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "code").get;
    for (const receiver of [null, undefined, 42, "str"]) {
      expect(() => codeGetter.call(receiver)).toThrow(TypeError);
    }
  });

  test("throws TypeError for an object that is not a DOMException", () => {
    const codeGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "code").get;
    for (const receiver of [{}, new Error("x"), DOMException.prototype, Object.create(DOMException.prototype)]) {
      expect(() => codeGetter.call(receiver)).toThrow(TypeError);
    }
  });
});
