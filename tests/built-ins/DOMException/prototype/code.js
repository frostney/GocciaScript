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

  test("is not an own property of an instance", () => {
    const e = new DOMException("original", "AbortError");
    expect(Object.getOwnPropertyDescriptor(e, "code")).toBeUndefined();
    expect(Object.hasOwn(e, "code")).toBe(false);
    expect(e.code).toBe(20);
  });

  test("throws TypeError on assignment, as the getter has no setter", () => {
    const e = new DOMException("original", "AbortError");
    expect(() => { e.code = 999; }).toThrow(TypeError);
    expect(Object.hasOwn(e, "code")).toBe(false);
    expect(e.code).toBe(20);
  });

  test("returns the legacy code when an own code property shadows it", () => {
    const e = new DOMException("original", "AbortError");
    Object.defineProperty(e, "code", { value: 999, writable: true, enumerable: true, configurable: true });
    expect(e.code).toBe(999);
    const codeGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "code").get;
    expect(codeGetter.call(e)).toBe(20);
  });

  test("returns the legacy code after delete e.code, which removes nothing", () => {
    const e = new DOMException("original", "AbortError");
    delete e.code;
    expect(e.code).toBe(20);
  });

  test("returns legacy code 10 for InUseAttributeError", () => {
    const e = new DOMException("in use", "InUseAttributeError");
    expect(e.code).toBe(10);
  });

  test("returns 0 for Object.prototype property names", () => {
    const e = new DOMException("m", "toString");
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
