/*---
description: DOMException.prototype.message getter behavior
features: [DOMException]
---*/

describe("DOMException.prototype.message", () => {
  test("is an enumerable configurable getter on DOMException.prototype", () => {
    const desc = Object.getOwnPropertyDescriptor(DOMException.prototype, "message");
    expect(desc).toBeDefined();
    expect(typeof desc.get).toBe("function");
    expect(desc.set).toBeUndefined();
    expect(desc.enumerable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.get.name).toBe("get message");
    expect(desc.get.length).toBe(0);
  });

  test("returns the constructed message even after own message is reassigned", () => {
    const e = new DOMException("original", "AbortError");
    e.name = "ChangedName";
    e.message = "changed message";
    e.code = 999;
    const nameGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "name").get;
    const messageGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "message").get;
    const codeGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "code").get;
    expect(nameGetter.call(e)).toBe("AbortError");
    expect(messageGetter.call(e)).toBe("original");
    expect(codeGetter.call(e)).toBe(20);
    delete e.message;
    expect(e.message).toBe("original");
  });

  test("throws TypeError for non-DOMException receivers", () => {
    const messageGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "message").get;
    for (const receiver of [null, undefined, 42, "str", {}, new Error("x"), DOMException.prototype, Object.create(DOMException.prototype)]) {
      expect(() => messageGetter.call(receiver)).toThrow(TypeError);
    }
  });
});
