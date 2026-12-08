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

  test("returns the constructed message after own message is reassigned", () => {
    const e = new DOMException("original", "AbortError");
    e.message = "changed message";
    const messageGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "message").get;
    expect(messageGetter.call(e)).toBe("original");
  });

  test("returns the constructed message after own message is deleted", () => {
    const e = new DOMException("original", "AbortError");
    delete e.message;
    expect(e.message).toBe("original");
  });

  test("throws TypeError for a receiver that is not an object", () => {
    const messageGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "message").get;
    for (const receiver of [null, undefined, 42, "str"]) {
      expect(() => messageGetter.call(receiver)).toThrow(TypeError);
    }
  });

  test("throws TypeError for an object that is not a DOMException", () => {
    const messageGetter = Object.getOwnPropertyDescriptor(DOMException.prototype, "message").get;
    for (const receiver of [{}, new Error("x"), DOMException.prototype, Object.create(DOMException.prototype)]) {
      expect(() => messageGetter.call(receiver)).toThrow(TypeError);
    }
  });
});
