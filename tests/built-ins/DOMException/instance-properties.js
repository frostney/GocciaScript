/*---
description: A DOMException instance has no own name, message or code; Web IDL makes them getters on DOMException.prototype
features: [DOMException]
---*/

describe("DOMException instance properties", () => {
  test("Object.getOwnPropertyNames lists only stack", () => {
    expect(Object.getOwnPropertyNames(new DOMException("m", "AbortError"))).toEqual(["stack"]);
  });

  test("Object.keys is empty", () => {
    expect(Object.keys(new DOMException("m", "AbortError"))).toEqual([]);
  });

  test("Object.entries is empty", () => {
    expect(Object.entries(new DOMException("m", "AbortError"))).toEqual([]);
  });

  test("JSON.stringify gives an empty object", () => {
    expect(JSON.stringify(new DOMException("m", "AbortError"))).toBe("{}");
  });

  test("object spread copies no name, message or code", () => {
    expect({ ...new DOMException("m", "AbortError") }).toEqual({});
  });

  test("a subclass instance has no own name, message or code", () => {
    class SubException extends DOMException {}
    const e = new SubException("m", "NotFoundError");
    expect(Object.keys(e)).toEqual([]);
    expect(e instanceof SubException).toBe(true);
    expect([e.name, e.message, e.code]).toEqual(["NotFoundError", "m", 8]);
  });

  test("Error.prototype.toString reads name and message through the getters", () => {
    expect(Error.prototype.toString.call(new DOMException("m", "AbortError"))).toBe("AbortError: m");
  });

  test("a structuredClone copy has no own name, message or code", () => {
    const clone = structuredClone(new DOMException("m", "DataCloneError"));
    expect(Object.keys(clone)).toEqual([]);
    expect([clone.name, clone.message, clone.code]).toEqual(["DataCloneError", "m", 25]);
  });
});
