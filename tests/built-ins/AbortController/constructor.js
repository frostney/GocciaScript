/*---
description: AbortController constructor behavior
features: [AbortController, AbortSignal]
---*/

describe("AbortController constructor", () => {
  test("is exposed with AbortSignal", () => {
    expect(typeof AbortController).toBe("function");
    expect(typeof AbortSignal).toBe("function");
    expect(Goccia.runtimeGlobals.includes("AbortController")).toBe(true);
    expect(Goccia.runtimeGlobals.includes("AbortSignal")).toBe(true);
  });

  test("creates an AbortController instance", () => {
    const controller = new AbortController();
    expect(controller instanceof AbortController).toBe(true);
    expect(Object.prototype.toString.call(controller)).toBe(
      "[object AbortController]"
    );
  });

  test("requires construction with new", () => {
    expect(() => AbortController()).toThrow(TypeError);
  });

  test("AbortSignal cannot be constructed directly", () => {
    expect(() => new AbortSignal()).toThrow(TypeError);
  });
});

describe("AbortController's operations, as Web IDL defines them", () => {
  test.each([
    ["abort", 0],
  ])("AbortController.prototype.%s is an enumerable, writable, configurable method", (key, length) => {
    const desc = Object.getOwnPropertyDescriptor(AbortController.prototype, key);
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe(key);
    expect(desc.value.length).toBe(length);
  });

  test.each([
    ["abort"],
  ])("an instance has no own %s", (key) => {
    expect(Object.hasOwn(new AbortController(), key)).toBe(false);
  });

  test("constructor and its symbol-keyed members stay not enumerable", () => {
    expect(AbortController.prototype.propertyIsEnumerable("constructor")).toBe(false);
    expect(AbortController.prototype.propertyIsEnumerable(Symbol.toStringTag)).toBe(false);
  });

  // The `signal` accessor stays not enumerable (ADR 0104), so the operation
  // is the only key.
  test("Object.keys lists the prototype's members in the order they are defined", () => {
    expect(Object.keys(AbortController.prototype)).toEqual(["abort"]);
  });
});
