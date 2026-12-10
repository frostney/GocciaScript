/*---
description: AbortSignal throwIfAborted behavior
features: [AbortSignal]
---*/

describe("AbortSignal.prototype.throwIfAborted", () => {
  test("is an enumerable, writable, configurable method", () => {
    const desc = Object.getOwnPropertyDescriptor(AbortSignal.prototype, "throwIfAborted");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("throwIfAborted");
    expect(desc.value.length).toBe(0);
  });

  test("is not an own property of an instance", () => {
    expect(Object.hasOwn(AbortSignal.abort(), "throwIfAborted")).toBe(false);
  });

  test("does nothing for a live signal", () => {
    const signal = new AbortController().signal;
    expect(signal.throwIfAborted()).toBe(undefined);
  });

  test("throws the exact abort reason", () => {
    const reason = { kind: "stop" };
    const signal = AbortSignal.abort(reason);
    let thrown;
    try {
      signal.throwIfAborted();
    } catch (error) {
      thrown = error;
    }
    expect(thrown).toBe(reason);
  });

  test("rejects incompatible receivers", () => {
    expect(() => AbortSignal.prototype.throwIfAborted.call({})).toThrow(
      TypeError
    );
  });
});
