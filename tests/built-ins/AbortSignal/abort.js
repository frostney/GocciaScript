/*---
description: AbortSignal.abort behavior
features: [AbortSignal, DOMException]
---*/

describe("AbortSignal.abort", () => {
  test("is an enumerable, writable, configurable static method", () => {
    const desc = Object.getOwnPropertyDescriptor(AbortSignal, "abort");
    expect(typeof desc.value).toBe("function");
    expect(desc.enumerable).toBe(true);
    expect(desc.writable).toBe(true);
    expect(desc.configurable).toBe(true);
    expect(desc.value.name).toBe("abort");
    expect(desc.value.length).toBe(0);
  });

  test("returns an already-aborted signal with the supplied reason", () => {
    const reason = { kind: "stop" };
    const signal = AbortSignal.abort(reason);
    expect(signal instanceof AbortSignal).toBe(true);
    expect(signal.aborted).toBe(true);
    expect(signal.reason).toBe(reason);
  });

  test("uses an AbortError DOMException by default", () => {
    const signal = AbortSignal.abort();
    expect(signal.reason instanceof DOMException).toBe(true);
    expect(signal.reason.name).toBe("AbortError");
    expect(signal.reason.code).toBe(20);
  });

  test("creates a default reason with Error.isError true", () => {
    const signal = AbortSignal.abort();
    expect(Error.isError(signal.reason)).toBe(true);
  });

  test("starts default reason stack with AbortError", () => {
    const signal = AbortSignal.abort();
    expect(signal.reason.stack.split("\n")[0]).toBe("AbortError: This operation was aborted");
  });
});
