/*---
description: a mock records the receiver of every call as its context and instance, and a call with new what its implementation constructed, also for a class implementation, as @vitest/spy 4.1.10 records them (#1278)
features: [Goccia]
---*/

describe("mock instances and contexts", () => {
  test("a plain call records its receiver", () => {
    const f = mock();
    const o = { m: f };
    o.m();
    expect(f.mock.instances.length).toBe(1);
    expect(f.mock.instances[0]).toBe(o);
    expect(f.mock.contexts[0]).toBe(o);
  });

  test("new records what the implementation constructed", () => {
    class K { constructor(x) { this.x = x; } }
    const C = mock(K);
    const a = new C(1);
    expect(a.x).toBe(1);
    expect(C.mock.instances.length).toBe(1);
    expect(C.mock.instances[0]).toBe(a);
    expect(C.mock.contexts[0]).toBe(a);
    expect(C.mock.calls).toEqual([[1]]);
  });

  test("new without an implementation constructs an instance of the mock", () => {
    const V = mock();
    const b = new V();
    expect(Object.getPrototypeOf(b)).toBe(V.prototype);
    expect(V.mock.instances[0]).toBe(b);
  });

  test("an object the implementation returns is the instance", () => {
    class Returns { constructor() { return { r: 1 }; } }
    const R = mock(Returns);
    const c = new R();
    expect(c.r).toBe(1);
    expect(R.mock.instances[0]).toBe(c);
  });

  test("a construction that throws records undefined", () => {
    class Throws { constructor() { throw new Error("x"); } }
    const T = mock(Throws);
    expect(() => new T()).toThrow(new Error("x"));
    expect(T.mock.instances.length).toBe(1);
    expect(T.mock.instances[0]).toBe(undefined);
    expect(T.mock.contexts[0]).toBe(undefined);
  });
});
