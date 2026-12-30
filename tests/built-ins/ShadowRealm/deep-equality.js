/*---
description: deep equality compares a function wrapped from a ShadowRealm by identity, as Vitest compares any function
features: [ShadowRealm]
---*/

// No object crosses a ShadowRealm's boundary: a callable comes back wrapped and anything else must be a primitive,
// so a wrapped function is the only object deep equality can meet from one

describe("deep equality with values from a ShadowRealm", () => {
  test("a wrapped function equals only itself", () => {
    const realm = new ShadowRealm();
    const f = realm.evaluate("() => 1");
    expect(f).toEqual(f);
    expect([f]).toStrictEqual([f]);
    expect(f).not.toEqual(realm.evaluate("() => 1"));
  });

  test("a primitive from the realm compares as any primitive", () => {
    const realm = new ShadowRealm();
    expect(realm.evaluate("[1, 2].join()")).toEqual("1,2");
    expect(() => realm.evaluate("[]")).toThrow(TypeError);
  });
});
