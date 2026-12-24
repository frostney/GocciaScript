/*---
description: >
  A block's function copies its value to the global object with SetMutableBinding and resolves no name (ES2026
  §B.3.2.2 and §B.3.2.3), so a Proxy on the global object's prototype chain is asked for the name once. A
  ShadowRealm's evaluate makes the global property deletable, which leaves the copy to the Proxy.
features: [compat-non-strict-mode, compat-function, Proxy, ShadowRealm]
---*/

test("a block's function asks a Proxy on the global object's prototype chain for its name once", () => {
  const calls = new ShadowRealm().evaluate(`
    delete globalThis.copied;
    const calls = [];
    const saved = Object.getPrototypeOf(globalThis);
    Object.setPrototypeOf(globalThis, new Proxy({}, {
      has(_target, key) {
        if (key !== "copied") return false;
        calls.push("has");
        return true;
      },
      set(_target, key, value) {
        if (key === "copied") calls.push("set " + typeof value);
        return true;
      },
    }));
    { function copied() {} }
    Object.setPrototypeOf(globalThis, saved);
    calls.join(", ");
  `);
  expect(calls).toBe("has, set function");
});

test("a block's function copies the function when the Proxy's has trap assigns to the block's binding", () => {
  const stored = new ShadowRealm().evaluate(`
    delete globalThis.copied;
    let assign = () => {};
    let stored = "nothing";
    const saved = Object.getPrototypeOf(globalThis);
    Object.setPrototypeOf(globalThis, new Proxy({}, {
      has(_target, key) {
        if (key !== "copied") return false;
        assign();
        return true;
      },
      set(_target, key, value) {
        if (key === "copied") stored = typeof value;
        return true;
      },
    }));
    {
      assign = () => { copied = 5; };
      function copied() {}
    }
    Object.setPrototypeOf(globalThis, saved);
    stored;
  `);
  expect(stored).toBe("function");
});
