/*---
description: >
  The runtime has no global eval, and no setting installs one.
features: [global-properties, eval]
---*/

describe("eval is absent by default", () => {
  test("typeof eval is 'undefined'", () => {
    expect(typeof eval).toBe("undefined");
  });

  test("globalThis has no eval property", () => {
    expect("eval" in globalThis).toBe(false);
    expect(Object.getOwnPropertyDescriptor(globalThis, "eval")).toBeUndefined();
  });
});
