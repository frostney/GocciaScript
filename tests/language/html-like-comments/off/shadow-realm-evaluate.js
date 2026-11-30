/*---
description: >
  Without compat-annex-b ShadowRealm.prototype.evaluate code reads no
  HTML-like comments (ADR 0222): <!-- is the operators <, ! and --.
features: [ShadowRealm, unsafe-shadowrealm]
---*/

describe("HTML-like comments in ShadowRealm evaluate code without compat-annex-b", () => {
  test("<!-- is <, ! and --", () => {
    const realm = new ShadowRealm();
    expect(realm.evaluate("globalThis.x = 1; 2 <!--x\n")).toBe(false);
    expect(realm.evaluate("globalThis.x")).toBe(0);
  });
});
