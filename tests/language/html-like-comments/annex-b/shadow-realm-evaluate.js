/*---
description: >
  Under compat-annex-b ShadowRealm.prototype.evaluate code reads the
  HTML-like comments of ES2026 B.1.1: PerformShadowRealmEval parses it as a
  Script (ADR 0222).
features: [ShadowRealm, compat-annex-b, unsafe-shadowrealm]
---*/

describe("HTML-like comments in ShadowRealm evaluate code under compat-annex-b", () => {
  test("<!-- starts a single-line comment", () => {
    expect(new ShadowRealm().evaluate("globalThis.x = 1; 2 <!--x\n")).toBe(2);
  });

  test("--> at the start of a line starts a single-line comment", () => {
    expect(new ShadowRealm().evaluate("3\n--> a close comment\n")).toBe(3);
  });
});
