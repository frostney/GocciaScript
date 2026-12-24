/*---
description: A ShadowRealm runs a module with top-level await, and its Promise.any rejects with the realm's own AggregateError
features: [ShadowRealm, top-level-await, Promise.any, AggregateError]
---*/

// Each realm has its own intrinsics (ES2026 9.3.2 CreateIntrinsics), those the
// engine keeps for itself included.
describe("ShadowRealm.prototype.importValue of a module with top-level await", () => {
  test("the module's top-level await completes", async () => {
    const realm = new ShadowRealm();
    expect(await realm.importValue("../helpers/import-value-async-intrinsics.js", "awaited")).toBe("awaited");
  });

  test("Promise.any rejects with the ShadowRealm's AggregateError", async () => {
    const realm = new ShadowRealm();
    expect(
      await realm.importValue("../helpers/import-value-async-intrinsics.js", "rejectsWithOwnAggregateError"),
    ).toBe(true);
  });
});
