/*---
description: >
  A module a ShadowRealm loads has one deferred namespace object of the realm's own (#3013), whichever way the
  realm's code reaches it, and the caller's realm keeps another
features: [ShadowRealm, import-defer, dynamic-import, top-level-await]
---*/

import defer * as callers from "../helpers/one-deferred-namespace-self.js";

describe("ShadowRealm.prototype.importValue and deferred namespaces", () => {
  test("the realm's module has one deferred namespace, as the caller's does", async () => {
    const realm = new ShadowRealm();
    expect(await realm.importValue("../helpers/one-deferred-namespace-check.js", "ok")).toBe(true);
    expect(callers.c).toBe(callers);
    expect(await import.defer("../helpers/one-deferred-namespace-self.js")).toBe(callers);
  });
});
