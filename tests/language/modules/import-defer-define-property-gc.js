/*---
description: Defining a deferred module namespace export with its own value survives a collection during module evaluation
features: [import-defer, Goccia.gc]
---*/

import defer * as reflectNs from "./helpers/deferred-gc-reflect-target.js";
import defer * as objectNs from "./helpers/deferred-gc-object-target.js";

describe("import defer namespace defineProperty across collection", () => {
  test("Reflect.defineProperty accepts the exported value when evaluation collects", () => {
    Goccia.gc();
    const obj = { tag: "reflect" };
    globalThis.__deferredReflectTarget = obj;
    try {
      expect(Reflect.defineProperty(reflectNs, "value", { value: obj })).toBe(true);
      expect(reflectNs.value).toBe(obj);
    } finally {
      delete globalThis.__deferredReflectTarget;
    }
  });

  test("Object.defineProperty accepts the exported value when evaluation collects", () => {
    Goccia.gc();
    const obj = { tag: "object" };
    globalThis.__deferredObjectTarget = obj;
    try {
      expect(Object.defineProperty(objectNs, "value", { value: obj })).toBe(objectNs);
      expect(objectNs.value).toBe(obj);
    } finally {
      delete globalThis.__deferredObjectTarget;
    }
  });
});
