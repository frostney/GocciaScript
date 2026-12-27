/*---
description: >
  A module namespace read under a key no object holds (#3634): the ordinary namespace answers that the export is
  missing, and a deferred one still evaluates its module on the read, as it does for any string key.
features: [modules, namespace-imports, import-defer]
---*/

import * as ns from "./helpers/unknown-key-reads-plain.js";
import defer * as deferred from "./helpers/unknown-key-reads-deferred.js";

// each key is made at run time, so no object holds its text; "value" is made again from its letters
let made = 0;
const fresh = (tag) => ["unheld", tag, made++, "key"].join("-");
const same = (text) => text.split("").join("");

describe("a namespace read of a key no object holds", () => {
  test("the ordinary namespace answers missing, and finds an export through another string of its name", () => {
    // a new key for each operation, so none finds the atom an earlier one made
    expect(ns[fresh("namespace")]).toBe(undefined);
    expect(fresh("namespace") in ns).toBe(false);
    expect(Object.hasOwn(ns, fresh("namespace"))).toBe(false);
    expect(Reflect.getOwnPropertyDescriptor(ns, fresh("namespace"))).toBe(undefined);
    expect(Reflect.has(ns, fresh("namespace"))).toBe(false);
    expect(ns[same("value")]).toBe("plain");
  });

  test("a deferred namespace evaluates its module on the read", () => {
    expect(globalThis.unknownKeyReadsEvaluated).toBe(undefined);
    expect(deferred[fresh("deferred")]).toBe(undefined);
    expect(globalThis.unknownKeyReadsEvaluated).toBe(1);
    expect(deferred[same("value")]).toBe("deferred");
  });
});
