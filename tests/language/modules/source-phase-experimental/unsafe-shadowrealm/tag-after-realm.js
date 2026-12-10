/*---
description: A module source keeps its ModuleSource tag after the program makes a ShadowRealm
features: [source-phase-imports, ShadowRealm]
---*/

import source beforeRealm from "./helpers/before-realm.js";

// The tag getter reads the object's [[ModuleSourceClassName]] slot. Making a
// realm creates new intrinsics, but it must not change an object that already
// exists.

const tagOf = (value) => Object.prototype.toString.call(value);

const tagGetter = Object.getOwnPropertyDescriptor(
  Object.getPrototypeOf(Object.getPrototypeOf(beforeRealm)),
  Symbol.toStringTag,
).get;

describe("a module source after a ShadowRealm is made", () => {
  test("keeps its tag", () => {
    expect(tagOf(beforeRealm)).toBe("[object ModuleSource]");

    new ShadowRealm();

    expect(tagOf(beforeRealm)).toBe("[object ModuleSource]");
    expect(beforeRealm[Symbol.toStringTag]).toBe("ModuleSource");
    expect(tagGetter.call(beforeRealm)).toBe("ModuleSource");
  });

  test("keeps its tag after several realms", () => {
    new ShadowRealm();
    new ShadowRealm();
    const realm = new ShadowRealm();
    expect(realm.evaluate("1 + 1")).toBe(2);

    expect(tagOf(beforeRealm)).toBe("[object ModuleSource]");
  });

  test("is the same tagged object when its source is asked for again", async () => {
    new ShadowRealm();

    const again = await import.source("./helpers/before-realm.js");

    expect(again).toBe(beforeRealm);
    expect(tagOf(again)).toBe("[object ModuleSource]");
  });

  test("a source first asked for after a realm is tagged, and stays so", async () => {
    new ShadowRealm();

    const afterRealm = await import.source("./helpers/after-realm.js");
    expect(tagOf(afterRealm)).toBe("[object ModuleSource]");

    new ShadowRealm();

    expect(tagOf(afterRealm)).toBe("[object ModuleSource]");
    expect(tagOf(beforeRealm)).toBe("[object ModuleSource]");
  });

  test("a source asked for inside a realm is tagged there, and the outer one keeps its tag", async () => {
    const realm = new ShadowRealm();
    const askInside = realm.evaluate(`(report) => void import.source("./helpers/before-realm.js").then(
      (source) => report(Object.prototype.toString.call(source), source instanceof Object),
      (error) => report(error.name + ": " + error.message, false),
    )`);

    const seen = await new Promise((resolve) => {
      askInside((tag, isRealmObject) => resolve({ tag, isRealmObject }));
    });

    expect(seen.tag).toBe("[object ModuleSource]");
    expect(seen.isRealmObject).toBe(true);
    expect(tagOf(beforeRealm)).toBe("[object ModuleSource]");
  });

  test("the getter still answers undefined for an object that is not a module source", () => {
    new ShadowRealm();

    expect(tagGetter.call({})).toBeUndefined();
    expect(tagGetter.call(Object.create(Object.getPrototypeOf(beforeRealm)))).toBeUndefined();
  });
});
