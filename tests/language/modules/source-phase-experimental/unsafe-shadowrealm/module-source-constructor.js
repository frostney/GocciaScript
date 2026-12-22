/*---
description: Each realm has its own ModuleSource constructor for the module sources asked for in it
features: [source-phase-imports, source-phase-imports-module-source, ShadowRealm]
---*/

import source beforeRealm from "./helpers/before-realm.js";

const ModuleSource = Object.getPrototypeOf(beforeRealm).constructor;

// Objects cannot leave a ShadowRealm, so the realm reports what it sees as text.
// The specifier is written into the realm's code as a literal: a literal import
// of a project file needs no read grant.
const askInRealm = (realm, specifier) => {
  const ask = realm.evaluate(`(report) => void import.source(${JSON.stringify(specifier)}).then(
    (source) => {
      const prototype = Object.getPrototypeOf(source);
      const constructor = prototype.constructor;
      report(JSON.stringify({
        ownConstructor: Object.hasOwn(prototype, "constructor"),
        name: constructor.name,
        sharedPrototype: constructor.prototype === prototype,
        // the class it extends is this realm's AbstractModuleSource, made with this realm's Function.prototype
        realmFunction:
          Object.getPrototypeOf(constructor).name === "AbstractModuleSource" &&
          Object.getPrototypeOf(Object.getPrototypeOf(constructor)) === Function.prototype,
        global: Object.hasOwn(globalThis, "ModuleSource"),
      }));
    },
    (error) => report(JSON.stringify({ error: error.name + ": " + error.message })),
  )`);

  return new Promise((resolve) => {
    ask((text) => resolve(JSON.parse(text)));
  });
};

describe("ModuleSource in a ShadowRealm", () => {
  test("a source asked for inside a realm has that realm's own ModuleSource", async () => {
    const seen = await askInRealm(new ShadowRealm(), "./helpers/before-realm.js");

    expect(seen).toEqual({
      ownConstructor: true,
      name: "ModuleSource",
      sharedPrototype: true,
      realmFunction: true,
      global: false,
    });
  });

  test("a source first asked for inside a realm has that realm's own ModuleSource", async () => {
    const seen = await askInRealm(new ShadowRealm(), "./helpers/after-realm.js");

    expect(seen.ownConstructor).toBe(true);
    expect(seen.realmFunction).toBe(true);
  });

  test("the outer realm's module source keeps its own ModuleSource after a realm is made", async () => {
    await askInRealm(new ShadowRealm(), "./helpers/before-realm.js");

    expect(Object.hasOwn(Object.getPrototypeOf(beforeRealm), "constructor")).toBe(true);
    expect(beforeRealm.constructor).toBe(ModuleSource);
    expect(ModuleSource.name).toBe("ModuleSource");
  });

  test("a source the outer realm asks for after a realm did keeps the outer ModuleSource", async () => {
    await askInRealm(new ShadowRealm(), "./helpers/after-realm.js");

    const afterRealm = await import.source("./helpers/after-realm.js");

    expect(afterRealm.constructor).toBe(ModuleSource);
    expect(Object.getPrototypeOf(afterRealm)).toBe(ModuleSource.prototype);
  });
});
