/*---
description: A realm's first module source made after a ShadowRealm made its own still has that realm's ModuleSource
features: [source-phase-imports, source-phase-imports-module-source, ShadowRealm]
---*/

// No static `import source` here: the outer realm makes no module source
// before the ShadowRealm makes its own, so each realm's ModuleSource is made
// while the other realm's already exists.

const askInRealm = (realm) => {
  const ask = realm.evaluate(`(report) => void import.source("./helpers/after-realm.js").then(
    (source) => {
      const prototype = Object.getPrototypeOf(source);
      const constructor = Object.getOwnPropertyDescriptor(prototype, "constructor")?.value;
      report(JSON.stringify({
        name: constructor?.name,
        sharedPrototype: constructor?.prototype === prototype,
        realmFunction: Object.getPrototypeOf(Object.getPrototypeOf(constructor)) === Function.prototype,
      }));
    },
    (error) => report(JSON.stringify({ error: error.name + ": " + error.message })),
  )`);

  return new Promise((resolve) => {
    ask((text) => resolve(JSON.parse(text)));
  });
};

describe("ModuleSource when a ShadowRealm makes a module source first", () => {
  test("the outer realm's first module source has the outer realm's own ModuleSource", async () => {
    const seen = await askInRealm(new ShadowRealm());

    expect(seen).toEqual({ name: "ModuleSource", sharedPrototype: true, realmFunction: true });

    const outer = await import.source("./helpers/before-realm.js");
    const prototype = Object.getPrototypeOf(outer);
    const ModuleSource = Object.getOwnPropertyDescriptor(prototype, "constructor")?.value;

    expect(ModuleSource.name).toBe("ModuleSource");
    expect(ModuleSource.prototype).toBe(prototype);
    expect(Object.getPrototypeOf(Object.getPrototypeOf(ModuleSource))).toBe(Function.prototype);
    expect(Object.prototype.toString.call(outer)).toBe("[object ModuleSource]");
  });
});
