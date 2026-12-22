/*---
description: structuredClone throws DataCloneError for a JavaScript ModuleSource whatever its prototype, and clones an ordinary object that only inherits from one
features: [source-phase-imports, structuredClone]
---*/

// A module source has the internal slots of a module source object, so HTML's
// StructuredSerializeInternal throws for it. The engine recognizes it by the
// internal key that brands it (ADR 0297). Its refusal message names Object:
// the clone reads the tag without running the Symbol.toStringTag getter.

import source mathModuleSource from "../helpers/math-utils.js";

const expectDataCloneError = (value) => {
  expect(() => structuredClone(value)).toThrow(DOMException);
  expect(() => structuredClone(value)).toThrow(
    expect.objectContaining({
      name: "DataCloneError",
      code: 25,
      message: "Object object could not be cloned.",
    }),
  );
};

const expectPlainCopy = (clone, expected) => {
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual(expected);
};

const withPrototype = (source, prototype, run) => {
  const original = Object.getPrototypeOf(source);
  Object.setPrototypeOf(source, prototype);
  try {
    run();
  } finally {
    Object.setPrototypeOf(source, original);
  }
};

describe("structuredClone with a JavaScript ModuleSource", () => {
  test("a static import source binding throws DataCloneError", () => {
    expectDataCloneError(mathModuleSource);
  });

  test("a module source inside an object throws DataCloneError", () => {
    expectDataCloneError({ source: mathModuleSource });
  });

  test("a dynamic import.source() result throws DataCloneError", async () => {
    const dynamicSource = await import.source("../helpers/source-dynamic-import-side-effect.js");
    expectDataCloneError(dynamicSource);
  });

  test("a module source whose prototype was set to null throws DataCloneError", () => {
    withPrototype(mathModuleSource, null, () => expectDataCloneError(mathModuleSource));
  });

  test("a module source whose prototype was set to Object.prototype throws DataCloneError", () => {
    withPrototype(mathModuleSource, Object.prototype, () => expectDataCloneError(mathModuleSource));
  });

  test("a dynamic import.source() result whose prototype was set to null throws DataCloneError", async () => {
    const dynamicSource = await import.source("../helpers/source-dynamic-import-side-effect.js");
    withPrototype(dynamicSource, null, () => expectDataCloneError(dynamicSource));
  });
});

describe("structuredClone with an object that only inherits from a JavaScript ModuleSource", () => {
  test("Object.create(ModuleSource.prototype) clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(Object.getPrototypeOf(mathModuleSource))), {});
  });

  test("Object.create(AbstractModuleSource.prototype) clones as an empty object", () => {
    const abstractPrototype = Object.getPrototypeOf(Object.getPrototypeOf(mathModuleSource));
    expectPlainCopy(structuredClone(Object.create(abstractPrototype)), {});
  });

  test("an object with its own data and ModuleSource.prototype as its prototype clones as that data", () => {
    const value = Object.setPrototypeOf({ a: 1 }, Object.getPrototypeOf(mathModuleSource));
    expectPlainCopy(structuredClone(value), { a: 1 });
  });

  test("an object whose prototype is a module source clones as an empty object", () => {
    expectPlainCopy(structuredClone(Object.create(mathModuleSource)), {});
  });
});
