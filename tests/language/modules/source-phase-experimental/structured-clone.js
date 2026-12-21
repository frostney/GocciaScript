/*---
description: structuredClone throws DataCloneError for JavaScript ModuleSource objects whatever their prototype, and clones ordinary objects inheriting from their prototype
features: [source-phase-imports, structuredClone]
---*/

import source mathModuleSource from "../helpers/math-utils.js";

const expectDataCloneError = (value) => {
  let error;
  try {
    structuredClone(value);
  } catch (e) {
    error = e;
  }
  expect(error instanceof DOMException).toBe(true);
  expect(error.name).toBe("DataCloneError");
  expect(error.code).toBe(25);
};

const expectPlainCopy = (clone, expected) => {
  expect(Object.getPrototypeOf(clone)).toBe(Object.prototype);
  expect(clone).toEqual(expected);
};

describe("structuredClone with JavaScript ModuleSource", () => {
  test("throws DataCloneError for a static import source binding", () => {
    expectDataCloneError(mathModuleSource);
    expectDataCloneError({ source: mathModuleSource });
  });

  test("throws DataCloneError for a dynamic import.source() result", async () => {
    const dynamicSource = await import.source("../helpers/source-dynamic-import-side-effect.js");
    expectDataCloneError(dynamicSource);
  });

  test("throws DataCloneError when a ModuleSource's prototype was set to null or Object.prototype", () => {
    const prototype = Object.getPrototypeOf(mathModuleSource);
    try {
      Object.setPrototypeOf(mathModuleSource, null);
      expectDataCloneError(mathModuleSource);

      Object.setPrototypeOf(mathModuleSource, Object.prototype);
      expectDataCloneError(mathModuleSource);
    } finally {
      Object.setPrototypeOf(mathModuleSource, prototype);
    }
  });

  test("clones ordinary objects inheriting from a ModuleSource prototype or instance", () => {
    const moduleSourcePrototype = Object.getPrototypeOf(mathModuleSource);
    const abstractModuleSourcePrototype = Object.getPrototypeOf(moduleSourcePrototype);

    expectPlainCopy(structuredClone(Object.create(moduleSourcePrototype)), {});
    expectPlainCopy(structuredClone(Object.create(abstractModuleSourcePrototype)), {});
    expectPlainCopy(structuredClone(Object.setPrototypeOf({ a: 1 }, moduleSourcePrototype)), {
      a: 1,
    });
    expectPlainCopy(structuredClone(Object.create(mathModuleSource)), {});
  });
});
