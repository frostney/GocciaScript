/*---
description: the ModuleSource tag belongs to a module source itself, not to an object that inherits from one, and its mark never reaches a script
features: [source-phase-imports]
---*/

// %AbstractModuleSource%.prototype[Symbol.toStringTag] answers
// HostGetModuleSourceModuleRecord(O) for the object O itself (Source Phase
// Imports, 28.1.3.2), so the getter reads only the object's own mark.

import source mathModuleSource from "../helpers/math-utils.js";

const tagGetter = Object.getOwnPropertyDescriptor(
  Object.getPrototypeOf(Object.getPrototypeOf(mathModuleSource)),
  Symbol.toStringTag,
).get;

describe("the ModuleSource tag", () => {
  test("an object made with Object.create from a module source is not tagged ModuleSource", () => {
    expect(Object.prototype.toString.call(Object.create(mathModuleSource))).toBe("[object Object]");
  });

  test("an object whose prototype was set to a module source is not tagged ModuleSource", () => {
    expect(tagGetter.call(Object.setPrototypeOf({}, mathModuleSource))).toBeUndefined();
  });

  test("a module source whose prototype was set to null is still a module source to the getter", () => {
    const prototype = Object.getPrototypeOf(mathModuleSource);
    Object.setPrototypeOf(mathModuleSource, null);
    try {
      expect(tagGetter.call(mathModuleSource)).toBe("ModuleSource");
    } finally {
      Object.setPrototypeOf(mathModuleSource, prototype);
    }
  });

  test("a Proxy of a module source is not a module source", () => {
    expect(tagGetter.call(new Proxy(mathModuleSource, {}))).toBeUndefined();
  });

  test("a Proxy on the prototype chain is never asked for the module source's mark", () => {
    const keys = [];
    const child = Object.create(
      new Proxy(mathModuleSource, {
        get(target, key, receiver) {
          keys.push(key);
          return Reflect.get(target, key, receiver);
        },
      }),
    );
    expect(tagGetter.call(child)).toBeUndefined();
    expect(keys).toEqual([]);
  });

  test("the host's module source is tagged ModuleSource", async () => {
    const hostSource = await import.source("<module source>");
    expect(Object.prototype.toString.call(hostSource)).toBe("[object ModuleSource]");
  });

  test("an object made with Object.create from the host's module source is not tagged ModuleSource", async () => {
    const hostSource = await import.source("<module source>");
    expect(Object.prototype.toString.call(Object.create(hostSource))).toBe("[object Object]");
  });
});
