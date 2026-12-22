/*---
description: The ModuleSource constructor and the prototype a source text module's source object inherits from
features: [source-phase-imports, source-phase-imports-module-source]
---*/

import source mathSource from "../helpers/math-utils.js";
import source stringSource from "../helpers/string-utils.js";
import source mathSourceAgain from "../helpers/math-utils.js";

// ESM Phase Imports (tc39/proposal-esm-phase-imports, spec.emu at 20189c7b):
// %ModuleSource% throws when called or constructed, has no global name, and is
// the constructor of %ModuleSource.prototype%, which inherits from
// %AbstractModuleSource.prototype%.

const moduleSourcePrototype = Object.getPrototypeOf(mathSource);
const ModuleSource = moduleSourcePrototype.constructor;

// The host's own source module inherits from %AbstractModuleSource%.prototype
// through a prototype of its own, so it reaches AbstractModuleSource without
// going through the prototype under test.
const hostSource = await import.source("<module source>");
const hostPrototype = Object.getPrototypeOf(hostSource);
const AbstractModuleSource = Object.getPrototypeOf(hostPrototype).constructor;

describe("the ModuleSource constructor", () => {
  test("is an own property of the prototype a module source inherits from", () => {
    expect(Object.hasOwn(moduleSourcePrototype, "constructor")).toBe(true);
    expect(moduleSourcePrototype.constructor.name).toBe("ModuleSource");
  });

  test("the prototype's constructor is writable, not enumerable and configurable", () => {
    const descriptor = Object.getOwnPropertyDescriptor(moduleSourcePrototype, "constructor");

    expect(descriptor.value).toBe(ModuleSource);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.enumerable).toBe(false);
    expect(descriptor.configurable).toBe(true);
  });

  test("is not the AbstractModuleSource constructor", () => {
    expect(ModuleSource).not.toBe(AbstractModuleSource);
    expect(AbstractModuleSource.name).toBe("AbstractModuleSource");
  });

  test("its name is ModuleSource", () => {
    const descriptor = Object.getOwnPropertyDescriptor(ModuleSource, "name");

    expect(descriptor.value).toBe("ModuleSource");
    expect(descriptor.writable).toBe(false);
    expect(descriptor.enumerable).toBe(false);
    expect(descriptor.configurable).toBe(true);
  });

  test("its length is 0", () => {
    const descriptor = Object.getOwnPropertyDescriptor(ModuleSource, "length");

    expect(descriptor.value).toBe(0);
    expect(descriptor.writable).toBe(false);
    expect(descriptor.enumerable).toBe(false);
    expect(descriptor.configurable).toBe(true);
  });

  test("its own prototype is Function.prototype", () => {
    expect(Object.getPrototypeOf(ModuleSource)).toBe(Function.prototype);
  });

  test("its prototype property is the shared prototype and cannot be changed", () => {
    const descriptor = Object.getOwnPropertyDescriptor(ModuleSource, "prototype");

    expect(descriptor.value).toBe(moduleSourcePrototype);
    expect(descriptor.writable).toBe(false);
    expect(descriptor.enumerable).toBe(false);
    expect(descriptor.configurable).toBe(false);
  });

  test("its prototype inherits from AbstractModuleSource.prototype", () => {
    expect(Object.getPrototypeOf(ModuleSource.prototype)).toBe(AbstractModuleSource.prototype);
  });

  test("has length, name and prototype as its own keys", () => {
    expect(Reflect.ownKeys(ModuleSource)).toEqual(["length", "name", "prototype"]);
  });

  test("its prototype has constructor as its only own key", () => {
    expect(Reflect.ownKeys(moduleSourcePrototype)).toEqual(["constructor"]);
  });

  test("throws a TypeError when called", () => {
    expect(() => ModuleSource()).toThrow(TypeError);
  });

  test("throws a TypeError when constructed", () => {
    expect(() => new ModuleSource()).toThrow(TypeError);
  });

  test("throws a TypeError as the target of Reflect.construct", () => {
    expect(() => Reflect.construct(ModuleSource, [])).toThrow(TypeError);
  });

  test("is a constructor that Reflect.construct accepts as newTarget", () => {
    const made = Reflect.construct(Object, [], ModuleSource);

    expect(Object.getPrototypeOf(made)).toBe(moduleSourcePrototype);
    expect(Object.prototype.toString.call(made)).toBe("[object Object]");
  });

  test("throws a TypeError when a class that extends it is constructed", () => {
    class Derived extends ModuleSource {}

    expect(() => new Derived()).toThrow(TypeError);
  });

  test("is not a global", () => {
    expect(Object.hasOwn(globalThis, "ModuleSource")).toBe(false);
    expect(typeof globalThis.ModuleSource).toBe("undefined");
  });

  test("is the constructor of the source objects of two different modules", () => {
    expect(Object.getPrototypeOf(stringSource)).toBe(moduleSourcePrototype);
    expect(stringSource.constructor).toBe(ModuleSource);
  });

  test("is the constructor of a module's source imported twice", () => {
    expect(mathSourceAgain).toBe(mathSource);
    expect(mathSourceAgain.constructor).toBe(ModuleSource);
  });

  test("is the constructor of a source object import.source() gives", async () => {
    const dynamicSource = await import.source("../helpers/math-utils.js");

    expect(dynamicSource).toBe(mathSource);
    expect(dynamicSource.constructor).toBe(ModuleSource);
  });

  test("a module source is an instance of ModuleSource and of AbstractModuleSource", () => {
    expect(mathSource instanceof ModuleSource).toBe(true);
    expect(mathSource instanceof AbstractModuleSource).toBe(true);
  });

  test("a module source keeps its ModuleSource tag", () => {
    expect(Object.prototype.toString.call(mathSource)).toBe("[object ModuleSource]");
    expect(mathSource[Symbol.toStringTag]).toBe("ModuleSource");
  });

  test("the tag getter answers undefined for the ModuleSource prototype itself", () => {
    const tagGetter = Object.getOwnPropertyDescriptor(AbstractModuleSource.prototype, Symbol.toStringTag).get;

    expect(tagGetter.call(moduleSourcePrototype)).toBeUndefined();
    expect(Object.prototype.toString.call(moduleSourcePrototype)).toBe("[object Object]");
  });

  test("the host's source module keeps its own prototype, which has no constructor of its own", () => {
    expect(hostPrototype).not.toBe(moduleSourcePrototype);
    expect(Object.hasOwn(hostPrototype, "constructor")).toBe(false);
    expect(Object.getPrototypeOf(hostPrototype)).toBe(Object.getPrototypeOf(moduleSourcePrototype));
    expect(hostSource.constructor).toBe(AbstractModuleSource);
  });
});
