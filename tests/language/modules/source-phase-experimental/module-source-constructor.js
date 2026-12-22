/*---
description: The ModuleSource constructor and the prototype a source text module's source object inherits from
features: [source-phase-imports, source-phase-imports-module-source]
---*/

import source mathSource from "../helpers/math-utils.js";
import source stringSource from "../helpers/string-utils.js";

// ESM Phase Imports (tc39/proposal-esm-phase-imports, spec.emu at 20189c7b):
// %ModuleSource% throws when called or constructed, has no global name, and is
// the constructor of %ModuleSource.prototype%, which inherits from
// %AbstractModuleSource.prototype%. The text gives the function itself no
// [[Prototype]] or length, so it has ECMA-262 clause 18's for a built-in.

const moduleSourcePrototype = Object.getPrototypeOf(mathSource);
// Read as an own property: an inherited constructor would be AbstractModuleSource.
const ModuleSource = Object.getOwnPropertyDescriptor(moduleSourcePrototype, "constructor")?.value;

// The host's own source module inherits from %AbstractModuleSource%.prototype
// through a prototype of its own, so it reaches AbstractModuleSource without
// going through the prototype under test.
const hostSource = await import.source("<module source>");
const hostPrototype = Object.getPrototypeOf(hostSource);
const AbstractModuleSource = Object.getPrototypeOf(hostPrototype).constructor;

describe("the ModuleSource constructor", () => {
  test("is an own property of the prototype a module source inherits from", () => {
    expect(Object.hasOwn(moduleSourcePrototype, "constructor")).toBe(true);
    expect(typeof ModuleSource).toBe("function");
  });

  test("the prototype's constructor is writable, not enumerable and configurable", () => {
    const descriptor = Object.getOwnPropertyDescriptor(moduleSourcePrototype, "constructor");

    expect(descriptor.value).toBe(ModuleSource);
    expect(descriptor.writable).toBe(true);
    expect(descriptor.enumerable).toBe(false);
    expect(descriptor.configurable).toBe(true);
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
    expect(typeof ModuleSource).toBe("function");
    expect(() => ModuleSource()).toThrow(TypeError);
  });

  test("throws a TypeError when constructed", () => {
    expect(typeof ModuleSource).toBe("function");
    expect(() => new ModuleSource()).toThrow(TypeError);
  });

  test("throws a TypeError as the target of Reflect.construct", () => {
    expect(typeof ModuleSource).toBe("function");
    expect(() => Reflect.construct(ModuleSource, [])).toThrow(TypeError);
  });

  test("is a constructor that Reflect.construct accepts as newTarget", () => {
    const made = Reflect.construct(Object, [], ModuleSource);

    expect(Object.getPrototypeOf(made)).toBe(moduleSourcePrototype);
  });

  test("throws a TypeError when a class that extends it is constructed", () => {
    class Derived extends ModuleSource {}

    expect(() => new Derived()).toThrow(TypeError);
  });

  test("is not a global", () => {
    expect(Object.hasOwn(globalThis, "ModuleSource")).toBe(false);
    expect(typeof globalThis.ModuleSource).toBe("undefined");
  });

  test("AbstractModuleSource is not a global either", () => {
    expect(Object.hasOwn(globalThis, "AbstractModuleSource")).toBe(false);
    expect(typeof globalThis.AbstractModuleSource).toBe("undefined");
  });

  test("is the constructor of the source objects of two different modules", () => {
    expect(Object.getPrototypeOf(stringSource)).toBe(moduleSourcePrototype);
    expect(stringSource.constructor).toBe(ModuleSource);
  });

  test("a module source is an instance of ModuleSource and of AbstractModuleSource", () => {
    expect(mathSource instanceof ModuleSource).toBe(true);
    expect(mathSource instanceof AbstractModuleSource).toBe(true);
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
  });
});
