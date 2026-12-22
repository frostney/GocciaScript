/*---
description: A namespace binds an object whose properties are its exported declarations, as TypeScript's emit does
features: [namespace-declaration]
---*/

namespace Shapes {
  export const sides = 4;
  const hidden = "local";
  export let area = 0;
  export function square(n: number) { return n * n; }
  export class Box { size = sides; }
  export enum Kind { Flat, Solid }
  area = square(sides);
  export const reveal = () => hidden;
}

test("an exported declaration is a property of the namespace's object", () => {
  expect(typeof Shapes).toBe("object");
  expect(Shapes.sides).toBe(4);
  expect(Shapes.square(3)).toBe(9);
  expect(new Shapes.Box().size).toBe(4);
  expect(Shapes.Kind.Solid).toBe(1);
});

test("a declaration that is not exported stays local to the body", () => {
  expect("hidden" in Shapes).toBe(false);
  expect(Shapes.reveal()).toBe("local");
});

test("the body's code reads and writes an exported variable through the object", () => {
  expect(Shapes.area).toBe(16);
});

test("the object is an ordinary extensible object with the exports as plain data properties", () => {
  expect(Object.getPrototypeOf(Shapes)).toBe(Object.prototype);
  expect(Object.isExtensible(Shapes)).toBe(true);
  expect(Object.keys(Shapes)).toEqual(["sides", "area", "square", "Box", "Kind", "reveal"]);
  const descriptor = Object.getOwnPropertyDescriptor(Shapes, "sides");
  expect(descriptor.writable).toBe(true);
  expect(descriptor.enumerable).toBe(true);
  expect(descriptor.configurable).toBe(true);
});

namespace Counter {
  export let count = 0;
  export const increment = () => {
    count++;
    count += 10;
    return count;
  };
  export const typeOfCount = () => typeof count;
  export const shadowed = (count: number) => count * 2;
  export const readLater = () => later;
  export let later = "set";
  export let unset: number;
}

test("functions in the body see the property live, written from inside or outside", () => {
  expect(Counter.increment()).toBe(11);
  Counter.count = 100;
  expect(Counter.increment()).toBe(111);
  expect(Counter.typeOfCount()).toBe("number");
});

test("a parameter or local of the export's name shadows it", () => {
  expect(Counter.shadowed(4)).toBe(8);
});

test("a read before the declaration ran sees the property, which then holds its value", () => {
  expect(Counter.readLater()).toBe("set");
});

test("an exported variable without an initializer makes no property", () => {
  expect("unset" in Counter).toBe(false);
  expect(Counter.unset).toBe(undefined);
});

namespace Calls {
  export const self = function () { return this; };
  export const callSelf = () => self();
  export function exportedFunction() { return this === Calls ? "the namespace" : "not the namespace"; }
  export const callExportedFunction = () => exportedFunction();
}

test("a call of an exported variable through its bare name has the namespace's object as this", () => {
  expect(Calls.callSelf()).toBe(Calls);
});

test("a call of an exported function declaration through its bare name calls the local function", () => {
  expect(Calls.callExportedFunction()).toBe("not the namespace");
});

namespace Destructured {
  export const { a, b: [c, ...rest] } = { a: 1, b: [2, 3, 4] };
  export let [first, second = "default"] = ["one"];
}

test("an exported destructuring declaration sets a property for each name it binds", () => {
  expect(Destructured.a).toBe(1);
  expect(Destructured.c).toBe(2);
  expect(Destructured.rest).toEqual([3, 4]);
  expect(Destructured.first).toBe("one");
  expect(Destructured.second).toBe("default");
});

namespace Constants {
  export const fixed = 1;
  export const change = () => {
    fixed = 2;
  };
}

test("assigning to an exported const in the body is a TypeError and leaves the property", () => {
  expect(() => Constants.change()).toThrow(TypeError);
  expect(Constants.fixed).toBe(1);
});

namespace Named {
  export const arrow = () => 1;
  export function declared() { return 2; }
  export class Declared {}
}

test("an exported variable's function is not named by the export, as tsc's property assignment leaves it", () => {
  expect(Named.arrow.name).toBe("");
  expect(Named.declared.name).toBe("declared");
  expect(Named.Declared.name).toBe("Declared");
});
