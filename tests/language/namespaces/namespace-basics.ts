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
  export const readBeforeSet = later;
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

test("a read before the declaration ran sees the missing property, as tsc's N.later does", () => {
  expect(Counter.readBeforeSet).toBe(undefined);
});

test("a function declared before the export reads the property once the declaration set it", () => {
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

test("an exported const's initializer cannot change an exported const declared before it", () => {
  const assignInInitializer = () => {
    namespace K {
      export const c = 1;
      export const d = (c = 5, 0);
    }
  };
  const incrementInInitializer = () => {
    namespace K {
      export const c = 1;
      export const d = c++;
    }
  };
  const assignInPatternDefault = () => {
    namespace K {
      export const c = 1;
      export const { e = (c = 6) } = {};
    }
  };
  const assignFromAnotherBlock = () => {
    namespace K {
      export const c = 1;
    }
    namespace K {
      export const d = (c = 7, 0);
    }
  };
  expect(assignInInitializer).toThrow(TypeError);
  expect(incrementInInitializer).toThrow(TypeError);
  expect(assignInPatternDefault).toThrow(TypeError);
  expect(assignFromAnotherBlock).toThrow(TypeError);
});

test("an exported const's own pattern default runs, and its binding is set", () => {
  namespace P {
    export const { a = 2, b: [c = 3] = [] } = {};
  }
  expect(P.a).toBe(2);
  expect(P.c).toBe(3);
});

test("a script's top-level namespace is a lexical binding, not a property of globalThis", () => {
  expect(typeof Shapes).toBe("object");
  expect("Shapes" in globalThis).toBe(false);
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

namespace Ambient {
  export declare let host: number;
  export declare const fixedHost: string, pairs: Map<string, number>;
  export const readHost = () => host;
  export const writeHost = () => {
    host = 3;
  };
  export const writeFixedHost = () => {
    fixedHost = "changed";
  };
}

test("an exported declare variable is a name the body reads and writes through the namespace, with no value", () => {
  expect("host" in Ambient).toBe(false);
  (Ambient as any).host = 5;
  expect(Ambient.readHost()).toBe(5);
  Ambient.writeHost();
  expect(Ambient.host).toBe(3);
  expect("pairs" in Ambient).toBe(false);
  expect(() => Ambient.writeFixedHost()).toThrow(TypeError);
});

namespace Naming {
  export let assigned: () => number;
  export const assign = () => {
    assigned = () => 1;
  };
  export const { defaulted = () => 2 } = {} as { defaulted?: () => number };
}

test("a function assigned to an export is not named by it, as tsc's property assignment leaves it", () => {
  Naming.assign();
  expect(Naming.assigned.name).toBe("");
  expect(Naming.defaulted.name).toBe("");
});

const outerClass = "outer class";
const outerFunction = "outer function";

namespace AmbientDeclarations {
  export declare class outerClass {}
  export declare function outerFunction(): void;
  export declare enum Missing { A }
  export const read = () => [outerClass, outerFunction, typeof Missing];
}

test("an exported declare class, function or enum leaves its name unqualified, as tsc's emit does", () => {
  (AmbientDeclarations as any).outerClass = "inner";
  (AmbientDeclarations as any).outerFunction = "inner";
  (AmbientDeclarations as any).Missing = {};
  expect(AmbientDeclarations.read()).toEqual(["outer class", "outer function", "undefined"]);
});
