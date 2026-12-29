/*---
description: The expressions in a class member without a body are read and never run
features: [types-as-comments]
---*/

const log: string[] = [];
const note = (what: string): any => { log.push(what); return what; };

test("a method signature's default values and computed keys do not run", () => {
  log.length = 0;
  class Box {
    m({ a = note("method") }: any): void;
    m(b: any): any { return b; }
    [note("computed")](): void;
    [Symbol.iterator](): any { return "iterator"; }
  }
  expect(new Box().m(4)).toBe(4);
  expect(new Box()[Symbol.iterator]()).toBe("iterator");
  expect(log).toEqual([]);
});

test("an abstract member's computed name and default values do not run", () => {
  log.length = 0;
  abstract class Shape {
    abstract [note("field")]: number;
    abstract [note("method")]({ a = note("default") }: any): void;
    abstract get [note("getter")](): number;
    abstract set [note("setter")]({ a = note("value") }: any);
    describe(): string { return "shape"; }
  }
  class Square extends Shape {}
  expect(new Square().describe()).toBe("shape");
  expect(Object.getOwnPropertyNames(Shape.prototype)).toEqual(["constructor", "describe"]);
  expect(log).toEqual([]);
});

test("a constructor signature may hold what its constructor may", () => {
  class Base { kind = "base"; get name() { return "name"; } }
  class Derived extends Base {
    constructor({ a = super.name, b = new.target }: any);
    constructor(options: any) { super(); this.kind = options; }
  }
  expect(new Derived("derived").kind).toBe("derived");
});
