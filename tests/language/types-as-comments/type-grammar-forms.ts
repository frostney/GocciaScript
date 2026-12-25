/*---
description: Every form of TypeScript's type grammar still reads as a type now that an annotation's tokens are read by that grammar, and nothing in them runs
features: [types-as-comments]
---*/

class Foo {}
class Box<T> {
  value: T | undefined;
}
const shapes = { unit: 1, nested: { depth: 2 } };
let reads = 0;

describe("the type grammar reads every type form", () => {
  test("keyword, literal and template literal types", () => {
    const a: any = 1;
    const b: unknown = 2;
    const c: string | number | bigint | boolean | symbol | object = "c";
    const d: undefined | null | void | never | this = undefined as any;
    const e: "s" | 'q' | 1 | -1 | 0.5 | 1n | -2n | true | false | 0x1F = -1;
    const f: `plain` | `a${string}b${number}c` | `${"x" | "y"}-${1 | 2}` = "x-1";

    expect([a, b, c, d, e, f]).toEqual([1, 2, "c", undefined, -1, "x-1"]);
  });

  test("type queries, import types and operators", () => {
    const a: typeof shapes = shapes;
    const b: typeof shapes.nested.depth = 2;
    const c: keyof typeof shapes = "unit";
    const d: readonly number[] = [1];
    const e: unique symbol = Symbol() as any;
    const f: import("./helpers/shapes.js").Shape | typeof import("./helpers/shapes.js") = 3 as any;
    const g: typeof shapes["nested"]["depth"] = 2;

    expect([a.unit, b, c, d[0], typeof e, f, g]).toEqual([1, 2, "unit", 1, "symbol", 3, 2]);
  });

  test("array, tuple and indexed access types", () => {
    const a: number[][] = [[1]];
    const b: [string, number?] = ["b"];
    const c: [first: string, second?: number, ...rest: boolean[]] = ["c", 1, true];
    const d: [...string[], number] = [1];
    const e: Foo["constructor"] = Foo;
    const f: [type: string, of: number, as: boolean] = ["f", 1, true];

    expect([a[0][0], b[0], c.length, d[0], e, f[0]]).toEqual([1, "b", 3, 1, Foo, "f"]);
  });

  test("unions and intersections, with a leading operator", () => {
    const a:
      | "x"
      | "y" = "y";
    const b: & { p: 1 } & { q: 2 } = { p: 1, q: 2 };
    const c: (string | number)[] = [1, "c"];

    expect([a, b.q, c.length]).toEqual(["y", 2, 2]);
  });

  test("function and constructor types", () => {
    const a: () => void = () => {};
    const b: <T, const U extends readonly T[] = T[]>(x: T, ...rest: U) => T = (x) => x;
    const c: (this: Foo, { p, q: [r] }: { p: number; q: number[] }, [s, , ...t]: number[]) => void = () => {};
    const d: new () => Foo = Foo;
    const e: abstract new (value?: number) => object = Foo;
    const f: (x?: number, y?: string) => (z: number) => boolean = () => () => true;
    const g: Array<<T>(x: T) => T> = [(x) => x];

    expect([typeof a, b(4), typeof c, d, e, f()(1), g[0](5)]).toEqual(["function", 4, "function", Foo, Foo, true, 5]);
  });

  test("parameter defaults in a function type hold an expression that is not run", () => {
    const a: (x = reads++, { y = reads++ }?: { y?: number }, [z = reads++]?: number[]) => void = () => {};
    const b: new (x = reads++) => Foo = Foo;
    const c: { m(x = reads++): void } = { m() {} };

    expect([typeof a, b, typeof c.m, reads]).toEqual(["function", Foo, "function", 0]);
  });

  test("conditional types, infer and its constraint", () => {
    type First<T> = T extends [infer H, ...infer _] ? H : never;
    const a: Foo extends object ? "yes" : "no" = "yes";
    const b: Box<number> extends Box<infer U extends number> ? U : never = 1;
    const c: (Foo extends object ? 1 : 2) | 3 = 3;
    const d: First<[1, 2]> = 1;

    expect([a, b, c, d]).toEqual(["yes", 1, 3, 1]);
  });

  test("mapped types with their modifiers and key remapping", () => {
    const a: { [K in "x" | "y"]: number } = { x: 1, y: 2 };
    const b: { readonly [K in keyof Foo]?: Foo[K] } = {};
    const c: { -readonly [K in "z"]-?: number } = { z: 3 };
    const d: { +readonly [K in "w" as `get${K}`]+?: () => K } = {};

    expect([a.y, Object.keys(b).length, c.z, Object.keys(d).length]).toEqual([2, 0, 3, 0]);
  });

  test("object types with every kind of member", () => {
    const a: {
      (x: number): string;
      new (x: number): Foo;
      <T>(x: T): T;
      [key: string]: unknown;
      readonly p: number;
      q?: string,
      m?<T>(x: T): T
      get size(): number;
      set size(value: number);
      [Symbol.iterator](): Iterator<number>;
      "quoted name": 1;
      42: number;
      if: number;
    } = { p: 1 } as any;
    const b: {} = {};
    const c: { a: 1; } | { a: 2, } = { a: 2 };

    expect([a.p, Object.keys(b).length, c.a]).toEqual([1, 0, 2]);
  });

  test("type predicates in return types", () => {
    const isString = (x: unknown): x is string => typeof x === "string";
    const check = (x: unknown): asserts x is number => {};
    const truthy = (x: unknown): asserts x => {};
    class Guard {
      is(): this is Foo { return false; }
    }

    expect([isString("a"), check(1), truthy(1), new Guard().is()]).toEqual([true, undefined, undefined, false]);
  });

  test("a parameter's type named is after keyof is not a predicate", () => {
    type is<T> = keyof T;
    const read = (key: keyof is<Foo>, other: is<Foo>) => [key, other];

    expect(read("a" as any, "b" as any)).toEqual(["a", "b"]);
  });

  test("asserted types", () => {
    const value: unknown = { p: 1 };
    const a = value as () => void;
    const b = value as any!;
    const c = value satisfies unknown;
    const d = (value as { p: number }).p;
    const e = value as new () => Foo;

    expect([a, b, c, d, e]).toEqual([value, value, value, 1, value]);
  });

  test("type arguments with a trailing comma, and a '>>' that closes two lists", () => {
    const a: Box<Box<number>> = new Box();
    const b: Map<string, Array<number>,> = new Map();
    const c: Array<Array<Array<number>>>= [];

    expect([a instanceof Box, b.size, c.length]).toEqual([true, 0, 0]);
  });

  test("a method's return type with an object type keeps the method's body", () => {
    class C {
      m(): keyof { a: 1 } { return "a"; }
    }

    expect(new C().m()).toBe("a");
  });
});
