/*---
description: Under ASI a typed class field with no initializer ends at a line break or at the class body's closing brace
features: [automatic-semicolon-insertion, types-as-comments, class, class-fields-public]
---*/

describe("typed fields under ASI", () => {
  test("a typed field before the closing brace on its line", () => {
    class C { x: number }
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("two typed fields on two lines", () => {
    class C { x: number
      y: string }
    expect(Object.keys(new C())).toEqual(["x", "y"]);
  });

  test("a typed field on each line, with the closing brace on its own line", () => {
    class C {
      x: number
      y: { a: number }
      z: Array<{ b: string }>
    }
    expect(Object.keys(new C())).toEqual(["x", "y", "z"]);
  });

  test("a class expression", () => {
    const C = class { x: number }
    expect(Object.keys(new C())).toEqual(["x"])
  });

  test("a static block and a static field on the lines after typed fields", () => {
    const log: string[] = [];
    class C { x: number
      static { log.push("block"); }
      y: string
      static z = 1 }
    expect(log).toEqual(["block"]);
    expect(Object.keys(new C())).toEqual(["x", "y"]);
    expect(C.z).toBe(1);
  });

  test("a computed field on the line after a typed field", () => {
    const key = "k";
    class C { x: string
      [key] = 1
      y: string[] }
    expect(Object.keys(new C())).toEqual(["x", "k", "y"]);
    expect(new C().k).toBe(1);
  });

  test("a method named extends on the line after a typed field", () => {
    class C { x: string
      extends(a: number): number { return a } }
    expect(new C().extends(4)).toBe(4);
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("a field named extends on the line after a type whose last comma has nothing after it", () => {
    class C { x: [number,]
      extends = 1 }
    class D { x: { a: number, }
      extends: number = 2 }
    class E { x: Array<[string,],>
      extends() { return 3 } }
    class F { x: [[number,],] | { a: string, }
      extends }
    expect(Object.keys(new C())).toEqual(["x", "extends"]);
    expect(new C().extends).toBe(1);
    expect(new D().extends).toBe(2);
    expect(new E().extends()).toBe(3);
    expect(Object.keys(new F())).toEqual(["x", "extends"]);
  });

  test("the constraint of a type parameter or an infer on the line after its name", () => {
    class C { x: <A, B
      extends A,>(a: A, b: B) => B
      y: number[] extends [infer U
      extends string,] ? 1 : 2
      z = 1 }
    expect(Object.keys(new C())).toEqual(["x", "y", "z"]);
  });

  test("members named as, in, instanceof, is and satisfies on the lines after typed fields", () => {
    class C { a: number
      as(): number { return 1 }
      b: number
      in = 2
      c: number
      instanceof(v: number): number { return v }
      d: number
      satisfies(): number { return 3 }
      e: number
      is }
    const c = new C();
    expect(Object.keys(c)).toEqual(["a", "b", "in", "c", "d", "e", "is"]);
    expect(c.as()).toBe(1);
    expect(c.in).toBe(2);
    expect(c.instanceof(4)).toBe(4);
    expect(c.satisfies()).toBe(3);
  });

  test("a definite assignment assertion before a line break", () => {
    class C { x!: number
      y = 1 }
    expect(Object.keys(new C())).toEqual(["x", "y"]);
  });
});
