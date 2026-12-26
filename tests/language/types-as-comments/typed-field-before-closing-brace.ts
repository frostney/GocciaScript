/*---
description: A typed class field with no initializer ends at the class body's closing brace, and a brace that closes something in the type belongs to the type
features: [types-as-comments, class, class-fields-public, class-fields-private]
---*/

describe("typed field directly before the closing brace", () => {
  test("a typed field", () => {
    class C { x: number }
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("two typed fields with a semicolon between them", () => {
    class Point { x: number; y: number }
    expect(Object.keys(new Point())).toEqual(["x", "y"]);
  });

  test("an optional, a readonly and a private field", () => {
    class A { x?: number }
    class B { readonly x: number }
    class C { #p: number; has(): boolean { return #p in this; } }
    expect(Object.keys(new A())).toEqual(["x"]);
    expect(Object.keys(new B())).toEqual(["x"]);
    expect(new C().has()).toBe(true);
  });

  test("an accessor and a static field", () => {
    class A { accessor x: number }
    class B { static x: Array<number> }
    const a = new A();
    a.x = 1;
    expect(a.x).toBe(1);
    expect(Object.keys(B)).toEqual(["x"]);
  });

  test("an abstract field is erased", () => {
    abstract class A { abstract x: number }
    // TypeScript's checker reports that B implements no x (TS2515); its
    // output is the same.
    class B extends A {}
    expect(Object.keys(new B())).toEqual([]);
  });

  test("after a method", () => {
    class C { m(): number { return 1 } x: number }
    expect(Object.keys(new C())).toEqual(["x"]);
    expect(new C().m()).toBe(1);
  });

  test("in a class expression", () => {
    const C = class { x: number };
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("an object type", () => {
    class C { x: { a: number } }
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("an object type as a type argument", () => {
    class C { x: Array<{ a: number }> }
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("a function type that returns an object type", () => {
    class C { x: () => { b: string } }
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("a template literal type", () => {
    class C { x: `id-${number}` }
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("a mapped type and an object type in a union", () => {
    class C { x: { [K in "a" | "b"]: number } | { c: string } }
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("the closing brace on the next line", () => {
    class C {
      x: number;
      y: string
    }
    expect(Object.keys(new C())).toEqual(["x", "y"]);
  });

  test("the class is followed by a statement on its line", () => {
    class C { x: number } const instance = new C();
    expect(Object.keys(instance)).toEqual(["x"]);
  });
});
