/*---
description: A declare field defines nothing, on an instance or on the class, as TypeScript emits nothing for it; a member named declare keeps running
features: [types-as-comments, class, class-fields-public, class-static-fields-public]
---*/

const ownNames = (value: object): string[] =>
  Reflect.ownKeys(value).filter((key) => typeof key === "string") as string[];

describe("declare fields", () => {
  test("an instance field", () => {
    class C {
      declare x: number;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual([]);
    expect("x" in instance).toBe(false);
  });

  test("a static field, with declare before or after static", () => {
    class C {
      declare static x: number;
      static declare y: string;
    }
    expect(ownNames(C)).toEqual(["length", "name", "prototype"]);
  });

  test("with the access modifiers and readonly, over an inherited field", () => {
    class Base {
      x: unknown = 1;
    }
    class C extends Base {
      public declare a: number;
      declare readonly b: number;
      protected declare c: number;
      private declare readonly d: number;
      declare x: number;
      static declare readonly e: number;
      declare public static f: number;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["x"]);
    expect(instance.x).toBe(1);
    expect(ownNames(C)).toEqual(["length", "name", "prototype"]);
  });

  test("narrowing an inherited property keeps the base class's value", () => {
    class Animal {
      kind: string = "animal";
    }
    class Dog extends Animal {
      declare kind: "dog";
    }
    expect(new Dog().kind).toBe("animal");
    expect(Object.keys(new Dog())).toEqual(["kind"]);
  });

  test("optional, untyped, and a type that holds braces", () => {
    class C {
      declare a?: number;
      declare b;
      declare c: { d: number; e: () => { f: string } };
      declare g: Array<{ h: number }>
    }
    expect(Object.keys(new C())).toEqual([]);
  });

  test("string, number and dotted computed names", () => {
    const k = "k";
    class C {
      declare "s": number;
      declare 1: number;
      declare [Symbol.iterator]: () => Iterator<number>;
      declare ["literal"]: number;
      declare [k]: number;
    }
    const instance = new C();
    expect(Reflect.ownKeys(instance)).toEqual([]);
    expect(Reflect.ownKeys(C.prototype)).toEqual(["constructor"]);
  });

  test("directly before the closing brace and in a class expression", () => {
    class A { declare x: number }
    const B = class { declare x: number; y = 2 };
    expect(Object.keys(new A())).toEqual([]);
    expect(Object.keys(new B())).toEqual(["y"]);
  });

  test("a declare field named by a template, a negative number or an optional dotted name", () => {
    const names = { k: "k" } as const;
    class C {
      declare [`a`]: number;
      declare [-1]: string;
      declare [names?.k]: string;
      z = 1;
    }
    expect(Object.keys(new C())).toEqual(["z"]);
  });

  test("an abstract declare field", () => {
    abstract class A {
      abstract declare x: number;
    }
    // TypeScript's checker reports that B implements no x (TS2515); its
    // output is the same.
    class B extends A {}
    expect(Object.keys(new B())).toEqual([]);
  });

  test("members named declare keep running", () => {
    class C {
      declare = 1;
      static declare() {
        return 2;
      }
    }
    class D {
      declare: number;
      declare2?: string
    }
    class E {
      declare
    }
    class F {
      declare?: number;
      readonly declare2 = 3;
    }
    class G {
      public declare<T>(value: T): T {
        return value;
      }
    }
    class H {
      declare() {
        return 4;
      }
    }
    expect(new C().declare).toBe(1);
    expect(C.declare()).toBe(2);
    expect(new H().declare()).toBe(4);
    expect(Object.keys(new D())).toEqual(["declare", "declare2"]);
    expect(Object.keys(new E())).toEqual(["declare"]);
    expect(Object.keys(new F())).toEqual(["declare", "declare2"]);
    expect(new G().declare(4)).toBe(4);
  });
});
