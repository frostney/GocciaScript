/*---
description: TypeScript class members named accessor or static with optional markers and member modifiers
features: [types-as-comments, class, class-fields-public, async-await, generators]
---*/

describe("TypeScript class members named accessor or static", () => {
  test("optional instance field named accessor", () => {
    class C {
      accessor?: number;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBeUndefined();
    expect(Object.keys(C)).toEqual([]);
  });

  test("class expression optional instance field named accessor", () => {
    const C = class {
      accessor?: number;
    };
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBeUndefined();
  });

  test("optional static field named accessor", () => {
    class C {
      static accessor?: number;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual([]);
    expect(Object.keys(C)).toEqual(["accessor"]);
    expect(C.accessor).toBeUndefined();
  });

  test("optional instance method named accessor", () => {
    class C {
      accessor?(): number {
        return 1;
      }
    }
    const instance = new C();
    expect(instance.accessor!()).toBe(1);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("public instance field named accessor directly before closing brace", () => {
    class C { public accessor }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBeUndefined();
  });

  test("public optional instance field named accessor", () => {
    class C {
      public accessor?: number;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBeUndefined();
  });

  test("public static field named accessor directly before closing brace", () => {
    class C { public static accessor }
    const instance = new C();
    expect(Object.keys(instance)).toEqual([]);
    expect(Object.keys(C)).toEqual(["accessor"]);
    expect(C.accessor).toBeUndefined();
  });

  test("public optional static field named accessor", () => {
    class C {
      public static accessor?: number;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual([]);
    expect(Object.keys(C)).toEqual(["accessor"]);
    expect(C.accessor).toBeUndefined();
  });

  test("public instance field named static with initializer", () => {
    class C {
      public static = 1;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBe(1);
    expect(Object.keys(C)).toEqual([]);
  });

  test("class expression public instance field named static with initializer", () => {
    const C = class {
      public static = 2;
    };
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBe(2);
    expect(Object.keys(C)).toEqual([]);
  });

  test("public instance method named static", () => {
    class C {
      public static() {
        return 3;
      }
    }
    const instance = new C();
    expect(instance.static()).toBe(3);
    expect(Object.keys(instance)).toEqual([]);
    expect(Object.keys(C)).toEqual([]);
  });

  test("public instance field named static before semicolon", () => {
    class C {
      public static;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBeUndefined();
    expect(Object.keys(C)).toEqual([]);
  });

  test("public instance field named static directly before closing brace", () => {
    class C { public static }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBeUndefined();
    expect(Object.keys(C)).toEqual([]);
  });

  test("private typed instance field named static", () => {
    class C {
      private static: number = 4;
      read(): number {
        return this.static;
      }
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.read()).toBe(4);
    expect(Object.keys(C)).toEqual([]);
  });

  test("protected optional instance field named static", () => {
    class C {
      protected static?: number;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(Object.keys(C)).toEqual([]);
  });

  test("readonly instance field named static with initializer", () => {
    class C {
      readonly static = 5;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBe(5);
    expect(Object.keys(C)).toEqual([]);
  });

  test("override instance method named static", () => {
    class Base {
      static(): number {
        return 0;
      }
    }
    class Derived extends Base {
      override static(): number {
        return 6;
      }
    }
    const instance = new Derived();
    expect(instance.static()).toBe(6);
    expect(Object.keys(Derived)).toEqual([]);
  });

  test("public generic instance method named static", () => {
    class C {
      public static<T>(value: T): T {
        return value;
      }
    }
    const instance = new C();
    expect(instance.static<number>(7)).toBe(7);
    expect(Object.keys(C)).toEqual([]);
  });

  test("public optional instance method named static", () => {
    class C {
      public static?(): number {
        return 8;
      }
    }
    const instance = new C();
    expect(instance.static!()).toBe(8);
    expect(Object.keys(C)).toEqual([]);
  });

  test("public readonly instance field named static", () => {
    class C {
      public readonly static = 9;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBe(9);
    expect(Object.keys(C)).toEqual([]);
  });

  test("abstract field named accessor directly before closing brace is erased", () => {
    abstract class C { abstract accessor }
    const instance = new (C as unknown as new () => object)();
    expect(Object.keys(instance)).toEqual([]);
    expect(Object.keys(C)).toEqual([]);
  });

  test("abstract field named static before semicolon is erased", () => {
    abstract class C {
      abstract static;
    }
    const instance = new (C as unknown as new () => object)();
    expect(Object.keys(instance)).toEqual([]);
    expect(Object.keys(C)).toEqual([]);
  });

  test("abstract method named static with body keeps its method", () => {
    abstract class C {
      abstract static(): number {
        return 10;
      }
    }
    const instance = new (C as unknown as new () => { static(): number })();
    expect(instance.static()).toBe(10);
    expect(Object.keys(C)).toEqual([]);
  });

  test("public static followed by a real member stays a static field", () => {
    class C {
      public static x = 11;
    }
    const instance = new C();
    expect(C.x).toBe(11);
    expect(Object.keys(C)).toEqual(["x"]);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static readonly followed by a real member stays a static field", () => {
    class C {
      static readonly x = 12;
    }
    const instance = new C();
    expect(C.x).toBe(12);
    expect(Object.keys(C)).toEqual(["x"]);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("public static before a field named static stays a static field", () => {
    class C {
      public static static = 13;
    }
    const instance = new C();
    expect(C.static).toBe(13);
    expect(Object.keys(C)).toEqual(["static"]);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("public static across a line break before a real member stays static", () => {
    class C {
      public static
      x = 14;
    }
    const instance = new C();
    expect(C.x).toBe(14);
    expect(Object.keys(C)).toEqual(["x"]);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("typed instance field named accessor", () => {
    class C {
      accessor: number = 15;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBe(15);
  });

  test("generic instance method named accessor", () => {
    class C {
      accessor<T>(value: T): T {
        return value;
      }
    }
    const instance = new C();
    expect(instance.accessor<number>(16)).toBe(16);
  });

  test("static async method named get stays a method", async () => {
    class C {
      static async get(): Promise<number> {
        return 17;
      }
    }
    expect(await C.get()).toBe(17);
  });

  test("static generator method named set stays a method", () => {
    class C {
      static *set(): Generator<number> {
        yield 18;
      }
    }
    expect(C.set().next().value).toBe(18);
  });
});
