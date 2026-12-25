/*---
description: TypeScript's member modifiers and static are read in any order before a member's name
features: [types-as-comments, class, class-fields-public, class-static-fields-public, class-static-methods]
---*/

// TypeScript 5.9.3 parseModifiers reads the modifiers before a member in any
// order. Its checker reports the orders other than its own (an accessibility
// modifier, static, override, readonly), and its output is the same for each.
// The tests read private members from outside their class to check their
// values, which the checker reports too (TS2341).

describe("member modifier orders", () => {
  test("a visibility modifier, static and readonly on a field, in each order", () => {
    class C {
      private static readonly a = 1;
      public static readonly b = 2;
      protected static readonly c: number = 3;
      static private readonly d = 4;
      static readonly private e = 5;
      readonly static private f = 6;
      readonly private static g = 7;
      private readonly static h = 8;
    }
    expect(Object.keys(C)).toEqual(["a", "b", "c", "d", "e", "f", "g", "h"]);
    expect([C.a, C.b, C.c, C.d, C.e, C.f, C.g, C.h]).toEqual([1, 2, 3, 4, 5, 6, 7, 8]);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("a visibility modifier, static and override on a method, in each order", () => {
    class Base {
      static m(): number { return 0; }
    }
    class A extends Base {
      public static override m(): number { return 1; }
    }
    class B extends Base {
      static public override m(): number { return 2; }
    }
    class C extends Base {
      static override public m(): number { return 3; }
    }
    class D extends Base {
      override static public m(): number { return 4; }
    }
    class E extends Base {
      override public static m(): number { return 5; }
    }
    class F extends Base {
      public override static m(): number { return 6; }
    }
    expect([A.m(), B.m(), C.m(), D.m(), E.m(), F.m()]).toEqual([1, 2, 3, 4, 5, 6]);
    expect(Object.getOwnPropertyNames(A.prototype)).toEqual(["constructor"]);
  });

  test("static after a visibility modifier before an accessor, async and a generator", async () => {
    class C {
      private static accessor a = 1;
      public static async b(): Promise<number> { return 2; }
      protected static *c(): Generator<number> { yield 3; }
      public static get d(): number { return 4; }
      private static readonly e = 5;
    }
    expect(C.a).toBe(1);
    expect(await C.b()).toBe(2);
    expect(C.c().next().value).toBe(3);
    expect(C.d).toBe(4);
    expect(C.e).toBe(5);
  });

  test("a private name after static that follows readonly", () => {
    class C {
      readonly static #x = 1;
      static read(): number { return C.#x; }
    }
    expect(C.read()).toBe(1);
  });

  test("a modifier written twice", () => {
    // TypeScript's checker reports the first repeated or misplaced modifier
    // of each (TS1028, TS1029), and reading the protected z from outside
    // (TS2445); its output is the same as with one.
    class C {
      public public x = 1;
      readonly private readonly y = 2;
      static protected protected z = 3;
    }
    expect(Object.keys(new C())).toEqual(["x", "y"]);
    expect(C.z).toBe(3);
  });

  test("members named after a modifier stay so named", () => {
    class C {
      readonly = 1;
      static() { return 2; }
      public static static = 3;
      private static readonly readonly = 4;
      override = 5;
    }
    const instance = new C();
    expect(instance.readonly).toBe(1);
    expect(instance.static()).toBe(2);
    expect(C.static).toBe(3);
    expect(C.readonly).toBe(4);
    expect(instance.override).toBe(5);
  });
});
