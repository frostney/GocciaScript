/*---
description: A class method named async may have type parameters, as one named get, static or any other word may
features: [types-as-comments, class, async-await]
---*/

// TypeScript 5.9.3 reads `async` as a modifier only before what can follow
// one (nextTokenCanFollowModifier); a `<` cannot, so the word is the name.

describe("generic method named async", () => {
  test("an instance method", () => {
    class C {
      async<T>(x: T): T {
        return x;
      }
    }
    expect(new C().async(3)).toBe(3);
  });

  test("a static method", () => {
    class C {
      static async<T>(x: T): T {
        return x;
      }
    }
    expect(C.async(3)).toBe(3);
  });

  test("after TypeScript's modifiers, and optional", () => {
    class C {
      public static async?<T>(x: T): T {
        return x;
      }
      private async<T>(x: T): T {
        return x;
      }
      run(): number {
        return this.async(7);
      }
    }
    expect(C.async!(6)).toBe(6);
    expect(new C().run()).toBe(7);
  });

  test("methods named get and static with type parameters", () => {
    class A {
      get<T>(x: T): T {
        return x;
      }
    }
    class B {
      static<T>(x: T): T {
        return x;
      }
    }
    expect(new A().get(3)).toBe(3);
    expect(new B().static(3)).toBe(3);
  });

  test("async followed by a method name is still the modifier", async () => {
    class C {
      async m<T>(x: T): Promise<T> {
        return x;
      }
    }
    const result = new C().m(9);
    expect(result instanceof Promise).toBe(true);
    expect(await result).toBe(9);
  });
});
