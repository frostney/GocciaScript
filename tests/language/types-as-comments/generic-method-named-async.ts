/*---
description: A class method named async may have type parameters, as one named get, static or any other word may
features: [types-as-comments, class, async-await]
---*/

// TypeScript 5.9.3 reads `async` as a modifier only before what can follow
// one (nextTokenCanFollowModifier); a `<` cannot, so the word is the name.
// A plain `async<T>()`, instance and static, is in class-type-parameter-heads.ts.

describe("generic method named async", () => {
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
});
