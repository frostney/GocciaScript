/*---
description: A member named like a private name of the enclosing class binds nothing, so the private name keeps its meaning in a later initializer (its own file, since the engine faulted on it before the fix)
features: [enum-declaration, class-fields-private]
---*/

test("a member named like a private name of the class leaves the private field readable", () => {
  class C {
    #a = 7;
    m() {
      enum E { "#a" = 5, B = this.#a }
      return E.B;
    }
  }

  expect(new C().m()).toBe(7);
});
