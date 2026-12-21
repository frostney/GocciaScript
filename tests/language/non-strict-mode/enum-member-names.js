/*---
description: In non-strict code an enum member named like one of the compiler's own locals shadows nothing
features: [enum-declaration, non-strict-mode]
---*/

test("a member named \"%this\" leaves this in a later initializer of a non-strict method the receiver", () => {
  const o = {
    m() {
      enum E { "%this" = 1, B = (() => typeof this)() }
      return E.B;
    },
  };

  expect(o.m()).toBe("object");
});

test("a member named \"%this\" leaves this in a later initializer of a non-strict function the global object", () => {
  function f() {
    enum E { "%this" = 1, B = (() => this === globalThis)() ? "global" : "other" }
    return E.B;
  }

  expect(f()).toBe("global");
});
