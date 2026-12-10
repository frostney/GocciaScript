/*---
description: An enum member named "%arguments" leaves arguments in a later initializer the function's arguments object
features: [enum-declaration, arguments-object]
---*/

test("a member named \"%arguments\" leaves arguments in a later initializer an object", () => {
  function f() {
    enum E { "%arguments" = 1, B = (() => typeof arguments)() }
    return E.B;
  }

  expect(f(1)).toBe("object");
});

test("arguments in a later initializer after a member named \"%arguments\" holds the call's arguments", () => {
  function f() {
    enum E { "%arguments" = 1, B = (() => arguments.length)() }
    return E.B;
  }

  expect(f(1, 2, 3)).toBe(3);
});
