/*---
description: A generic function type as the first type argument in the signature of a function declaration that is skipped as unsupported
features: [types-as-comments, parser-warnings, unsupported-features]
---*/

describe("a skipped function signature that holds a generic function type as the first type argument", () => {
  test("in its parameter and its return type", () => {
    let ran = false;

    function f(a: Array<<T>(x: T) => T>): Array<<T>(x: T) => T> {
      ran = true;
      return a;
    }

    expect(ran).toBe(false);
    expect(typeof f).toBe("undefined");
  });

  test("in the constraint of its type parameter", () => {
    let ran = false;

    function f<F extends Array<<T>(x: T) => T>>(a: F) {
      ran = true;
      return a;
    }

    expect(ran).toBe(false);
    expect(typeof f).toBe("undefined");
  });
});
