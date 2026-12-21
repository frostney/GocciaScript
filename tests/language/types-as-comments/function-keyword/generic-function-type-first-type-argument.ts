/*---
description: A generic function type as the first type argument in the signature of a function declaration or expression
features: [types-as-comments, compat-function]
---*/

describe("a generic function type as the first type argument in a function's signature", () => {
  test("a function declaration's parameter", () => {
    function count(fns: Array<<T>(x: T) => T>) {
      return fns.length;
    }

    expect(count([])).toBe(0);
  });

  test("a function declaration's return type", () => {
    function make(): Array<<T>(x: T) => T> {
      return [(x) => x];
    }

    expect(make()[0](2)).toBe(2);
  });

  test("a parameter and a return type", () => {
    function same(fns: Array<<T>(x: T) => T>): Array<<T>(x: T) => T> {
      return fns;
    }

    expect(same([]).length).toBe(0);
  });

  test("a type parameter's constraint", () => {
    function same<F extends Array<<T>(x: T) => T>>(fns: F): F {
      return fns;
    }

    expect(same([]).length).toBe(0);
  });

  test("an overload signature", () => {
    function count(fns: Array<<T>(x: T) => T>): number;
    function count(fns: any): number {
      return fns.length;
    }

    expect(count([])).toBe(0);
  });

});
