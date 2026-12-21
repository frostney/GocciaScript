/*---
description: Arrow functions with function, trailing-comma generic function, constructor, and predicate return types parse in .js files where JSX preprocessing runs
features: [types-as-comments, arrow-function]
---*/

describe("arrow functions with function and constructor return types in .js files", () => {
  test("function return type", () => {
    const make = (): (x: number) => number => (x) => x * 2;

    expect(make()(4)).toBe(8);
  });

  test("trailing-comma generic function return type", () => {
    const make = (): <T,>(x: T) => T => (x) => x;

    expect(make()(4)).toBe(4);
  });

  test("constructor return type", () => {
    const make = (): new () => object => Object;

    expect(make() === Object).toBe(true);
  });

  test("type predicate return type with a function type", () => {
    const isFn = (a: unknown): a is (x: number) => void =>
      typeof a === "function";

    expect(isFn(1)).toBe(false);
    expect(isFn(() => {})).toBe(true);
  });
});
