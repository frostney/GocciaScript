/*---
description: A type operator at the end of a line in a nested return-typed arrow's return type, with automatic semicolon insertion
features: [types-as-comments, conditional, arrow-function]
---*/

describe("a type operator at the end of a line in a nested return-typed arrow", () => {
  // The scan that finds where the outer arrow's body ends reads on across the
  // line break after the operator, as the parse does in the inner return type.
  type T = { a: number };
  const o = { a: 1 };
  const c = 1, a = 2;

  test("keyof", () => {
    const v = c ? (p): unknown => c ? (q): keyof
      T => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });

  test("keyof typeof", () => {
    const v = c ? (p): unknown => c ? (q): keyof typeof
      o => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });

  test("unique", () => {
    const v = c ? (p): unknown => c ? (q): unique
      symbol => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });

  test("readonly", () => {
    const v = c ? (p): unknown => c ? (q): readonly
      number[] => [a] : 1 : 2;

    expect(((v as () => () => number[])())()).toEqual([2]);
  });

  test("infer", () => {
    const v = c ? (p): unknown => c ? (q): T extends Array<infer
      U> ? U : never => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });

  test("is", () => {
    const v = c ? (p): unknown => c ? (q): q is
      string => a : 1 : 2;

    expect(((v as () => () => number)())()).toBe(2);
  });
});

describe("a word at the end of a line that is no type operator in a scan (guard)", () => {
  test("keyof as a name ends its statement at the line break", () => {
    const keyof = 5, c = 1;
    const f = (a = () => {
      const v = c ? (c) : keyof
      let z = v
      return z
    }) => a;

    expect(f()()).toBe(1);
  });
});
