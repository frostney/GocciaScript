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

describe("keyof at the end of a line where it is a name (guard)", () => {
  test("the line break ends the statement", () => {
    const keyof = 5, c = 1;
    const f = (a = () => {
      const v = c ? (c) : keyof
      let z = v
      return z
    }) => a;

    expect(f()()).toBe(1);
  });
});

describe("a type operator at a line end in a function type a conditional's arrow function returns", () => {
  test("before await and a regular expression, in a parameter's default", async () => {
    const f = (p = [
      async (c: any) => c ? (x: any): (a: any) => keyof
        any => x : await /[)}\]]/.source,
      async (c: any) => c ? c ? (x: any): (a: any) => keyof
        any => x : 1 : await /[)}\]]/.source,
    ]) => p;

    for (const g of f()) {
      expect(typeof (await g(true))).toBe("function");
      expect(await g(false)).toBe("[)}\\]]");
    }
  });

  test("in type arguments, in a parameter's whole default", async () => {
    const f = (p = async (c: any) => c ? async (): Promise<keyof
      any> => 1 : (await /[)}\]]/).source) => p;

    expect(typeof (await f()(true))).toBe("function");
    expect(await f()(false)).toBe("[)}\\]]");
  });

  test("in the body of an arrow function in another conditional", () => {
    const f = (d: any) => d ? (c: any) => c ? (x: any): () => keyof
      any => x : (x: any): any => /[)}\]]/.source : 0;
    const g = (d: any) => d ? (x: any): any => (y: any): () => () => unique
      symbol => y : (y: any): keyof
      any => 2;

    expect(f(true)(true)(3)).toBe(3);
    expect(f(true)(false)(3)).toBe("[)}\\]]");
    expect(g(true)(1)(4)).toBe(4);
    expect(g(false)(1)).toBe(2);
  });
});
