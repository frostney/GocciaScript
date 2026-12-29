/*---
description: A type inside an arrow function's parameter default ends where the parse ends it, so a / after it divides
features: [types-as-comments, arrow-function, default-parameters, conditional, async-functions]
---*/

describe("division after an asserted type, inside an arrow function's parameter default", () => {
  test("as const", () => {
    const f = (a = 8 as const / 2) => a;
    const g = (a = () => 8 as const / 2) => a;

    expect(f()).toBe(4);
    expect(g()()).toBe(4);
  });

  test("as void", () => {
    const x: any = 8;
    const f = (a: any = x as void / (2)) => a;

    expect(f()).toBe(4);
  });

  test("an object type and a conditional type", () => {
    const x: any = 8;
    const f = (a: any = x as { n: number } / 2) => a;
    const g = (a: any = x as (typeof x extends string ? "s" : "n") / 2) => a;

    expect(f()).toBe(4);
    expect(g()).toBe(4);
  });
});

describe("a type closed by a token that also holds an equals sign", () => {
  test("a declared type and its initializer", () => {
    const y: any = 4;
    const f = (p = () => {
      let a: Array<any>= y / 2;
      let b: Array<Array<any>>= y / 4;
      let c: Array<Array<Array<any>>>= y / 8;
      return [a, b, c];
    }) => p;

    expect(typeof f()).toBe("function");
  });

  test("a return type and its arrow", () => {
    const f = (p = () => {
      const g = (x: any): Array<any>=> x ? [1] as any : {} / 2;
      return g(1);
    }) => p();

    expect(f()).toEqual([1]);
  });
});

describe("a conditional in the body of an arrow function whose return type ends in )", () => {
  test("a union in parentheses", () => {
    const f = (p = () => {
      const g = (x: any): (string | number) => x ? 1 : {} / 2;
      return g(1);
    }) => p();

    expect(f()).toBe(1);
  });

  test("keyof and a type query in parentheses", () => {
    const q = { a: 1 };
    const f = (p = () => {
      const g = (x: any): keyof (typeof q) => x ? "a" : {} / 2 as any;
      return g(1);
    }) => p();

    expect(f()).toBe("a");
  });

  test("a regular expression after await", async () => {
    const f = (p = () => {
      const g = async (x: any): (Promise<string>) => (await /[)}]/).source;
      return g(1);
    }) => p();

    expect(await f()).toBe("[)}]");
  });

  test("a function type in parentheses in a conditional's branch", () => {
    const f = (p = (c: any) => {
      const g = c ? (z: any): ((x: number) => string) => () => "s" : class A {} / 2;
      return g;
    }) => p;

    expect(f()(1)(0)(0)).toBe("s");
    expect(f()(0)).toBeNaN();
  });
});

describe("await in the body of an async arrow function whose return type is a function type", () => {
  test("in a conditional's branch", async () => {
    const f = (p = (c: any) =>
      c ? async (): (y: number) => number => await { valueOf() { return 8; } } / 2 as any : 0) => p;

    expect(await f()(1)()).toBe(4);
    expect(f()(0)).toBe(0);
  });
});

describe("a class or an object literal before an assertion and a division", () => {
  test("as the value of a property", () => {
    const f = (a: any = [{ x: {} as const / 2, y: class {} satisfies unknown / 2, z: 8 }]) => a;

    expect(f()).toEqual([{ x: NaN, y: NaN, z: 8 }]);
  });

  test("in a template literal in a class field", () => {
    const n: any = 8;
    const f = (p = class {
      y = `${n as any / 2}`;
      [n] = `${{ v: n satisfies any / 4 }.v}`;
    }) => p;
    const o: any = new (f())();

    expect([o.y, o[8]]).toEqual(["4", "2"]);
  });
});

describe("a class or an object literal before a non-null assertion and a division", () => {
  test("a class", () => {
    const f = (a: any = class {}! / 2) => a;

    expect(f()).toBeNaN();
  });

  test("a class in the head of a for...of loop", () => {
    const f = (a = () => {
      for (const x of class {}! / 2 > 0 ? [7] : [1]) return x;
    }) => a;

    expect(f()()).toBe(1);
  });

  test("the object literal after new", () => {
    const f = (a = () => new { a: 1 }! / 2) => a;

    expect(() => f()()).toThrow(TypeError);
  });
});

describe("a comparison after an asserted type in parentheses, inside an arrow function's parameter default", () => {
  test("a > before a regular expression closes no type arguments", () => {
    const n: any = 1;
    const f = (a = n as (any) < 2 > /[)]/) => a;
    const g = (a = [n satisfies (any) < 2 > /"/, 7]) => a;

    const h = (
      a = n as { [`${n as (x: any) => asserts x < 2 > /[)]/}`]: 1 },
    ) => a;

    expect(f()).toBe(false);
    expect(g()).toEqual([false, 7]);
    expect(h()).toBe(n);
  });

  test("an imported type takes type arguments", () => {
    const f = (a: any = 8 as import("./x")<1> / 2) => a;

    expect(f()).toBe(4);
  });
});

describe("division after an assertion of an assertion, inside an arrow function's parameter default", () => {
  test("the last type is an object type", () => {
    const n: any = 8;
    const f = (a = n as unknown as { x: 1 } / 2) => a;
    const g = (a = [n satisfies any as { x: 1 } as { y: 1 } / 4, 7]) => a;
    const h = (a = [n as const as (x: 1) => { y: 1 }, 9]) => a[1] / 3;
    let v: { [n as unknown as { x: 1 } / 2]: 1 } = 5 as any;

    expect([f(), g(), h(), v]).toEqual([4, [2, 7], 3, 5]);
  });
});

describe("divisions after a type argument list in a key", () => {
  test("a { after the last one is an object literal", () => {
    let v: { [f(a<b>/c/{}/g/2)]: 1 } = 1;
    let w: { [a<b>/a<c>/{}/g/2]: 1 } = 2;

    expect(v + w).toBe(3);
  });
});
