/*---
description: Function-name inference for destructuring targets carrying TypeScript assertions
features: [types-as-comments, destructuring, Function.name]
---*/

describe("destructuring targets with TypeScript assertions and default functions", () => {
  test("parenthesized non-null assertion target leaves default unnamed", () => {
    let x: any;
    [(x!) = () => {}] = [];

    expect(x.name).toBe("");
  });

  test("parenthesized identifier inside an as assertion leaves default unnamed", () => {
    let x: any;
    [((x) as any) = () => {}] = [];

    expect(x.name).toBe("");
  });

  test("parenthesized as assertion target leaves default unnamed under types-as-comments erasure", () => {
    let x: any;
    [(x as any) = () => {}] = [];

    expect(x.name).toBe("");
  });

  test("unparenthesized non-null assertion target still infers default name", () => {
    let x: any;
    [x! = () => {}] = [];

    expect(x.name).toBe("x");
  });

  test("unparenthesized as assertion on a destructuring target still infers default name", () => {
    let x: any;
    [x as any = () => {}] = [];

    expect(x.name).toBe("x");
  });
});
