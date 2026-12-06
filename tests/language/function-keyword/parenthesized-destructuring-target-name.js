/*---
description: Parenthesized destructuring targets do not infer names for anonymous function, async function, or generator defaults
features: [compat-function, destructuring, Function.name]
---*/

describe("parenthesized destructuring targets with function expression defaults", () => {
  test("anonymous function expression default stays unnamed", () => {
    let fn;
    [(fn) = function() {}] = [];

    expect(fn.name).toBe("");
  });

  test("anonymous generator expression default stays unnamed", () => {
    let fn;
    [(fn) = function*() {}] = [];

    expect(fn.name).toBe("");
  });

  test("unparenthesized target still infers anonymous function expression name", () => {
    let fn;
    [fn = function() {}] = [];

    expect(fn.name).toBe("fn");
  });
});
