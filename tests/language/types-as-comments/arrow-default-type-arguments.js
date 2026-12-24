/*---
description: JavaScript files preserve relational comparison readings in arrow parameter defaults while erasing constructor type arguments
features: [types-as-comments, arrow-function, default-parameters]
---*/

describe("arrow parameter defaults in .js files", () => {
  const a = 1;
  const b = 2;
  const c = 4;
  const d = 3;

  test("two parameters with comparisons stay two parameters", () => {
    const fn = (q = a < b, z = c > d) => [q, z];

    expect(fn()).toEqual([true, true]);
  });

  test("two parameters with parenthesized right-hand comparison stay two parameters", () => {
    const fn = (q = a < b, z = c > (d)) => [q, z];

    expect(fn()).toEqual([true, true]);
  });

  test("comparison default followed by a second parameter", () => {
    const fn = (q = a < b, z) => [q, z];

    expect(fn(undefined, 5)).toEqual([true, 5]);
  });

  test("parenthesized comma expression with comparisons stays an expression", () => {
    expect((a < b, c > (d))).toBe(true);
  });

  test("new expression with two type arguments in an arrow default", () => {
    const fn = (cache = new Map<string, number>()) => cache;

    expect(fn() instanceof Map).toBe(true);
  });
});
