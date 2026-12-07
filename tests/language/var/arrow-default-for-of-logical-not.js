/*---
description: Logical not regular expression after a var destructuring binding pattern in a for-of head inside an arrow parameter default
features: [compat-var, arrow-function, default-parameters, destructuring-binding, regexp]
---*/

describe("logical not after var destructuring patterns in for-of heads", () => {
  test("var object destructuring pattern followed by of and logical not", () => {
    const s = "x";
    const f = (a = (() => {
      for (var { q } of !/[)]/.test(s) ? [{ q: 1 }] : [{ q: 2 }]) return q;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });

  test("var array destructuring pattern followed by of and logical not (guard)", () => {
    const s = "x";
    const f = (a = (() => {
      for (var [q] of !/[)]/.test(s) ? [[1]] : [[2]]) return q;
      return 0;
    })()) => a;

    expect(f()).toBe(1);
  });
});
