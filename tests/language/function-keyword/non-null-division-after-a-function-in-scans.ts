/*---
description: A / after a non-null assertion on a function expression divides in an arrow function's parameter default
features: [types-as-comments, compat-function, arrow-function, default-parameters]
---*/

test("a function expression, a non-null assertion and a division", () => {
  const f = (a: any = function () { return 1; }! / 2) => a;
  const g = (a = () => {
    for (const x of function () {}! / 2 > 0 ? [7] : [1]) return x;
  }) => a;

  expect(f()).toBeNaN();
  expect(g()()).toBe(1);
});
