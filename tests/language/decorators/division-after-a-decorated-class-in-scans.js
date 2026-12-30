/*---
description: A / after a decorated class expression divides in an arrow function's parameter default
features: [decorators, arrow-function, default-parameters]
---*/

test("a decorated class expression and a division", () => {
  const d = () => {};
  const f = (a = @d class {} / 2) => a;
  const g = (a = @(() => { if (1) /[)}]/.test(""); }) @d class {} / 2) => a;

  expect(f()).toBeNaN();
  expect(g()).toBeNaN();
});
