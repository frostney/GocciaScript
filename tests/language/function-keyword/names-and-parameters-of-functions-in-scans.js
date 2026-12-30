/*---
description: A property, a parameter list and a function's name are read in a scan ahead as the parse reads them, so a / after their operands divides
features: [compat-function, arrow-function, default-parameters, conditional, async-functions]
---*/

describe("inside an arrow function's parameter default", () => {
  test("a property named function", () => {
    const t = 6;
    const f = (o = { function: t / 2 }) => o.function;
    const g = (o = { function: () => t / 2 }) => o.function();
    const h = (o = { function: t ? t / 2 : 0 }) => o.function;
    const i = ({ function: x } = { function: 8 / 2 }) => x;

    expect([f(), g(), h(), i()]).toEqual([3, 3, 3, 4]);
  });
});
