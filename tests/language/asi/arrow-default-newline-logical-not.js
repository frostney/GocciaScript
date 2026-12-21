/*---
description: Logical not regular expression after a line break inside a JavaScript arrow parameter default
features: [compat-asi, arrow-function, default-parameters, regexp]
---*/

describe("logical not after a line break in a JavaScript arrow parameter default", () => {
  test("line break before logical not after an operand (guard)", () => {
    const f = (a = () => {
      const x = 1
      !/[)]/.test(")")
      return x
    }) => a();

    expect(f()).toBe(1);
  });
});
