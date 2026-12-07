/*---
description: Logical not regular expression after a labeled block inside an arrow parameter default
features: [compat-label, types-as-comments, arrow-function, default-parameters, regexp]
---*/

describe("logical not after a labeled block in an arrow parameter default", () => {
  test("labeled block followed by logical not (guard)", () => {
    const f = (a = () => {
      outer: {} !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });
});
