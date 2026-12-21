/*---
description: Division after a non-null assertion on non-strict let and static identifiers inside arrow parameter defaults
features: [compat-var, compat-non-strict-mode, types-as-comments, arrow-function, default-parameters]
---*/

describe("non-null division after let and static identifiers in sloppy mode", () => {
  test("let identifier before non-null assertion and division", () => {
    var let = 8;
    const f = (a = let! / 2) => a;

    expect(f()).toBe(4);
  });

  test("static identifier before non-null assertion and division", () => {
    var static = 8;
    const f = (a = static! / 2) => a;

    expect(f()).toBe(4);
  });
});
