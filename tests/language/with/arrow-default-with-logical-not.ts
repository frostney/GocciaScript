/*---
description: Logical not regular expressions after a with head and non-null division inside a with head in an arrow parameter default
features: [compat-non-strict-mode, types-as-comments, arrow-function, default-parameters, regexp]
---*/

describe("logical not after a with head in a TypeScript arrow parameter default", () => {
  test("logical not before a regular expression after a with head (guard)", () => {
    const f = (a = () => {
      with ({}) !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });

  test("non-null division inside a with head followed by a logical not regular expression", () => {
    const o: { n: number | null } = { n: 8 };
    const f = (a = () => {
      with ({ v: o.n! / 2 })
        !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });
});
