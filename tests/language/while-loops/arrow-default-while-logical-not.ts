/*---
description: Logical not regular expressions after a while head and non-null division inside a while head in an arrow parameter default
features: [compat-while-loops, types-as-comments, arrow-function, default-parameters, regexp]
---*/

describe("logical not after a while head in a TypeScript arrow parameter default", () => {
  test("logical not before a regular expression after a while head (guard)", () => {
    const f = (a = () => {
      let k = 0;
      while (k++ < 1) !/[)]/.test(")");
      return k;
    }) => a();

    expect(f()).toBe(2);
  });

  test("non-null division inside a while condition followed by a logical not regular expression", () => {
    const o: { n: number | null } = { n: 8 };
    const f = (a = () => {
      let k = 0;
      while (o.n! / 2 > 0 && k++ < 1)
        !/[)]/.test(")");
      return k;
    }) => a();

    expect(f()).toBe(2);
  });
});
