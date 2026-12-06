/*---
description: Logical not regular expressions after a line break, a newline-separated return block, and a labeled block inside a TypeScript arrow parameter default
features: [compat-asi, compat-label, types-as-comments, arrow-function, default-parameters, regexp]
---*/

describe("logical not after ASI boundaries and labels in a TypeScript arrow parameter default", () => {
  test("line break before logical not after an operand (guard)", () => {
    const f = (a = () => {
      const x = 1
      !/[)]/.test(")")
      return x
    }) => a();

    expect(f()).toBe(1);
  });

  test("line break before logical not after a non-null assertion (guard)", () => {
    const o: { n: number | null } = { n: 8 };
    const f = (a = () => {
      const x = o.n!
      !/[)]/.test(")")
      return x
    }) => a();

    expect(f()).toBe(8);
  });

  test("line break after return before a block and logical not (guard)", () => {
    const f = (a = () => {
      return
      {} !/[)]/.test(")")
    }) => a();

    expect(f()).toBeUndefined();
  });

  test("labeled block followed by logical not (guard)", () => {
    const f = (a = () => {
      outer: {} !/[)]/.test(")")
      return 1
    }) => a();

    expect(f()).toBe(1);
  });
});
