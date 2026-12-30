/*---
description: Division after a non-null assertion on a parenthesised postfix update expression inside a TypeScript arrow parameter default; the assertion straight after the update is refused, as TypeScript refuses it
features: [types-as-comments, arrow-function, default-parameters]
---*/

describe("division after a non-null assertion on a parenthesised postfix update expression", () => {
  test("postfix increment before non-null assertion and division", () => {
    let n = 8;
    const f = (a: number = (n++)! / 2) => a;

    expect(f()).toBe(4);
    expect(n).toBe(9);
  });

  test("postfix decrement before non-null assertion and division", () => {
    let n = 8;
    const f = (a: number = (n--)! / 2) => a;

    expect(f()).toBe(4);
    expect(n).toBe(7);
  });
});
