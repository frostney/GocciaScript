/*---
description: A postfix update ends at a line break before a "[", a "(" or a template, which then starts the next statement (ES2026 §13.4, §12.10)
features: [update-expressions]
---*/

describe("a postfix update before a line break", () => {
  test("a [ on the next line starts an array literal", () => {
    let x = 0;
    const seen = [];
    x++
    [0].forEach((v) => seen.push(v));

    expect(seen).toEqual([0]);
    expect(x).toBe(1);
  });

  test("a ( on the next line starts a grouped expression", () => {
    let x = 0;
    let y = 5;
    x++
    (y = 6);

    expect(x).toBe(1);
    expect(y).toBe(6);
  });

  test("a template on the next line starts a template literal", () => {
    let x = 0;
    x++
    `t`;

    expect(x).toBe(1);
  });
});
