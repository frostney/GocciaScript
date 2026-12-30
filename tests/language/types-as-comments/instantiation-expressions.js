/*---
description: In JavaScript files a value followed by '<', a list of names and '>' stays a comparison wherever TypeScript would read type arguments without a call
features: [types-as-comments]
---*/

describe("a '<' after a value in a JavaScript file", () => {
  const a = 1;
  const b = 2;
  const c = 0;

  test("before an operand on the next line", () => {
    // prettier-ignore
    const r = a < b >
      c;

    expect(r).toBe(true);
  });

  test("before [ on the next line", () => {
    // prettier-ignore
    const r = a < b >
      [0];

    expect(r).toBe(true);
  });

  test("before a regular expression", () => {
    // prettier-ignore
    const r = a < b > /x/g.lastIndex;

    expect(r).toBe(true);
  });

  test("before an operand and a binary operator on the next line", () => {
    // prettier-ignore
    const r = a < b >
      c || 5;

    expect(r).toBe(true);
  });
});
