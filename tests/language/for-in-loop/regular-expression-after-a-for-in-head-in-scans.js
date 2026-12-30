/*---
description: A scan ahead of the parse reads a regular expression after the ) of a for-in head and after its block
features: [regexp, arrow-function, default-parameters]
---*/

describe("a for-in head inside an arrow function's parameter default", () => {
  test("a regular expression after the head's ) and after the loop's block", () => {
    const f = (a = () => {
      let n = 0;
      for (const k in { a: 1, b: 2 }) /[}]/.test("}") && n++;
      for (const k in {}) {} /[)]/.test(")") && n++;
      return n;
    }) => a;
    expect(f()()).toBe(3);
  });
});
