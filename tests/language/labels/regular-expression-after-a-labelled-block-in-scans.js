/*---
description: A scan ahead of the parse reads a regular expression after a labelled block and right after a label
features: [regexp, arrow-function, default-parameters]
---*/

describe("a labelled statement inside an arrow function's parameter default", () => {
  test("a regular expression after a labelled block and after a label", () => {
    const f = (a = () => {
      let n = 0;
      outer: {} /[}]/.test("}") && n++;
      inner: /[)]/.test(")") && n++;
      return n;
    }) => a;
    expect(f()()).toBe(2);
  });
});
