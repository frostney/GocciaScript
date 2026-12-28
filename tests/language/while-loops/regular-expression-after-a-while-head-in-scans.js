/*---
description: A scan ahead of the parse reads a regular expression after the ) of a while head and of a do-while statement
features: [regexp, arrow-function, default-parameters]
---*/

describe("a while head inside an arrow function's parameter default", () => {
  test("a regular expression after the head's )", () => {
    const f = (a = () => {
      let n = 0;
      while (n < 1) /[}]/.test("}") && n++;
      return n;
    }) => a;
    expect(f()()).toBe(1);
  });

  test("a regular expression after a while statement's block and a do-while statement", () => {
    const f = (a = () => {
      let n = 0;
      while (0) {} /[)]/.test(")") && n++;
      do {} while (0); /[\]]/.test("]") && n++;
      return n;
    }) => a;
    expect(f()()).toBe(2);
  });
});
