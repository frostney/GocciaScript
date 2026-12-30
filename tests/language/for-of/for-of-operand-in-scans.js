/*---
description: The word of in a for...of head is an operator in a scan ahead of the parse too, so a class after it is an expression and a / after it starts a regular expression
features: [for-of, arrow-function, default-parameters, regexp]
---*/

describe("the expression after of, inside an arrow function's parameter default", () => {
  test("a class and a division", () => {
    const f = (a = () => {
      for (const x of class {} / 2 > 0 ? [7] : [1]) return x;
    }) => a;

    expect(f()()).toBe(1);
  });

  test("a regular expression after a member of a string literal", () => {
    const f = (a = () => {
      for ("a".x of /[)}]/) return 1;
      return 2;
    }) => a;

    expect(() => f()()).toThrow(TypeError);
  });
});
