/*---
description: Function declarations and generic function expressions with two type arguments in parameter defaults
features: [compat-function, types-as-comments, arrow-function, default-parameters]
---*/

describe("function keyword controls and defaults with type arguments", () => {
  const d = 2;

  test("function declaration default with nested arrow return type (issue #2833 control)", () => {
    function g(q = (b): Map<string, number> => d) {
      return q;
    }

    expect(g()(0)).toBe(2);
  });

  test("generic function expression with return type in an arrow default", () => {
    const fn = ((q = function<T, U>(x: T): Map<T, U> { return x; }) => q)();

    expect(fn(5)).toBe(5);
  });
});
