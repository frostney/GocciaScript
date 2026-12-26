/*---
description: In a JSX file, a type parameter list that starts the line after the function keyword or a function's name is read as type parameters, as in the TSX file beside it, which covers every kind of function
features: [jsx, types-as-comments, compat-function]
---*/

const createElement = (tag, props) => ({ tag, props });

// prettier-ignore
test("a function expression's type parameters on the line after the keyword", () => {
  const identity = function
  <T>(value: T): T {
    return value;
  };
  const named = function echo
  <T>(value: T): T {
    return value;
  };
  expect(identity("a")).toBe("a");
  expect(named("b")).toBe("b");
});
