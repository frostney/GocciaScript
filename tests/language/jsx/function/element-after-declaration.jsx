/*---
description: An element on the same line after a function or class declaration's body is an element, as TypeScript reads it
features: [jsx, compat-function]
---*/

const made = [];
const createElement = (tag) => {
  made.push(tag);
  return tag;
};

// prettier-ignore
test("after a function's and a class's declaration", () => {
  function g() {} <a />;
  class G {} <b />;
  { function h() {} <c />; }
  expect([made, typeof g, typeof G]).toEqual([["a", "b", "c"], "function", "function"]);
});
