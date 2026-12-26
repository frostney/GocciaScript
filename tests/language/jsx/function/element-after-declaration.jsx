/*---
description: An element on the same line after a function, async function or class declaration's body is an element, and after a function or async function expression's body a `<` compares, as TypeScript reads it
features: [jsx, compat-function]
---*/

const made = [];
const createElement = (tag) => {
  made.push(tag);
  return tag;
};

// prettier-ignore
test("after a function's, a class's and an async function's declaration", () => {
  function g() {} <a />;
  class G {} <b />;
  { function h() {} <c />; }
  async function k() {} <d />;
  expect([made, typeof g, typeof G, typeof k]).toEqual([["a", "b", "c", "d"], "function", "function", "function"]);
});

// prettier-ignore
test("a function or async function expression's body ends no statement", () => {
  const b = 1;
  const c = 0;
  expect(function () {} <b> (c)).toBe(false);
  expect(async function () {} <b> (c)).toBe(false);
});
