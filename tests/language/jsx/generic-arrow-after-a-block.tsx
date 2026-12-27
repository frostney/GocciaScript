/*---
description: A generic arrow function that starts a statement after a block's or a class declaration's `}` is a generic arrow function, not an element
features: [jsx, types-as-comments]
---*/

// prettier-ignore
test("a generic arrow function after a block and a class declaration", () => {
  const made: unknown[] = [];
  if (made) {}
  <T extends string>(x: T) => x;
  class K {}
  <const T,>(x: T) => x;
  made.push(K);
  expect(made.length).toBe(1);
});
