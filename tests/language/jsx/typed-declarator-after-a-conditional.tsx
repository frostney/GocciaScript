/*---
description: A conditional whose first branch reads as an arrow function with a return type waits for no colon after the declaration's comma, so the next binding's annotation holds type parameters, not an element
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => [tag, ...children];
const identity = (x: unknown) => x;

// prettier-ignore
test("a typed binding after a conditional whose alternate is an arrow function", () => {
  const v = 0, b = 1;
  const r = v ? (b) : e => 1, g: <T>(x: T) => T = identity;
  expect([typeof r, g(2)]).toEqual(["function", 2]);
});

// prettier-ignore
test("an element after a comma that follows such a conditional", () => {
  const v = 0, b = 1;
  const list = [v ? (b) : e => 1, <i />];
  expect(list[1]).toEqual(["i"]);
});
