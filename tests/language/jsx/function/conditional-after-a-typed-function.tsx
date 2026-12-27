/*---
description: The colon of a function expression's return type in a conditional's first branch is the return type's, and the conditional's own colon comes after the body, so an element after it is an element
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => [tag, ...children];

// prettier-ignore
test("an element after a conditional whose first branch is a typed function expression", () => {
  const x = false ? function (a): number { return a; } : <b>(x)</b>;
  const y = [false ? function f(a): number { return a; } : <b>(y)</b>];
  const z = (false ? function (a): number { return a; } : (v) => <b>(z)</b>)(1);
  expect([x, y, z]).toEqual([["b", "(x)"], [["b", "(y)"]], ["b", "(z)"]]);
});
