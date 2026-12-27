/*---
description: The colon of an arrow function's return type in a conditional's first branch is the return type's, and the conditional's own colon comes after the arrow, so an element after it is an element
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown) => tag;
const a = true;
const b = 1;
const d = 2;

// prettier-ignore
test("an element after a conditional whose first branch is a typed arrow function", () => {
  const x = a ? (b): any => (d) : <e>(x)</e>;
  expect(typeof x).toBe("function");
  const y = !a ? (b): any => (d) : <e>(x)</e>;
  expect(y).toBe("e");
});
