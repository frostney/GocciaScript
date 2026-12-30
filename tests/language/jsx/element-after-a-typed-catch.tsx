/*---
description: An element may start after a `catch` block whose parameter has a type and after an exported class's declaration
features: [jsx, types-as-comments]
---*/

const made: unknown[] = [];
const createElement = (tag: unknown) => {
  made.push(tag);
  return tag;
};

// prettier-ignore
export class E {} <a />;

// prettier-ignore
test("an element after a typed catch block and an exported class", () => {
  try {} catch (e: unknown) {} <b />;
  expect(made).toEqual(["a", "b"]);
});
