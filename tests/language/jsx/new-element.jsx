/*---
description: An element can be the operand of new in a JavaScript file with JSX
features: [jsx]
---*/

const createElement = (tag) => tag;

test("an element after new is read as an element", () => {
  class Made {}
  const make = () => new <Made />;
  expect(typeof make).toBe("function");
});
