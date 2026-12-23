/*---
description: The operator delete takes an element whose text starts with a parenthesis
features: [jsx]
---*/

test("the operator delete with an element whose text starts with a parenthesis", () => {
  const createElement = () => ({ x: 1 });
  // prettier-ignore
  expect(delete <b>(text)</b>.x).toBe(true);
});
