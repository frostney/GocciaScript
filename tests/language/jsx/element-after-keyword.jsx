/*---
description: An element can follow a keyword with no space between them
features: [jsx]
---*/

const createElement = (tag) => tag;

test("return with no space before the element", () => {
  // prettier-ignore
  const render = () => { return<b />; };
  expect(render()).toBe("b");
});

test("typeof with no space before the element", () => {
  // prettier-ignore
  expect(typeof<b />).toBe("string");
});
