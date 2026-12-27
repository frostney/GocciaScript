/*---
description: A binding named `type` in a for-of head names no type alias, so an element after `of` is an element
features: [jsx]
---*/

const createElement = (tag) => [tag];

// prettier-ignore
test("an element after a for-of binding named type", () => {
  const seen = [];
  for (const type of <b />) seen.push(type);
  let type;
  for (type of <d />) seen.push(type);
  expect(seen).toEqual(["b", "d"]);
});
