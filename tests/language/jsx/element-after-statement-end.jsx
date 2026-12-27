/*---
description: An element or a regular expression on the same line after the `}` that ends a block or a declaration starts a statement, as TypeScript reads it; after a class expression or an object literal a `<` compares
features: [jsx, decorators]
---*/

const made = [];
const createElement = (tag) => {
  made.push(tag);
  return tag;
};

// prettier-ignore
test("an element after a block, an if's, an else's, a try's, a catch's, a finally's and a switch's", () => {
  made.length = 0;
  const v = 1;
  { v; } <a />;
  if (v) {} <b />;
  if (!v) {} else {} <c />;
  try {} catch (e) {} finally {} <d />;
  switch (v) {} <e />;
  try {} catch {} <f />;
  expect(made).toEqual(["a", "b", "c", "d", "e", "f"]);
});

// prettier-ignore
test("an element after a decorated class's declaration", () => {
  made.length = 0;
  @((c) => c) class D {} <a />;
  @((c) => c) @((c) => c) class E {} <b />;
  expect(made).toEqual(["a", "b"]);
});

// prettier-ignore
test("a regular expression after a block", () => {
  const v = 1;
  const results = [];
  if (v) {} results.push(/<q>/.test("<q>"));
  try {} catch {} results.push(/<q>/.test("x"));
  expect(results).toEqual([true, false]);
});

// prettier-ignore
test("a class expression's body and an object literal end no statement", () => {
  const b = 1;
  const c = 0;
  expect(class {} <b> (c)).toBe(false);
  const o = {} <b> (c);
  expect(o).toBe(false);
});
