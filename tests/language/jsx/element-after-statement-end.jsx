/*---
description: An element on the same line after the `}` that ends a block or a declaration, and on the line after a `}` in a `case` clause whose expression holds a `switch`, is an element, as TypeScript reads it
features: [jsx]
---*/

const made = [];
const createElement = (tag) => {
  made.push(tag);
  return tag;
};

// prettier-ignore
test("after a block, an if's, an else's, a try's, a finally's and a switch's", () => {
  made.length = 0;
  const v = 1;
  { v; } <a />;
  if (v) {} <b />;
  if (!v) {} else {} <c />;
  try {} catch (e) {} finally {} <d />;
  switch (v) {} <e />;
  expect(made).toEqual(["a", "b", "c", "d", "e"]);
});

// prettier-ignore
test("in a case clause whose expression holds a switch", () => {
  made.length = 0;
  const v = 1;
  const f = (g) => 1;
  switch (v) {
    case f(() => { switch (v) { case 1: { v; } } }): {
      if (v) {}
      <a />;
      if (v) {} <b />;
    }
  }
  expect(made).toEqual(["a", "b"]);
});

// prettier-ignore
test("the body of a class expression ends no statement", () => {
  const smaller = class {} < 1;
  expect(smaller).toBe(false);
});

test("a number's property named like a keyword", () => {
  const r = 1..return / <b />;
  expect(Number.isNaN(r)).toBe(true);
});
