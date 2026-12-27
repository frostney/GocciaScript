/*---
description: The block of a `case` clause holds statements, also when the clause's expression is an arrow function with a return type or holds a `switch` of its own, so an element on the line after a `}` in it is an element even where its text starts with `(`
features: [jsx, types-as-comments]
---*/

const made: unknown[] = [];
const createElement = (tag: unknown) => {
  made.push(tag);
  return tag;
};

// prettier-ignore
test("a case whose expression is an arrow function with a return type", () => {
  made.length = 0;
  const v = 1;
  switch (v) {
    default:
    case (a: number): number => 1: {
      if (v) {}
      <a>(v)</a>;
    }
  }
  expect(made).toEqual(["a"]);
});

// prettier-ignore
test("a case whose expression holds a switch", () => {
  made.length = 0;
  const v = 1;
  const f = (g: () => void) => 1;
  switch (v) {
    case f(() => { switch (v) { case 1: { v; } } }): {
      if (v) {}
      <a>(v)</a>;
      if (v) {} <b />;
    }
  }
  expect(made).toEqual(["a", "b"]);
});
