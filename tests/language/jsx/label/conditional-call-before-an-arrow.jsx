/*---
description: A conditional whose `:` follows a call or a parenthesised operand and comes before an arrow function pairs with its `?`, so the `default` or label after it reads as it should
features: [jsx]
---*/

const made = [];
const createElement = (tag) => {
  made.push(tag);
  return tag;
};
const f = (v) => v;
const b = 1;

// prettier-ignore
test("a default clause after a case whose conditional calls before an arrow", () => {
  made.length = 0;
  let r;
  switch (2) {
    case 1: r = 1 ? f(2) : y => y
    default: { r ? <a /> : <b />; }
  }
  expect(made).toEqual(["b"]);
});

// prettier-ignore
test("a label after a declaration whose conditional calls before an arrow", () => {
  made.length = 0;
  let r = 1 ? f(2) : y => y
  lbl: { r ? <a /> : <b />; }
  expect(made).toEqual(["a"]);
});

// prettier-ignore
test("a default clause and a label after a conditional whose first branch is parenthesised", () => {
  made.length = 0;
  let r = 1 ? (b) : y => y
  lbl: { r ? <a /> : <b />; }
  switch (2) {
    case 1: r = 1 ? (b) : y => y
    default: { r ? <a /> : <b />; }
  }
  expect(made).toEqual(["a", "a"]);
});
