/*---
description: In non-strict mode with automatic semicolon insertion a line break between let and its binding does not end a for head's declaration
features: [compat-non-strict-mode, compat-asi, compat-var, compat-for-in-loop, compat-traditional-for-loop]
---*/

test("a for-of binding on the line after let is declared", () => {
  const seen = [];

  for (let
    x of [1, 2]) seen.push(x);

  expect(seen).toEqual([1, 2]);
});

test("a for-in binding on the line after let is declared", () => {
  const seen = [];

  for (let
    key in { a: 1, b: 2 }) seen.push(key);

  expect(seen).toEqual(["a", "b"]);
});

test("a counter with an initializer on the line after let is declared", () => {
  const readers = [];

  for (let
    i = 0; i < 2; i++) readers.push(() => i);

  expect(readers.map((read) => read())).toEqual([0, 1]);
});

test("a binding without an initializer on the line after let is declared", () => {
  var x = "outer";
  const seen = [];

  for (let
    x; ; ) {
    seen.push(x);
    x = "inner";
    break;
  }

  expect(seen).toEqual([undefined]);
  expect(x).toBe("outer");
});

test("a for await binding on the line after let is declared", async () => {
  const seen = [];

  for await (let
    x of [Promise.resolve(1), 2]) seen.push(x);

  expect(seen).toEqual([1, 2]);
});

test("a binding after several line breaks and comments is declared", () => {
  const seen = [];

  for (let // the binding follows

    /* two lines
       further down */
    x of [3, 4]) seen.push(x);

  expect(seen).toEqual([3, 4]);
});

test("an array pattern on the line after let is declared", () => {
  const seen = [];

  for (let
    [a, b] of [[1, 2]]) seen.push(a + b);

  expect(seen).toEqual([3]);
});

test("an object pattern on the line after let is declared", () => {
  const seen = [];

  for (let
    { a } of [{ a: 5 }]) seen.push(a);

  expect(seen).toEqual([5]);
});
