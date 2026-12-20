/*---
description: In non-strict mode with automatic semicolon insertion a for head whose let has no binding after it uses the variable named let
features: [compat-non-strict-mode, compat-asi, compat-var, compat-for-in-loop, compat-traditional-for-loop]
---*/

test("let before in is the target of a for-in loop", () => {
  var let;
  const seen = [];

  for (let in { a: 1, b: 2 }) seen.push(let);

  expect(seen).toEqual(["a", "b"]);
});

test("let before in on the next line is the target of a for-in loop", () => {
  var let;
  const seen = [];

  for (let
    in { a: 1, b: 2 }) seen.push(let);

  expect(seen).toEqual(["a", "b"]);
});

test("let before a semicolon is the init expression", () => {
  var let = 3;
  const seen = [];

  for (let; seen.length < 2; ) seen.push(let);

  expect(seen).toEqual([3, 3]);
});

test("let before a semicolon on the next line is the init expression", () => {
  var let = 3;
  const seen = [];

  for (let
    ; seen.length < 2; ) seen.push(let);

  expect(seen).toEqual([3, 3]);
});

test("let before an assignment is the variable that is assigned", () => {
  var let = "before";
  const seen = [];

  for (let = 0; let < 2; let++) seen.push(let);

  expect(seen).toEqual([0, 1]);
  expect(let).toBe(2);
});

test("let before an assignment on the next line is the variable that is assigned", () => {
  var let = "before";
  const seen = [];

  for (let
    = 0; let < 2; let++) seen.push(let);

  expect(seen).toEqual([0, 1]);
  expect(let).toBe(2);
});

test("a member of let is the target of a for-in loop", () => {
  var let = {};

  for (let.key in { a: 1 }) {}

  expect(let.key).toBe("a");
});

test("a member of let is assigned in the init expression", () => {
  var let = {};

  for (let.count = 0; let.count < 2; let.count++) {}

  expect(let.count).toBe(2);
});

test("let written with an escape is the target of a for-of loop", () => {
  var let;
  const seen = [];

  for (l\u0065t of [1, 2]) seen.push(let);

  expect(seen).toEqual([1, 2]);
});

test("a member of let written with an escape is the target of a for-of loop", () => {
  var let = {};

  for (l\u0065t.last of [1, 2]) {}

  expect(let.last).toBe(2);
});

test("let in parentheses is the target of a for-of loop", () => {
  var let;
  const seen = [];

  for ((let) of [1, 2]) seen.push(let);

  expect(seen).toEqual([1, 2]);
});

test("a member of let in parentheses is the target of a for-of loop", () => {
  var let = {};

  for ((let.last) of [1, 2]) {}

  expect(let.last).toBe(2);
});
