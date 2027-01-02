/*---
description: Non-strict code may bind let in a var pattern, and reads a parenthesized let without an arrow as a value
features: [compat-non-strict-mode, compat-var, destructuring]
---*/

test("let in parentheses without an arrow is a value", () => {
  var let = 6;
  expect((let)).toBe(6);
  expect((let, let) / 2).toBe(3);
  expect((let) / 2).toBe(3);
  expect(true ? (let) : 1).toBe(6);
});

test("let names a var binding in a pattern", () => {
  const read = (source) => {
    var { let } = source;
    var [first] = [let];
    return first;
  };
  const loop = (items) => {
    const seen = [];
    for (var [let] of items) seen.push(let);
    return seen;
  };
  expect(read({ let: 1 })).toBe(1);
  expect(loop([[1], [2]])).toEqual([1, 2]);
});
