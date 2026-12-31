/*---
description: |
  `<`, `<=`, `>` and `>=` (ES2026 §7.2.12 IsLessThan) give the same answer as a
  value and as a condition, whichever form their operands are held in: an
  int32, a double, or one of each. Operands that are not Numbers go through the
  ordinary conversions. Every operator runs through function parameters, so
  nothing is folded at compile time.
features: [relational-operators]
---*/

const values = [
  (left, right) => left < right,
  (left, right) => left <= right,
  (left, right) => left > right,
  (left, right) => left >= right,
];

const conditions = [
  (left, right) => { if (left < right) { return true; } return false; },
  (left, right) => { if (left <= right) { return true; } return false; },
  (left, right) => { if (left > right) { return true; } return false; },
  (left, right) => { if (left >= right) { return true; } return false; },
];

const less = [true, true, false, false];
const equal = [false, true, false, true];
const greater = [false, false, true, true];
const unordered = [false, false, false, false];

const pairs = [
  [1, 2, less],
  [2, 2, equal],
  [2, 1, greater],
  [-2147483648, 2147483647, less],
  [2147483647, 2147483648, less],
  [0, -0, equal],
  [0.5, 1, less],
  [1, 0.5, greater],
  [0.5, 0.5, equal],
  [Infinity, 1, greater],
  [-Infinity, -1, less],
  [NaN, 1, unordered],
  [1, NaN, unordered],
  [NaN, NaN, unordered],
  ["a", "b", less],
  ["10", "9", less],
  ["10", 9, greater],
  [null, 0, equal],
  [undefined, 0, unordered],
  [true, 1, equal],
  [2n, 1, greater],
  [1, 2n, less],
];

const compareAll = (comparisons, left, right) => comparisons.map((compare) => compare(left, right));

test.each(pairs)("%s and %s compared as a value", (left, right, expected) => {
  expect(compareAll(values, left, right)).toEqual(expected);
});

test.each(pairs)("%s and %s compared as a condition", (left, right, expected) => {
  expect(compareAll(conditions, left, right)).toEqual(expected);
});

test.each(["<", "<=", ">", ">="].map((operator, index) => [operator, index]))("a Symbol before %s throws", (operator, index) => {
  expect(() => values[index](Symbol("s"), 1)).toThrow(TypeError);
  expect(() => conditions[index](Symbol("s"), 1)).toThrow(TypeError);
});
