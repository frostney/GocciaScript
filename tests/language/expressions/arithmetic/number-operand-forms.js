/*---
description: |
  `+`, `-` and `*` give the same Number (ES2026 §6.1.6.1) whichever form their
  operands are held in: an int32, a double, or one of each, with results that
  leave the int32 range, are -0 or are not finite. Operands that are not
  Numbers go through the ordinary conversions. Every operator runs through
  function parameters, so nothing is folded at compile time.
features: [arithmetic-operators]
---*/

const add = (left, right) => left + right;
const subtract = (left, right) => left - right;
const multiply = (left, right) => left * right;
const addThree = (operand) => operand + 3;
const subtractThree = (operand) => operand - 3;

// [left, right, sum, difference, product]
const numbers = [
  [2, 3, 5, -1, 6],
  [2147483647, 1, 2147483648, 2147483646, 2147483647],
  [-2147483648, 1, -2147483647, -2147483649, -2147483648],
  [-2147483648, -1, -2147483649, -2147483647, 2147483648],
  [2147483647, 2147483647, 4294967294, 0, 4611686014132420609],
  [65536, 65536, 131072, 0, 4294967296],
  [0, -5, -5, 5, -0],
  [-5, 0, -5, -5, -0],
  [0, 0, 0, 0, 0],
  [-0, -0, -0, 0, 0],
  [-0, 0, 0, -0, -0],
  [0.5, 0.25, 0.75, 0.25, 0.125],
  [1, 0.5, 1.5, 0.5, 0.5],
  [0.5, 1, 1.5, -0.5, 0.5],
  [1e308, 1e308, Infinity, 0, Infinity],
  [Infinity, 1, Infinity, Infinity, Infinity],
  [Infinity, Infinity, Infinity, NaN, Infinity],
  [Infinity, 0, Infinity, Infinity, NaN],
  [NaN, 1, NaN, NaN, NaN],
  [1, NaN, NaN, NaN, NaN],
];

test.each(numbers)("%s and %s: +, - and *", (left, right, sum, difference, product) => {
  expect([add(left, right), subtract(left, right), multiply(left, right)]).toEqual([sum, difference, product]);
});

test.each([
  [4, 7],
  [2147483645, 2147483648],
  [0.5, 3.5],
  [NaN, NaN],
  ["a", "a3"],
  [null, 3],
])("%s + 3", (operand, expected) => {
  expect(addThree(operand)).toBe(expected);
});

test.each([
  [4, 1],
  [-2147483646, -2147483649],
  [0.5, -2.5],
  [-Infinity, -Infinity],
  ["7", 4],
])("%s - 3", (operand, expected) => {
  expect(subtractThree(operand)).toBe(expected);
});

test.each([
  ["a string and a Number", add, "a", 1, "a1"],
  ["a Number and a string", add, 1, "a", "1a"],
  ["null and a Number", add, null, 1, 1],
  ["undefined and a Number", add, undefined, 1, NaN],
  ["a boolean and a double", add, true, 0.5, 1.5],
  ["two BigInts", add, 2n, 3n, 5n],
  ["a numeric string less a Number", subtract, "7", 2, 5],
  ["two numeric strings multiplied", multiply, "3", "4", 12],
  ["an object with valueOf multiplied", multiply, { valueOf: () => 6 }, 7, 42],
])("%s", (name, operate, left, right, expected) => {
  expect(operate(left, right)).toBe(expected);
});

test.each([
  ["a BigInt added to a Number", add, 1n, 1],
  ["a Number multiplied by a BigInt", multiply, 1, 1n],
  ["a Number taken from a Symbol", subtract, Symbol("s"), 1],
])("%s throws a TypeError", (name, operate, left, right) => {
  expect(() => operate(left, right)).toThrow(TypeError);
});
