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

test("+, - and * on every pair of number forms", () => {
  for (const [left, right, sum, difference, product] of numbers) {
    expect(add(left, right)).toBe(sum);
    expect(subtract(left, right)).toBe(difference);
    expect(multiply(left, right)).toBe(product);
  }
});

test("a small constant added to or taken from every number form", () => {
  expect(addThree(4)).toBe(7);
  expect(addThree(2147483645)).toBe(2147483648);
  expect(addThree(0.5)).toBe(3.5);
  expect(addThree(NaN)).toBe(NaN);
  expect(subtractThree(4)).toBe(1);
  expect(subtractThree(-2147483646)).toBe(-2147483649);
  expect(subtractThree(0.5)).toBe(-2.5);
  expect(subtractThree(-Infinity)).toBe(-Infinity);
});

test("operands that are not Numbers are converted or refused", () => {
  expect(add("a", 1)).toBe("a1");
  expect(add(1, "a")).toBe("1a");
  expect(add(null, 1)).toBe(1);
  expect(add(undefined, 1)).toBe(NaN);
  expect(add(true, 0.5)).toBe(1.5);
  expect(add(2n, 3n)).toBe(5n);
  expect(addThree("a")).toBe("a3");
  expect(subtract("7", 2)).toBe(5);
  expect(subtractThree("7")).toBe(4);
  expect(multiply("3", "4")).toBe(12);
  expect(multiply({ valueOf: () => 6 }, 7)).toBe(42);
  expect(() => add(1n, 1)).toThrow(TypeError);
  expect(() => multiply(1, 1n)).toThrow(TypeError);
  expect(() => subtract(Symbol("s"), 1)).toThrow(TypeError);
});
