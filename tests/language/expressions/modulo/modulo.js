/*---
description: Modulo operator with floating-point arithmetic
features: [modulo]
---*/

describe("modulo operator", () => {
  test("basic integer modulo", () => {
    expect(10 % 3).toBe(1);
    expect(7 % 2).toBe(1);
    expect(6 % 3).toBe(0);
  });

  test("floating-point modulo", () => {
    expect(5.5 % 2).toBe(1.5);
    expect(10.5 % 3).toBe(1.5);
    expect(7.5 % 2.5).toBe(0);
  });

  test("large quotients retain the exact binary64 remainder", () => {
    expect(1e308 % 3).toBe(2);

    const remainder = (numerator, denominator) => numerator % denominator;
    expect(remainder(1e308, 3)).toBe(2);
  });

  test("negative operands", () => {
    expect(-10 % 3).toBe(-1);
    expect(10 % -3).toBe(1);
    expect(-10 % -3).toBe(-1);
  });

  test("negative exact-zero remainder preserves negative zero", () => {
    expect(Object.is(-4 % 2, -0)).toBe(true);
    expect(Object.is(-0 % 2, -0)).toBe(true);
    expect(Object.is(4 % 2, 0)).toBe(true);
  });

  test("finite dividend modulo infinity returns the dividend", () => {
    expect(1 % Infinity).toBe(1);
    expect(-1 % Infinity).toBe(-1);
    expect(Object.is(0 % Infinity, 0)).toBe(true);
    expect(Object.is(-0 % Infinity, -0)).toBe(true);
  });

  test("modulo by zero returns NaN", () => {
    expect(Number.isNaN(5 % 0)).toBe(true);
    expect(Number.isNaN(0 % 0)).toBe(true);
  });

  test("compound modulo assignment", () => {
    let x = 10;
    x %= 3;
    expect(x).toBe(1);

    let y = 5.5;
    y %= 2;
    expect(y).toBe(1.5);
  });
});

test("a quotient of any size leaves the exact remainder", () => {
  expect(1e300 % 3.7).toBe(1.765761626199355);
  expect(-8.123e200 % 1.1e-300).toBe(-2.926511966268501e-301);
  expect(1.7976931348623157e308 % 0.1).toBe(0.050000000000000044);
  expect((1e17 + 16) % -7.25).toBe(2);
  expect((12345 * Number.MIN_VALUE) % (7 * Number.MIN_VALUE)).toBe(4 * Number.MIN_VALUE);
});
