/*---
description: Number.parseFloat function works correctly
features: [Number.parseFloat]
---*/

describe("Number.parseFloat", () => {
  test("parses float strings", () => {
    expect(Number.parseFloat("3.14")).toBe(3.14);
    expect(Number.parseFloat("123.45")).toBe(123.45);
    expect(Number.parseFloat("0.5")).toBe(0.5);
    expect(Number.parseFloat("-2.7")).toBe(-2.7);
  });

  test("parses integer strings as floats", () => {
    expect(Number.parseFloat("123")).toBe(123);
    expect(Number.parseFloat("42")).toBe(42);
  });

  test("stops at non-numeric characters", () => {
    expect(Number.parseFloat("3.14abc")).toBe(3.14);
    expect(Number.parseFloat("123.45abc")).toBe(123.45);
  });

  test("returns NaN for non-parseable strings", () => {
    expect(Number.isNaN(Number.parseFloat("abc"))).toBe(true);
  });

  test("parses Infinity", () => {
    expect(Number.parseFloat("Infinity")).toBe(Infinity);
    expect(Number.parseFloat("+Infinity")).toBe(Infinity);
    expect(Number.parseFloat("-Infinity")).toBe(-Infinity);
    expect(Number.parseFloat("  Infinity  ")).toBe(Infinity);
  });

  test("rounds the longest decimal prefix directly to binary64", () => {
    expect(Number.parseFloat("0.30000000000000004tail")).toBe(0.1 + 0.2);
    expect(Number.parseFloat("9007199254740993tail")).toBe(9007199254740992);
    expect(Number.parseFloat("2.4703282292062327e-324tail")).toBe(0);
    expect(Number.parseFloat("2.4703282292062328e-324tail")).toBe(Number.MIN_VALUE);
    expect(Number.parseFloat("1.7976931348623158e308tail")).toBe(Number.MAX_VALUE);
    expect(Number.parseFloat("1.7976931348623159e308tail")).toBe(Infinity);
  });

  test("rounds the smallest subnormal midpoint prefix accurately", () => {
    const minMidDigits = (5n ** 1075n).toString();
    const minMid = minMidDigits[0] + "." + minMidDigits.slice(1);
    expect(Number.parseFloat(minMid + "0".repeat(1000) + "e-324tail")).toBe(0);
    expect(Number.parseFloat(minMid + "0".repeat(1000) + "1e-324tail")).toBe(Number.MIN_VALUE);
  });

  test("rounds the overflow midpoint prefix around Number.MAX_VALUE", () => {
    const overflowMid = (((1n << 54n) - 1n) * (1n << 970n)).toString();
    const overflowBelow = ((((1n << 54n) - 1n) * (1n << 970n)) - 1n).toString();
    expect(Number.parseFloat(overflowMid + "." + "0".repeat(1000) + "tail")).toBe(Infinity);
    expect(Number.parseFloat(overflowBelow + "." + "9".repeat(1000) + "tail")).toBe(Number.MAX_VALUE);
  });

  test("parses long fractional and negative-exponent decimal prefixes", () => {
    expect(Number.parseFloat("0." + "1".repeat(50000) + "tail")).toBe(1 / 9);
    expect(Number.parseFloat("1".repeat(50000) + "e-50000tail")).toBe(1 / 9);
  });

  test("parses decimal prefixes whose exponent past 1,000,000 is cancelled by zeros", () => {
    const millionOneZeros = "0".repeat(1000001);
    expect(Number.parseFloat("0." + millionOneZeros + "1e1000001tail")).toBe(0.1);
    expect(Number.parseFloat("1" + millionOneZeros + "e-1000001tail")).toBe(1);
  });

  test("a decimal prefix whose exponent has no digits to cancel it gives Infinity or zero, with the sign kept", () => {
    expect(Number.parseFloat("1e100000000000000000000tail")).toBe(Infinity);
    expect(Object.is(Number.parseFloat("-1e-100000000000000000000tail"), -0)).toBe(true);
  });

  test("parses long leading whitespace and zeros across poll boundaries", () => {
    expect(Number.parseFloat(" ".repeat(20000) + "0".repeat(20000) + "1.5tail")).toBe(1.5);
    expect(Number.parseFloat(" ".repeat(20000) + "-Infinitytail")).toBe(-Infinity);
  });
});
