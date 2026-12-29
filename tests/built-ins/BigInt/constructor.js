/*---
description: BigInt() conversion function
features: [bigint]
---*/

test("BigInt from Number", () => {
  expect(BigInt(42)).toBe(42n);
  expect(BigInt(0)).toBe(0n);
  expect(BigInt(-1)).toBe(-1n);
});

test("BigInt from Boolean", () => {
  expect(BigInt(true)).toBe(1n);
  expect(BigInt(false)).toBe(0n);
});

test("BigInt from String", () => {
  expect(BigInt("42")).toBe(42n);
  expect(BigInt("0")).toBe(0n);
});

test("BigInt from BigInt (identity)", () => {
  expect(BigInt(42n)).toBe(42n);
});

test("BigInt from non-integer Number throws", () => {
  expect(() => { BigInt(1.5); }).toThrow();
});

test("BigInt from NaN throws", () => {
  expect(() => { BigInt(NaN); }).toThrow();
});

test("BigInt from Infinity throws", () => {
  expect(() => { BigInt(Infinity); }).toThrow();
});

test("BigInt from non-numeric string throws", () => {
  expect(() => { BigInt("abc"); }).toThrow();
});

test("BigInt from hex string", () => {
  expect(BigInt("0xFF")).toBe(255n);
  expect(BigInt("0x10")).toBe(16n);
});

test("BigInt from binary string", () => {
  expect(BigInt("0b1010")).toBe(10n);
});

test("BigInt from octal string", () => {
  expect(BigInt("0o77")).toBe(63n);
});

test("BigInt from empty string", () => {
  expect(BigInt("")).toBe(0n);
});

test("BigInt from string trims ECMAScript whitespace", () => {
  const whitespace = "\u00A0\u1680\u2000\u2028\u2029\u202F\u205F\u3000\uFEFF";
  expect(BigInt(`${whitespace}42${whitespace}`)).toBe(42n);
  expect(BigInt(whitespace)).toBe(0n);
});

test("BigInt.asIntN", () => {
  expect(BigInt.asIntN(8, 255n)).toBe(-1n);
  expect(BigInt.asIntN(8, 128n)).toBe(-128n);
  expect(BigInt.asIntN(8, 127n)).toBe(127n);
  expect(BigInt.asIntN(8, 0n)).toBe(0n);
  expect(BigInt.asIntN(1, 1n)).toBe(-1n);
});

test("BigInt.asUintN", () => {
  expect(BigInt.asUintN(8, 255n)).toBe(255n);
  expect(BigInt.asUintN(8, 256n)).toBe(0n);
  expect(BigInt.asUintN(8, -1n)).toBe(255n);
  expect(BigInt.asUintN(8, 0n)).toBe(0n);
});

test("BigInt.asIntN/asUintN with invalid bits throws RangeError", () => {
  expect(() => { BigInt.asIntN(-1, 0n); }).toThrow();
  expect(() => { BigInt.asIntN(Infinity, 0n); }).toThrow();
  expect(() => { BigInt.asUintN(-1, 0n); }).toThrow();
});

test("BigInt is not a constructor (21.2.1.1 step 1)", () => {
  expect(() => new BigInt(1)).toThrow(TypeError);
  expect(() => Reflect.construct(BigInt, [1], Object)).toThrow(TypeError);
  expect(BigInt(1)).toBe(1n);
});

test("BigInt parses strings with long whitespace and long leading zeros", () => {
  const ws = " ".repeat(20000);
  expect(BigInt(ws + "0".repeat(20000) + "1" + ws)).toBe(1n);
  expect(BigInt(ws + "0x" + "0".repeat(20000) + "ff" + ws)).toBe(255n);
  expect(BigInt(ws + "-" + "0".repeat(20000))).toBe(0n);
});

test("a string of a few digits has its value and sign, and none with another character", () => {
  for (const digits of ["7", "42", "999999999999", "9999999999999", "99999999999999999999"]) {
    const value = Array.from(digits).reduce((sum, digit) => sum * 10n + BigInt(Number(digit)), 0n);
    expect(BigInt(digits)).toBe(value);
    expect(BigInt("+" + digits)).toBe(value);
    expect(BigInt(" -00" + digits + " ")).toBe(-value);
    expect(() => BigInt(digits + "a")).toThrow(SyntaxError);
    expect(() => BigInt("a" + digits)).toThrow(SyntaxError);
  }
  expect(BigInt("0xffffffffffff")).toBe(281474976710655n);
  expect(BigInt("0XfFfFfFfFfFfFf")).toBe(4503599627370495n);
  expect(BigInt("0b10")).toBe(2n);
  expect(Object.is(Number(BigInt("-0")), 0)).toBe(true);
  expect(() => BigInt("0b2")).toThrow(SyntaxError);
  expect(() => BigInt("0o8")).toThrow(SyntaxError);
  expect(() => BigInt("0x-1")).toThrow(SyntaxError);
  expect(1n < "0x").toBe(false);
});

test("a long string with one character that is no digit is refused", () => {
  const digits = "1".repeat(5000);
  for (const text of [digits + "x", "x" + digits, digits + "." + digits, digits + "e5", digits + " 1", "-0x1", "+", "-",
    "0x" + digits + "g", "0b" + digits + "2", "0o" + digits + "8", digits + "n"])
    expect(() => BigInt(text)).toThrow(SyntaxError);
  expect(1n < digits + "x").toBe(false);
  expect(BigInt(digits) <= digits).toBe(true);
  expect(BigInt(digits) < digits).toBe(false);
});
