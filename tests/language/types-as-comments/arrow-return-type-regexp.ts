/*---
description: Regular expression literals, shift/bitwise compound assignments, spread, and keyword property division inside return-typed arrows in conditional consequents
features: [types-as-comments, conditional, arrow-function, regexp]
---*/

describe("return-typed arrows in conditional consequents with regular expressions", () => {
  test("left shift assignment before a regular expression containing a comma", () => {
    let p = 9;
    const pick = (c: number) =>
      c ? (a: number): number => p <<= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(18);
    expect(p).toBe(18);
  });

  test("signed right shift assignment before a regular expression containing a comma", () => {
    let p = -8;
    const pick = (c: number) =>
      c ? (a: number): number => p >>= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(-4);
    expect(p).toBe(-4);
  });

  test("unsigned right shift assignment before a regular expression containing a comma", () => {
    let p = -8;
    const pick = (c: number) =>
      c ? (a: number): number => p >>>= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(2147483644);
    expect(p).toBe(2147483644);
  });

  test("bitwise AND assignment before a regular expression containing a comma", () => {
    let p = 9;
    const pick = (c: number) =>
      c ? (a: number): number => p &= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(1);
    expect(p).toBe(1);
  });

  test("bitwise OR assignment before a regular expression containing a comma", () => {
    let p = 6;
    const pick = (c: number) =>
      c ? (a: number): number => p |= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(7);
    expect(p).toBe(7);
  });

  test("bitwise XOR assignment before a regular expression containing a comma", () => {
    let p = 7;
    const pick = (c: number) =>
      c ? (a: number): number => p ^= /,/.source.length : () => 0;

    expect(pick(1)(0)).toBe(6);
    expect(p).toBe(6);
  });

  test("line break before a shift compound assignment in a return-typed arrow body", () => {
    let p = 9;
    const pick = (c: number) =>
      c
        ? (a: number): number =>
            p
            <<= 1
        : () => 0;

    expect(pick(1)(0)).toBe(18);
    expect(p).toBe(18);
  });

  test("spread before a regular expression containing a comma in a return-typed arrow body", () => {
    const pick = (c: number) =>
      c ? (a: number): string[] => [.../,/.source] : () => [];

    expect(pick(1)(0)).toEqual([","]);
  });

  test("division after a keyword property name in a return-typed arrow body", () => {
    const o = { in: 10 };
    const pick = (c: number) =>
      c ? (a: number): number => o.in / 2 : () => 0;

    expect(pick(1)(0)).toBe(5);
  });

  test("parenthesized consequent before an arrow alternate remains a conditional (guard)", () => {
    const pick = (c: number, a: number) => (c ? (a) : (b: number) => b + 1);

    expect(pick(1, 5)).toBe(5);
    expect(pick(0, 5)(2)).toBe(3);
  });
});
