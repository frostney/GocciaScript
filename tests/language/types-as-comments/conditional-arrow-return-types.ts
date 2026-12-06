/*---
description: Arrow functions with return type annotations still parse inside conditional branches once the conditional's ':' disambiguates them from a parenthesized consequent
features: [types-as-comments, conditional, arrow-function, regexp]
---*/

// #1533 made a `(params) : Type =>` head inside a conditional's consequent an
// arrow only when its body is followed by the conditional's ':', which is the
// rule TypeScript's parser uses (allowReturnTypeInArrowFunction). These shapes
// take the arrow reading and must keep working.

describe("return-typed arrows in conditional branches", () => {
  test("return-typed arrow consequent with an arrow alternate", () => {
    const pick = (c: number) => (c ? (x: number): number => x : (y: number) => -y);

    expect(pick(1)(4)).toBe(4);
    expect(pick(0)(4)).toBe(-4);
  });

  test("return types in both branches", () => {
    const pick = (c: number) =>
      c ? (x: number): number => x : (y: number): string => "s" + y;

    expect(pick(1)(4)).toBe(4);
    expect(pick(0)(4)).toBe("s4");
  });

  test("object return type with a parenthesized object body", () => {
    const pick = (c: number) =>
      c ? (x: number): { k: number } => ({ k: x }) : (y: number) => null;

    expect(pick(1)(2)).toEqual({ k: 2 });
    expect(pick(0)(2)).toBe(null);
  });

  test("block body with a return type", () => {
    const pick = (c: number) =>
      c ? (x: number): number => { return x; } : (y: number) => y;

    expect(pick(1)(8)).toBe(8);
  });

  test("async arrow with a return type", async () => {
    const pick = (c: number) => (c ? async (x: number): Promise<number> => x : 0);

    expect(await pick(1)(3)).toBe(3);
    expect(pick(0)).toBe(0);
  });

  test("default and destructured parameters with a return type", () => {
    const pick = (c: number) =>
      c ? (x = 1, { y }: { y: number } = { y: 2 }): number => x + y : 0;

    expect(pick(1)()).toBe(3);
  });

  test("generic arrows in both branches", () => {
    const identity = <T,>(x: T) => x;
    const pick = (c: number) => (c ? <T,>(x: T): T => x : <U,>(y: U) => y);

    expect(identity(1)).toBe(1);
    expect(pick(1)(2)).toBe(2);
    expect(pick(0)("u")).toBe("u");
  });

  test("return-typed arrow in a nested consequent", () => {
    const pick = (a: number, b: number) =>
      a ? b ? (x: number): number => x : (y: number) => 0 : (z: number) => 1;

    expect(pick(1, 1)(6)).toBe(6);
    expect(pick(1, 0)(6)).toBe(0);
    expect(pick(0, 1)(6)).toBe(1);
  });

  test("return-typed arrows nested in arguments, elements and templates", () => {
    const apply = (cb: (v: number) => number): number => cb(5);
    const c = 1;

    expect(c ? apply((x: number): number => x) : 0).toBe(5);
    expect(c ? [(y: number): number => y][0](2) : 0).toBe(2);
    expect(c ? `${((z: number): number => z)(3)}` : "").toBe("3");
  });

  test("return-typed arrow in the alternate", () => {
    const pick = (c: number) => (c ? 0 : (x: number): number => x);

    expect(pick(0)(5)).toBe(5);
  });
});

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

  test("line break before a shift compound assignment in a nested conditional alternate", () => {
    let p = 1;
    const pick = (a: number, b: number) =>
      a
        ? b
          ? (x: number): number => x
          : p
            <<= 2
        : 0;

    expect(pick(1, 0)).toBe(4);
    expect(p).toBe(4);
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
