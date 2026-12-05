/*---
description: A binary operator after an as or satisfies assertion applies to the asserted value, and the type ends where TypeScript ends it
features: [types-as-comments]
---*/

class Shape {}

describe("a comparison after an as assertion", () => {
  test("'>='", () => {
    const v = 3;

    expect(v as number >= 2).toBe(true);
    expect(v as number >= 4).toBe(false);
  });

  test("'>'", () => {
    const v = 3;

    expect(v as number > 2).toBe(true);
    expect(v as number > 3).toBe(false);
  });

  test("'<='", () => {
    const v = 3;

    expect(v as number <= 3).toBe(true);
    expect(v as number <= 2).toBe(false);
  });

  test("'<' after a predefined type", () => {
    const v = 3;

    expect(v as number < 5).toBe(true);
    expect(v as number < 3).toBe(false);
  });

  test("'<' after an array type", () => {
    const v = 3;

    expect(v as number[] < 5).toBe(true);
  });

  test("'<' after a literal type", () => {
    const v = 3;

    expect(v as 3 < 5).toBe(true);
  });

  test("'<' after an object type", () => {
    const v = 3;

    expect(v as { a: number } < 5).toBe(true);
  });

  test("'<' after a closed type argument list", () => {
    const v = 3;

    expect(v as Array<number> < 5).toBe(true);
  });

  test("'>' after a closed type argument list", () => {
    const v = 3;

    expect(v as Array<Array<number>> > 2).toBe(true);
  });

  test("'>' after a function type", () => {
    const v = 3;

    expect(v as (() => number) > 2).toBe(true);
  });

  test("a chain of comparisons", () => {
    const v = 3;
    const u = 5;

    expect(v as number < u > (1)).toBe(false);
  });

  test("instanceof", () => {
    const shape = new Shape();

    expect(shape as object instanceof Shape).toBe(true);
    expect({} as object instanceof Shape).toBe(false);
  });

  test("in", () => {
    const key = "a";

    expect(key as string in { a: 1 }).toBe(true);
    expect(key as string in { b: 1 }).toBe(false);
  });

  test("an assertion on each side", () => {
    const v = 3;
    const a = 1;

    expect(v as number >= a as number).toBe(true);
  });
});

describe("a shift after an as assertion", () => {
  test("'<<' after a predefined type", () => {
    const v = 3;

    expect(v as number << 1).toBe(6);
  });

  test("'<<' after a closed type argument list", () => {
    const v = 3;

    expect(v as Array<number> << 1).toBe(6);
  });

  test("'>>'", () => {
    const v = 3;

    expect(v as number >> 1).toBe(1);
  });

  test("'>>>'", () => {
    const v = -16;

    expect(v as number >>> 28).toBe(15);
  });
});

describe("arithmetic after an as assertion", () => {
  test("'+'", () => {
    const v = 3;

    expect(v as number + 1).toBe(4);
  });

  test("'-'", () => {
    const v = 3;

    expect(v as number - 1).toBe(2);
  });

  test("'*'", () => {
    const v = 3;

    expect(v as number * 2).toBe(6);
  });

  test("'/' is a division, not the start of a regular expression", () => {
    const v = 8;

    expect(v as number / 2 / 2).toBe(2);
  });

  test("'%'", () => {
    const v = 3;

    expect(v as number % 2).toBe(1);
  });

  test("'**' is right-associative", () => {
    const v = 3;

    expect(v as number ** 2 ** 2).toBe(81);
  });

  test("'^'", () => {
    const v = 3;

    expect(v as number ^ 1).toBe(2);
  });

  test("after as const", () => {
    const v = 3;

    expect(v as const + 1).toBe(4);
  });

  test("a unary operand", () => {
    const v = 3;

    expect(-v as number + 1).toBe(-2);
  });
});

describe("precedence around an as assertion", () => {
  test("a tighter operator on the right binds first", () => {
    const v = 3;

    expect(v as number + 1 * 2).toBe(5);
  });

  test("operators after the assertion associate to the left", () => {
    const v = 3;

    expect(v as number * 2 + 1).toBe(7);
  });

  test("the assertion takes the whole additive expression on its left", () => {
    const v = 3;

    expect(1 + v as number * 2).toBe(8);
  });

  test("the assertion takes the whole comparison on its left", () => {
    const v = 3;
    const a = 1;

    expect(a < v as number + 1).toBe(2);
  });

  test("the right side of an equality", () => {
    const v = 3;
    const a = 4;

    expect(a === v as number + 1).toBe(true);
  });

  test("an equality after the operators", () => {
    const v = 3;

    expect(v as number + 1 === 4).toBe(true);
  });

  test("a second assertion after the operators", () => {
    const v = 3;

    expect(v as number + 1 as number * 2).toBe(8);
  });

  test("operators after a chain of assertions", () => {
    const v = 3;

    expect(v as unknown as number + 1).toBe(4);
  });

  test("a conditional after the operators", () => {
    const v = 3;

    expect(v as number > 2 ? "yes" : "no").toBe("yes");
  });

  test("a logical operator between two asserted comparisons", () => {
    const v = 3;

    expect(v as number > 2 && v as number < 5).toBe(true);
  });
});

describe("operators after a satisfies assertion", () => {
  test("a comparison", () => {
    const v = 3;

    expect(v satisfies number >= 2).toBe(true);
  });

  test("'<' after a predefined type", () => {
    const v = 3;

    expect(v satisfies number < 5).toBe(true);
  });

  test("arithmetic", () => {
    const v = 3;

    expect(v satisfies number + 1).toBe(4);
  });

  test("after an as assertion and its operators", () => {
    const v = 3;

    expect(v as number * 2 satisfies number + 1).toBe(7);
  });
});

describe("a type that goes on after an as assertion", () => {
  test("a union", () => {
    const v = 3;

    expect(v as number | 1).toBe(3);
  });

  test("an intersection", () => {
    const v = 3;

    expect(v as number & 1).toBe(3);
  });

  test("type arguments after a type name", () => {
    const xs = [1, 2];

    expect((xs as Array<number>).length).toBe(2);
  });

  test("a generic function type as a type argument", () => {
    const id = <T,>(x: T): T => x;
    const fs = [id] as Array<<T>(x: T) => T>;

    expect(fs.length).toBe(1);
  });

  test("a generic function type as a nested type argument", () => {
    const id = <T,>(x: T): T => x;
    const byName = new Map([["id", [id]]]) as Map<string, Array<<T>(x: T) => T>>;

    expect(byName.size).toBe(1);
  });

  test("a conditional type", () => {
    const v = 3;

    expect(v as number extends string ? 1 : 2).toBe(3);
  });

  test("a conditional type in the false branch of another", () => {
    const v = 3;

    expect(v as number extends string ? 1 : number extends number ? 2 : 4).toBe(3);
  });

  test("a conditional expression after a conditional type", () => {
    const v = 3;

    expect(v as number extends string ? 1 : 2 ? 10 : 20).toBe(10);
  });

  test("a conditional expression after a plain type", () => {
    const v = 3;

    expect(v as number ? 1 : 2).toBe(1);
  });
});
