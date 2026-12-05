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

  test("'<' on the line after a type name", () => {
    const v = 3;
    const under = v as Shape
      < 5;

    expect(under).toBe(true);
  });

  test("'<' on the line after a type query's name", () => {
    const v = 3;
    const under = v as typeof Shape
      < 5;

    expect(under).toBe(true);
  });

  test("'>' after a closed type argument list", () => {
    const v = 3;

    expect(v as Array<Array<number>> > 2).toBe(true);
  });

  test("'>=' written against a type argument list's '>'", () => {
    const v = 3;

    expect(v as Array<number>>= 2).toBe(true);
    expect(v as Array<number>>= 4).toBe(false);
  });

  test("'>' written against a type argument list's '>'", () => {
    const v = 3;

    expect(v as Array<number>> 2).toBe(true);
  });

  test("'>=' written against the '>>' of nested type argument lists", () => {
    const v = 3;

    expect(v as Array<Array<number>>>= 2).toBe(true);
  });

  test("'>' written against a type argument list's '>' in an arrow function's parameter default", () => {
    const v = 3;
    const over = (x = v as Array<number>> 2) => x;

    expect(over()).toBe(true);
  });

  test("'>=' written against a type argument list's '>' after a parenthesised consequent", () => {
    // `(v) : v as Array<number>>= 2` reads as an arrow's parameter list and
    // return type until no '=>' follows.
    const v = 3;
    const pick = (flag: boolean) => flag ? (v) : v as Array<number>>= 2;

    expect(pick(true)).toBe(3);
    expect(pick(false)).toBe(true);
  });

  test("'>' after a function type", () => {
    const v = 3;

    expect(v as (() => number) > 2).toBe(true);
  });

  test("a chain of comparisons", () => {
    const v = 3;
    const u = 5;

    expect(v as number < u > (0)).toBe(true);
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

  test("'<<' after a type query's name", () => {
    const v = 3;

    expect(v as typeof Shape << 2).toBe(12);
  });

  test("'<<' after a member in a type query", () => {
    const v = 3;

    expect(v as typeof Shape.name << 2).toBe(12);
  });

  test("'<<' on the line after a type name", () => {
    const v = 3;
    const doubled = v as Shape
      << 1;

    expect(doubled).toBe(6);
  });

  test("'>>'", () => {
    const v = 3;

    expect(v as number >> 1).toBe(1);
  });

  test("'>>>'", () => {
    const v = -16;

    expect(v as number >>> 28).toBe(15);
  });

  test("'>>' written against a type argument list's '>'", () => {
    const v = 3;

    expect(v as Array<number>>> 1).toBe(1);
  });

  test("'>>>' written against a type argument list's '>'", () => {
    const v = -16;

    expect(v as Array<number>>>> 28).toBe(15);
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

    expect(v as number ** 2 ** 3).toBe(6561);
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

  test("'<' on the line after a type name", () => {
    const v = 3;
    const under = v satisfies Shape
      < 5;

    expect(under).toBe(true);
  });

  test("'<<' after a type query's name", () => {
    const v = 3;

    expect(v satisfies typeof Shape << 2).toBe(12);
  });

  test("arithmetic", () => {
    const v = 3;

    expect(v satisfies number + 1).toBe(4);
  });

  test("'>=' written against a type argument list's '>'", () => {
    const v = 3;

    expect(v satisfies Array<number>>= 2).toBe(true);
  });

  test("after an as assertion and its operators", () => {
    const v = 3;

    expect(v as number * 2 satisfies number + 1).toBe(7);
  });

  test("a member named extends before a conditional expression", () => {
    expect(0 satisfies shapes.extends ? 1 : 2).toBe(2);
  });

  test("a negative literal as a union member", () => {
    const v = 3;

    expect(v satisfies number | -1).toBe(3);
  });

  test("subtraction after a member named like a type operator", () => {
    const shapes = { keyof: 0 };

    expect(0 satisfies typeof shapes.keyof - 1).toBe(-1);
  });

  test("type arguments after a type query of a binding named like a predefined type", () => {
    const number = <T,>(x: T): T => x;
    const same = number satisfies typeof number<string>;

    expect(same("ok")).toBe("ok");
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

  test("type arguments after a type named intrinsic", () => {
    const v = 3;

    expect(v as intrinsic<number>).toBe(3);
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

  test("a member named extends before a conditional expression", () => {
    expect(0 as shapes.extends ? 1 : 2).toBe(2);
  });

  test("an infer constraint inside a conditional type", () => {
    const v = 3;

    expect(v as Shape extends infer U extends number ? U : never ? 10 : 20).toBe(10);
  });

  test("type arguments after an import type", () => {
    expect(3 as import("shapes")<number>).toBe(3);
  });

  test("a comparison after an import type's type arguments", () => {
    expect(3 as import("shapes")<number> < 5).toBe(true);
  });

  test("a negative literal type", () => {
    const v = 3;

    expect(v as -1).toBe(3);
  });

  test("a negative literal as a union member", () => {
    const v = 3;

    expect(v as number | -1).toBe(3);
  });

  test("a negative literal in a conditional type's true branch", () => {
    const v = 3;

    expect(v as number extends number ? -1 : 0).toBe(3);
  });

  test("arithmetic after a negative literal in a conditional type's false branch", () => {
    expect(3 as Shape extends object ? 1 : -2 + 4).toBe(7);
  });

  test("subtraction after a member named like a type operator", () => {
    const shapes = { keyof: 0 };

    expect(0 as typeof shapes.keyof - 1).toBe(-1);
  });

  test("subtraction after a member named is", () => {
    expect(0 as shapes.is - 1).toBe(-1);
  });

  test("addition after a member named in", () => {
    expect(0 as shapes.in + 1).toBe(1);
  });

  test("type arguments after a type query of a binding named like a predefined type", () => {
    const number = <T,>(x: T): T => x;
    const same = number as typeof number<string>;

    expect(same("ok")).toBe("ok");
  });
});
