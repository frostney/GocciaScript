/*---
description: An operator after a new expression's type arguments, which TypeScript source takes as TypeScript does
features: [types-as-comments, new-expression]
---*/

describe("a new expression with type arguments and no argument list", () => {
  class Box<T> {
    label?: T;

    valueOf(): number {
      return 10;
    }
  }

  test("a / without spaces divides what it constructs", () => {
    // prettier-ignore
    expect(new Box<number>/2).toBe(5);
  });

  test("divisions chain", () => {
    // Read as a regular expression, the first / would close at the second
    expect(new Box<number> / 2 / 5).toBe(1);
  });

  test("a / divides after a list that closes with >>", () => {
    expect(new Box<Box<number>> / 2).toBe(5);
  });

  test("a / divides after a template literal type", () => {
    expect(new Box<`a${string}`> / 2).toBe(5);
  });

  test("a / divides inside a long comparison that follows another new expression", () => {
    // The list after the first new does not close, so what its reading
    // learnt about the lists inside it decides the second one.
    // prettier-ignore
    const result = new Box < (new Box<number> / 2 / 5, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16);

    expect(result).toBe(true);
  });

  test("a / divides after a mapped type", () => {
    expect(new Box<{ [K in "a" | "b"]: number }> / 2).toBe(5);
  });

  test("* multiplies it", () => {
    expect(new Box<number> * 2).toBe(20);
  });

  test("% takes its remainder", () => {
    expect(new Box<number> % 4).toBe(2);
  });

  test("** raises it to a power", () => {
    expect(new Box<number> ** 2).toBe(100);
  });

  test("& applies to it", () => {
    expect(new Box<number> & 2).toBe(2);
  });

  test("| applies to it", () => {
    expect(new Box<number> | 1).toBe(11);
  });

  test("^ applies to it", () => {
    expect(new Box<number> ^ 2).toBe(8);
  });

  test("<< shifts it", () => {
    expect(new Box<number> << 1).toBe(20);
  });

  test("<= compares it", () => {
    expect(new Box<number> <= 10).toBe(true);
  });

  test("=== compares it", () => {
    expect(new Box<number> === new Box<number>).toBe(false);
  });

  test("!== compares it", () => {
    expect(new Box<number> !== new Box<number>).toBe(true);
  });

  test("&& takes it as its left operand", () => {
    expect(new Box<number> && 1).toBe(1);
  });

  test("|| takes it as its left operand", () => {
    expect(new Box<number> || 1).toBeInstanceOf(Box);
  });

  test("?? takes it as its left operand", () => {
    expect(new Box<number> ?? 1).toBeInstanceOf(Box);
  });

  test("instanceof tests it", () => {
    expect(new Box<number> instanceof Box).toBe(true);
  });

  test("in looks its name up in an object", () => {
    expect(new Box<number> in { "[object Object]": 1 }).toBe(true);
  });

  test("? tests it", () => {
    expect(new Box<number> ? 1 : 2).toBe(1);
  });

  test(": ends it as a conditional expression's second operand", () => {
    expect(true ? new Box<number> : 2).toBeInstanceOf(Box);
  });

  test("as asserts its type", () => {
    expect(new Box<number> as unknown).toBeInstanceOf(Box);
  });

  test("satisfies checks its type", () => {
    expect(new Box<number> satisfies Box<number>).toBeInstanceOf(Box);
  });

  test("a / on the next line still divides", () => {
    // prettier-ignore
    const quotient = new Box<number>
      / 2;

    expect(quotient).toBe(5);
  });

  test("a number after the > leaves two comparisons", () => {
    const high = 10;

    expect(new Box < high > 0).toBe(false);
  });

  test("a minus sign after the > leaves two comparisons", () => {
    const high = 10;

    expect(new Box < high > -1).toBe(true);
  });

  test("a plus sign after the > leaves two comparisons", () => {
    const high = 10;

    expect(new Box < high > +0).toBe(false);
  });

  test("a name after the > leaves two comparisons", () => {
    const high = 10;

    expect(new Box < high > high).toBe(false);
  });

  test("an operand after the > leaves two comparisons", () => {
    const high = 10;

    expect(new Box < high > !high).toBe(false);
  });

  test("a minus sign on the next line leaves two comparisons", () => {
    const high = 10;

    // prettier-ignore
    const result = new Box < high >
      -1;

    expect(result).toBe(true);
  });

  test("a division in parentheses leaves two comparisons", () => {
    const low = -1;

    expect(new Box < (new Box<number> / 2) > (low)).toBe(true);
  });

  test("two divisions in parentheses leave two comparisons", () => {
    const high = 40;
    const low = -1;

    // Not a list that holds the regular expression / 2 /
    expect(new Box < (high / 2 / 1) > (low)).toBe(true);
  });
});

describe("a comparison that looks like a call's type arguments", () => {
  test("a regular expression after the > stays one", () => {
    const high = 10;

    expect(5 < high > /x/.test("y")).toBe(true);
    expect(high < high > /x/.test("y")).toBe(false);
  });

  test("two divisions in parentheses leave two comparisons", () => {
    const high = 40;
    const low = -1;

    expect(high < (high / 2 / 1) > (low)).toBe(true);
  });
});
