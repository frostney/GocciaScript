/*---
description: A "/" after an unparenthesized new expression divides what it constructs
features: [new-expression, RegExp]
---*/

describe("division after an unparenthesized new expression", () => {
  class Ten {
    valueOf() {
      return 10;
    }
  }

  const namespace = { Ten };
  const registry = { boxed: Ten };

  test("divides what a bare new constructs", () => {
    expect(new Ten / 2).toBe(5);
  });

  test("divides after a bare new whose callee is a member access", () => {
    expect(new namespace.Ten / 2).toBe(5);
  });

  test("divides after a bare new whose callee is a computed member access", () => {
    expect(new registry["boxed"] / 2).toBe(5);
  });

  test("divides after a unary plus applied to a bare new", () => {
    expect(+new Ten / 2).toBe(5);
  });

  test("chains divisions after a bare new", () => {
    expect(new Ten / 2 / 5).toBe(1);
  });

  test("divides after a bare new inside a call argument", () => {
    expect(Math.round(new Ten / 3)).toBe(3);
  });

  test("leaves a later division on the same line a division", () => {
    // A regular expression literal stays on one line (ES2026 section 12.9.5),
    // so a "/" mis-read as its opener closes at the next "/" on this line and
    // the error lands there, not at the division that caused it.
    // prettier-ignore
    const first = +new Ten / 2; const second = 8 / 2;

    expect([first, second]).toEqual([5, 4]);
  });

  test("divides after a bare new at the start of the next line", () => {
    // No automatic semicolon is inserted: the "/" continues the expression.
    const quotient =
      new Ten
      / 2;

    expect(quotient).toBe(5);
  });

  test("divides after a new expression with an argument list", () => {
    expect(new Ten() / 2).toBe(5);
  });

  test("divides after a parenthesized new expression", () => {
    expect((new Ten) / 2).toBe(5);
  });

  test("reads a regular expression literal as the callee of a new expression", () => {
    const pattern = new /ab/.constructor("c");

    expect(pattern.source).toBe("c");
  });

  test("reads a regular expression literal after a bare new expression in a list", () => {
    const parts = [new Ten, /ab/.source];

    expect(parts[1]).toBe("ab");
  });

  test("divides after a bare new with a tagged template callee", () => {
    const tag = () => Ten;

    expect(new tag`x` / 2).toBe(5);
  });

  test("divides after a bare new whose callee is a class expression", () => {
    expect(new class { valueOf() { return 10; } } / 2).toBe(5);
  });

  test("divides after a bare new in an arrow parameter default", () => {
    const half = (quotient = new Ten / 2) => quotient;

    expect(half()).toBe(5);
  });

  test("divides after a bare new in a class field initializer", () => {
    class Holder {
      static share = new Ten / 2;
      own = new Ten / 5;
    }

    expect([Holder.share, new Holder().own]).toEqual([5, 2]);
  });

  test("divides after a bare new in an object literal, an array literal and a template", () => {
    expect([{ q: new Ten / 2 }.q, [new Ten / 5][0], `${new Ten / 4}`]).toEqual([5, 2, "2.5"]);
  });
});
