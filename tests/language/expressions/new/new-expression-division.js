/*---
description: A "/" after an unparenthesized new expression divides what it constructs
features: [RegExp]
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

  test("leaves a later division in the same program a division", () => {
    const first = +new Ten / 2;
    const second = 8 / 2;

    expect([first, second]).toEqual([5, 4]);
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
});
