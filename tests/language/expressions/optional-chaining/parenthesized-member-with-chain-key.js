/*---
description: A parenthesized member whose computed key is an optional chain is an ordinary member
features: [optional-chaining]
---*/

describe("a parenthesized member whose key is an optional chain", () => {
  const names = { key: "a" };

  test("can be assigned", () => {
    const o = { a: 1 };
    (o[names?.key]) = 2;
    expect(o.a).toBe(2);
  });

  test("can be assigned with an operator", () => {
    const o = { a: 1 };
    (o[names?.key]) += 2;
    expect(o.a).toBe(3);
  });

  test("can be incremented", () => {
    const o = { a: 1 };
    (o[names?.key])++;
    expect(o.a).toBe(2);
  });

  test("can be assigned while it is nullish", () => {
    const o = { a: null };
    (o[names?.key]) ??= 4;
    (o[names?.key]) ??= 5;
    expect(o.a).toBe(4);
  });

  test("can be the target of a for...of loop", () => {
    const o = { a: 1 };
    for ((o[names?.key]) of [6, 7]) {}
    expect(o.a).toBe(7);
  });

  test("can be an array destructuring target", () => {
    const o = { a: 1 };
    [(o[names?.key])] = [5];
    expect(o.a).toBe(5);
  });

  test("can be an object destructuring target", () => {
    const o = { a: 1 };
    ({ x: (o[names?.key]) } = { x: 5 });
    expect(o.a).toBe(5);
  });

  test("can be deleted", () => {
    const o = { a: 1 };
    expect(delete (o[names?.key])).toBe(true);
    expect("a" in o).toBe(false);
  });
});
