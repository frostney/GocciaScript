/*---
description: Division after a non-null assertion in a sloppy for-in var initializer under warning recovery
features: [compat-for-in-loop, compat-var, compat-non-strict-mode, types-as-comments, regexp]
---*/

describe("non-null division in a for-in var initializer", () => {
  test("for-in var initializer with non-null division runs", () => {
    const o: { n: number | null } = { n: 8 };
    const keys: string[] = [];
    for (var k = o.n! / 2 in { a: 1 }) {
      keys.push(k);
    }

    expect(keys).toEqual(["a"]);
  });

  test("for-in var initializer with logical not before a semicolon regular expression runs (guard)", () => {
    const keys: string[] = [];
    for (var k = !/;/.test(";") in { a: 1 }) {
      keys.push(k);
    }

    expect(keys).toEqual(["a"]);
  });
});
