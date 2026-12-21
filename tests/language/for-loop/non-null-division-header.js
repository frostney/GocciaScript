/*---
description: Division after a non-null assertion in a traditional for header in a JavaScript file
features: [compat-traditional-for-loop, types-as-comments]
---*/

describe("non-null division in a JavaScript traditional for header", () => {
  test("division after a non-null assertion in a traditional for initializer", () => {
    const o = { n: 8 };
    let i = 0;
    for (i = o.n! / 2; i < 5; i++) {}

    expect(i).toBe(5);
  });

  test("for-of destructuring pattern before logical not with backslash regex inside a traditional for initializer", () => {
    const s = "a";
    let i = 0;
    let seen = 0;
    for (
      i = (() => {
        for (const { q } of !/\d/.test(s) ? [{ q: 1 }] : [{ q: 2 }]) return q;
        return 0;
      })();
      i < 2;
      i++
    ) {
      seen = i;
    }

    expect(seen).toBe(1);
  });
});
