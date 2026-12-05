/*---
description: Traditional for-loop header with shift assignment before a regular expression or keyword property division
features: [compat-traditional-for-loop, regexp]
---*/

describe("for-loop header with compound assignment regex and keyword property division", () => {
  test("shift assignment before a regular expression containing an escaped closing parenthesis", () => {
    let p = 9;
    for (p <<= /\)/.source.length; false; ) {}
    expect(p).toBe(36);
  });

  test("division after a keyword property name in a traditional for header", () => {
    const o = { in: 10 };
    let ran = 0;
    for (o.in / 2; ran < 1; ran++) {}
    expect(ran).toBe(1);
  });

  test("array destructuring target still parses as for...of (guard)", () => {
    const seen = [];
    for (const [x] of [[1], [2]]) {
      seen.push(x);
    }
    expect(seen).toEqual([1, 2]);
  });

  test("object destructuring target still parses as for...of (guard)", () => {
    const seen = [];
    for (const { x } of [{ x: 3 }, { x: 4 }]) {
      seen.push(x);
    }
    expect(seen).toEqual([3, 4]);
  });
});
