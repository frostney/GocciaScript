/*---
description: For-loop header scan with a shift assignment before a regular expression, a keyword property division, and for...of assignment targets
features: [compat-traditional-for-loop, regexp]
---*/

describe("for-loop header scan: compound assignment regex, keyword property division and assignment targets", () => {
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

  test("array assignment target still parses as for...of (guard)", () => {
    let x;
    const seen = [];
    for ([x] of [[1], [2]]) {
      seen.push(x);
    }
    expect(seen).toEqual([1, 2]);
  });

  test("array rest assignment target still parses as for...of (guard)", () => {
    let rest;
    const seen = [];
    for ([...rest] of [[1, 2], [3]]) {
      seen.push(rest.length);
    }
    expect(seen).toEqual([2, 1]);
  });

  test("object assignment target still parses as for...of (guard)", () => {
    let x;
    const seen = [];
    for ({ x } of [{ x: 3 }, { x: 4 }]) {
      seen.push(x);
    }
    expect(seen).toEqual([3, 4]);
  });
});
