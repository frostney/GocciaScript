/*---
description: Shorthand properties with default values named async, get, or set in for...in assignment targets (ES2026 §13.2.5, §13.15.5, §14.7.5)
features: [compat-for-in-loop, destructuring]
---*/

describe("shorthand defaults named async, get, or set in for...in assignment targets", () => {
  test("shorthand default named async in a for...in assignment target", () => {
    let async;
    const seen = [];
    for ({ async = 7 } in { a: 1, b: 2 }) {
      seen.push(async);
    }
    expect(seen).toEqual([7, 7]);
  });

  test("shorthand default named get in a for...in assignment target", () => {
    let get;
    const seen = [];
    for ({ get = 8 } in { a: 1, b: 2 }) {
      seen.push(get);
    }
    expect(seen).toEqual([8, 8]);
  });

  test("shorthand default named set in a for...in assignment target", () => {
    let set;
    const seen = [];
    for ({ set = 9 } in { a: 1, b: 2 }) {
      seen.push(set);
    }
    expect(seen).toEqual([9, 9]);
  });
});
