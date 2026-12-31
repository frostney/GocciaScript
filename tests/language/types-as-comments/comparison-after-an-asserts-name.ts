/*---
description: >
  The name after `asserts` in a predicate is a parameter's and takes no type
  arguments, so a `<` after it ends an asserted type and compares (#3856).
features: [types-as-comments]
---*/

describe("a `<` after `asserts x`", () => {
  test("compares after an `as` and a `satisfies` assertion", () => {
    const v = 1 as (x: any) => asserts x < 2;
    const w = 3 satisfies (x: any) => asserts x < 2;
    const u = 1 as (x: any) => asserts x << 2;
    expect([v, w, u]).toEqual([true, false, 4]);
  });

  test("compares in brackets and in a scan ahead", () => {
    const g = (p = 1 as (x: any) => asserts x < 2, q = 3) => [p, q];
    const h = (p = [1 as (x: any) => asserts x < 2 ? 5 : 6]) => p;
    let k: { [a as (x: any) => asserts x < 2]: 1 } = 4;
    expect(g()).toEqual([true, 3]);
    expect(h()).toEqual([5]);
    expect([k, (1 as (x: any) => asserts x < 2)]).toEqual([4, true]);
  });

  test("keeps the type arguments of a type", () => {
    const v = 1 as asserts<2>;
    const w = 2 as (x: any) => asserts x is Map<string, number>;
    const u = 3 as (asserts: any) => asserts is <T>(x: T) => T;
    const t = 4 as ns.asserts<2>;
    expect([v, w, u, t]).toEqual([1, 2, 3, 4]);
  });
});
