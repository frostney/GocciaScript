/*---
description: A generic function type as the first type argument in the type of a var declaration
features: [types-as-comments, compat-var]
---*/

describe("a generic function type as the first type argument of a var's type", () => {
  test("a var declaration", () => {
    var fns: Array<<T>(x: T) => T> = [(x) => x];

    expect(fns[0](3)).toBe(3);
  });

  test("a var declaration without an initializer", () => {
    var fns: Array<<T>(x: T) => T>;
    fns = [];

    expect(fns.length).toBe(0);
  });

  test("a nested list directly before the '='", () => {
    var byName: Map<string, Array<<T>(x: T) => T>>= new Map();

    expect(byName.size).toBe(0);
  });
});
