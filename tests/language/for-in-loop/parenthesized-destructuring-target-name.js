/*---
description: Parenthesized destructuring targets in a for-in head do not infer names for anonymous defaults
features: [compat-for-in-loop, destructuring, Function.name]
---*/

describe("parenthesized destructuring targets in a for-in head", () => {
  test("parenthesized target leaves default unnamed", () => {
    let first;
    let restFn;
    for ([first, (restFn) = () => {}] in { k: 1 }) {}

    expect(first).toBe("k");
    expect(restFn.name).toBe("");
  });

  test("unparenthesized target still infers default name", () => {
    let first;
    let restFn;
    for ([first, restFn = () => {}] in { k: 1 }) {}

    expect(first).toBe("k");
    expect(restFn.name).toBe("restFn");
  });
});
