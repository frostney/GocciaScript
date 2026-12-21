/*---
description: A for-of head that starts with a variable named using and has no binding after it assigns to that variable or to its member; it declares nothing (ES2027 §14.7.5)
features: [for-of]
---*/

describe("a variable named using as a for-of target", () => {
  test("is assigned each value of a variable named of", () => {
    let using;
    const of = [7, 8];
    const seen = [];
    for (using of of) {
      seen.push(using);
    }
    expect(seen).toEqual([7, 8]);
  });

  test("has its member assigned each value", () => {
    const using = {};
    const seen = [];
    for (using.x of [5, 6]) {
      seen.push(using.x);
    }
    expect(seen).toEqual([5, 6]);
  });
});
