/*---
description: A for-in head that starts with a variable named using assigns each property name to it; it declares nothing (ES2027 §14.7.5)
features: [compat-for-in-loop]
---*/

describe("a variable named using as a for-in target", () => {
  test("is assigned each property name of a variable named of", () => {
    let using;
    const of = { a: 1, b: 2 };
    const seen = [];
    for (using in of) {
      seen.push(using);
    }
    expect(seen).toEqual(["a", "b"]);
  });
});
