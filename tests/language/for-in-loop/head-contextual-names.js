/*---
description: A for-in loop runs when a contextual keyword names its binding or its target (ES2026 §14.7.5). Every test is a guard: these loops ran before a for head that goes wrong after using or async was reported at that token (#3067), and the file holds in place that the names themselves are still read as names
features: [compat-for-in-loop]
---*/

describe("a for-in head whose name is a contextual keyword", () => {
  test("declares a const binding named using", () => {
    const seen = [];
    for (const using in { a: 1, b: 2 }) seen.push(using);
    expect(seen).toEqual(["a", "b"]);
  });

  test("declares a const binding named async", () => {
    const seen = [];
    for (const async in { c: 1 }) seen.push(async);
    expect(seen).toEqual(["c"]);
  });

  test("declares a const binding named of", () => {
    const seen = [];
    for (const of in { d: 1 }) seen.push(of);
    expect(seen).toEqual(["d"]);
  });

  test("assigns to a variable named async", () => {
    let async;
    const seen = [];
    for (async in { e: 1 }) seen.push(async);
    expect(seen).toEqual(["e"]);
  });

  test("assigns to a variable named of", () => {
    let of;
    const seen = [];
    for (of in { f: 1 }) seen.push(of);
    expect(seen).toEqual(["f"]);
  });
});
