/*---
description: A for-of loop runs when a contextual keyword names its binding or its target (ES2026 §14.7.5, ES2027 §14.7.5 for using). Every test is a guard: these loops ran before a for head that goes wrong after using or async was reported at that token (#3067), and the file holds in place that the names themselves are still read as names
features: [for-of, explicit-resource-management]
---*/

describe("a for-of head whose name is a contextual keyword", () => {
  test("declares a const binding named using", () => {
    const seen = [];
    for (const using of [1, 2]) seen.push(using);
    expect(seen).toEqual([1, 2]);
  });

  test("declares a const binding named async", () => {
    const seen = [];
    for (const async of [3, 4]) seen.push(async);
    expect(seen).toEqual([3, 4]);
  });

  test("declares a const binding named of", () => {
    const seen = [];
    for (const of of [5, 6]) seen.push(of);
    expect(seen).toEqual([5, 6]);
  });

  test("declares a using binding named async", () => {
    const seen = [];
    for (using async of [null, undefined]) seen.push(async);
    expect(seen).toEqual([null, undefined]);
  });

  test("declares a using binding named using", () => {
    const seen = [];
    for (using using of [null]) seen.push(using);
    expect(seen).toEqual([null]);
  });

  test("assigns to a member of a variable named async", () => {
    const async = {};
    const seen = [];
    for (async.x of [7, 8]) seen.push(async.x);
    expect(seen).toEqual([7, 8]);
  });

  test("assigns to a variable named of", () => {
    let of;
    const seen = [];
    for (of of [9]) seen.push(of);
    expect(seen).toEqual([9]);
  });
});
