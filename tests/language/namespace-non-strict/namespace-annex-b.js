/*---
description: In non-strict code a block function gets no var binding over a namespace's export or a namespace's name (B.3.2)
features: [namespace-declaration]
---*/

test("a block function named like an export leaves the export to the namespace's object", () => {
  const run = () => {
    namespace N {
      export let x = 1;
      {
        function x() {}
      }
      export const seen = typeof x;
    }
    return [N.seen, N.x, Object.keys(N)];
  };
  expect(run()).toEqual(["number", 1, ["x", "seen"]]);
});

test("a block function named like a namespace leaves the namespace's binding lexical", () => {
  const run = () => {
    let before;
    try {
      before = typeof N;
    } catch (error) {
      before = error.constructor.name;
    }
    {
      function N() {}
    }
    namespace N {
      export const x = 1;
    }
    return [before, typeof N, N.x];
  };
  expect(run()).toEqual(["ReferenceError", "object", 1]);
});
