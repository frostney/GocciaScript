/*---
description: A < after a conditional's colon compares, so an async arrow function after the next comma keeps its await an operator in a scan ahead of the parse
features: [async-functions, arrow-function, default-parameters, conditional]
---*/

test("an async arrow function declared after a comparison", async () => {
  const f = (p = async () => {
    let s = 1 ? (1) : 1 < 2, g = async (x) => await {} / 2;
    return [s, await g()];
  }) => p;

  expect(await f()()).toEqual([1, NaN]);
});
