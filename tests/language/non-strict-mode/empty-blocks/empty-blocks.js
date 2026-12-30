/*---
description: Empty blocks, which the front end reads without a statement list of their own, behave as ES2026 §14.2 says beside the statements around them
features: [compat-function, compat-label, compat-non-strict-mode, compat-var]
---*/

describe("empty blocks", () => {
  test("a function body of empty blocks runs and returns undefined", () => {
    function onlyEmptyBlocks() {
      {}{}{}
      { {} {} }
    }
    expect(onlyEmptyBlocks()).toBeUndefined();
  });

  test("statements between empty blocks run in order", () => {
    const order = [];
    {} order.push(1); {}
    { {} order.push(2); {} }
    {}
    expect(order).toEqual([1, 2]);
  });

  test("a var in a block among empty blocks is hoisted", () => {
    function hoisting() {
      const before = hoisted;
      {} { {} var hoisted = 6; } {}
      return [before, hoisted];
    }
    expect(hoisting()).toEqual([undefined, 6]);
  });

  test("a function in a block among empty blocks gets its Annex B var", () => {
    function annexB() {
      {} { {} function inner() { return 7; } } {}
      return inner();
    }
    expect(annexB()).toBe(7);
  });

  test("the same name in separate blocks beside empty ones is no error", () => {
    {} let d = 1; { {} let d = 2; expect(d).toBe(2); }
    expect(d).toBe(1);
  });

  test("a labelled empty block runs, and a break out of a labelled block goes on after it", () => {
    const order = [];
    empty: {}
    order.push(1);
    leave: { order.push(2); break leave; }
    order.push(3);
    expect(order).toEqual([1, 2, 3]);
  });
});
