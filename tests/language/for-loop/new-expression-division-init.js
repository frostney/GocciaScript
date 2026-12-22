/*---
description: A traditional for-loop head divides what an unparenthesized new expression constructs
features: [traditional-for-loop, new-expression]
---*/

describe("division after an unparenthesized new expression in a for-loop head", () => {
  class Ten {
    valueOf() {
      return 10;
    }
  }

  test("divides in the initializer", () => {
    let rounds = 0;

    for (let i = new Ten / 2; i > 0; i = i - 1) rounds = rounds + 1;

    expect(rounds).toBe(5);
  });

  test("divides in the condition and the update", () => {
    const seen = [];

    for (let i = 0; i < new Ten / 5; i = i + new Ten / 10) seen.push(i);

    expect(seen).toEqual([0, 1]);
  });
});
