/*---
description: Sloppy-mode await takes an operand named let or static
features: [compat-non-strict-mode, compat-function, async-await]
---*/

describe("sloppy-mode await of an operand named let or static", () => {
  test("awaits an operand named let", async () => {
    async function run(let) {
      return await let;
    }

    expect(await run(Promise.resolve(7))).toBe(7);
  });

  test("awaits an operand named static", async () => {
    async function run(static) {
      return await static;
    }

    expect(await run(Promise.resolve(8))).toBe(8);
  });
});
