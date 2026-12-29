/*---
description: Math.random under the deterministic profile returns the numbers of the config's seed, on every platform
features: [Math.random]
---*/

describe("Math.random of a deterministic run with seed 42", () => {
  test("returns SplitMix64's numbers for that seed", () => {
    expect([Math.random(), Math.random(), Math.random()]).toEqual([
      0.7415648787718233, 0.1599103928769201, 0.27860113025513866,
    ]);
  });

  test("leaves the profile's clock at the epoch", () => {
    expect(Date.now()).toBe(0);
  });
});
