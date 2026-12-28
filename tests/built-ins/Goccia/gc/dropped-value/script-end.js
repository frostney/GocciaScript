/*---
description: >
  A Script's registers are not roots once the Script has ended: what its top
  level made and dropped does not stay alive while the tests it declared run.
features: [Goccia.gc]
---*/

const SIZE = Math.floor(Goccia.gc.maxBytes * 0.55);
const RUNS = 6;

describe("a Script's dropped value", () => {
  test("is not kept once the Script has ended", () => {
    let refused = 0;
    for (const _ of Array.from({ length: RUNS })) {
      try { new ArrayBuffer(SIZE); } catch (error) { refused++; }
    }
    expect(length).toBe(1);
    expect(refused).toBe(0);
  });
});

// last, so no later instruction of the Script writes the register: the array is a temporary of the initializer, in
// the Script's own registers
const length = [new ArrayBuffer(SIZE)].length;
