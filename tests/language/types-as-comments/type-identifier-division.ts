/*---
description: type as an identifier before division at statement start alongside type alias declarations
features: [types-as-comments]
---*/

type Pair = [number, number];

describe("type as an identifier before division", () => {
  test("parses statement-leading type / ... as division", () => {
    let type = 10;
    let sideEffect = 0;
    type / (sideEffect = 2);

    expect(sideEffect).toBe(2);
  });

  test("parses statement-leading type /= ... as division assignment", () => {
    let type = 10;
    type /= 2;

    expect(type).toBe(5);
  });

  test("still erases type alias declarations", () => {
    const pair: Pair = [1, 2];

    expect(pair).toEqual([1, 2]);
  });
});
