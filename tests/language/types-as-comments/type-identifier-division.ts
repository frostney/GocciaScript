/*---
description: type as an identifier before division at statement start
features: [types-as-comments]
---*/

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
});
