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

  test("parses type / ... in an if consequent as division", () => {
    let type = 10;
    let sideEffect = 0;
    if (true) type / (sideEffect = 2);

    expect(sideEffect).toBe(2);
  });

  test("parses chained division after statement-leading type", () => {
    let type = 10;
    let sideEffect = 0;
    type / (sideEffect = 5) / 2;

    expect(sideEffect).toBe(5);
  });

  test("reads /x/g on the line after statement-leading type as two divisions", () => {
    let type = 20;
    let x = 2;
    let calls = 0;
    const g = {
      valueOf() {
        calls += 1;
        return 5;
      },
    };
    type
    /x/g;

    expect(calls).toBe(1);
  });
});
