/*---
description: Sloppy-mode let identifier before division at statement start
features: [compat-non-strict-mode, compat-function]
---*/

describe("sloppy-mode let identifier before division", () => {
  test("parses statement-leading let / ... as division in sloppy mode", () => {
    function run(let) {
      let sideEffect = 0;
      let / (sideEffect = 2);
      return sideEffect;
    }

    expect(run(10)).toBe(2);
  });

  test("parses statement-leading let /= ... as division assignment in sloppy mode", () => {
    function run(let) {
      let /= 2;
      return let;
    }

    expect(run(10)).toBe(5);
  });

  test("parses let / ... in an if consequent as division in sloppy mode", () => {
    function run(let) {
      let sideEffect = 0;
      if (true) let / (sideEffect = 2);
      return sideEffect;
    }

    expect(run(10)).toBe(2);
  });

  test("parses chained division after statement-leading let in sloppy mode", () => {
    function run(let) {
      let sideEffect = 0;
      let / (sideEffect = 5) / 2;
      return sideEffect;
    }

    expect(run(10)).toBe(5);
  });

  test("reads /x/g on the line after statement-leading let as two divisions in sloppy mode", () => {
    function run(let) {
      const x = 2;
      let calls = 0;
      const g = {
        valueOf() {
          calls += 1;
          return 5;
        },
      };
      let
      /x/g;
      return calls;
    }

    expect(run(20)).toBe(1);
  });
});
