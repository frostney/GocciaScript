/*---
description: Sloppy-mode interface identifier before division at statement start
features: [compat-non-strict-mode, compat-function]
---*/

describe("sloppy-mode interface identifier before division", () => {
  test("parses statement-leading interface / ... as division in sloppy mode", () => {
    function run(interface) {
      let sideEffect = 0;
      interface / (sideEffect = 4);
      return sideEffect;
    }

    expect(run(10)).toBe(4);
  });

  test("parses statement-leading interface /= ... as division assignment in sloppy mode", () => {
    function run(interface) {
      interface /= 2;
      return interface;
    }

    expect(run(10)).toBe(5);
  });

  test("parses interface / ... in an if consequent as division in sloppy mode", () => {
    function run(interface) {
      let sideEffect = 0;
      if (true) interface / (sideEffect = 4);
      return sideEffect;
    }

    expect(run(10)).toBe(4);
  });

  test("parses chained division after statement-leading interface in sloppy mode", () => {
    function run(interface) {
      let sideEffect = 0;
      interface / (sideEffect = 5) / 2;
      return sideEffect;
    }

    expect(run(10)).toBe(5);
  });

  test("reads /x/g on the line after statement-leading interface as two divisions in sloppy mode", () => {
    function run(interface) {
      const x = 2;
      let calls = 0;
      const g = {
        valueOf() {
          calls += 1;
          return 5;
        },
      };
      interface
      /x/g;
      return calls;
    }

    expect(run(20)).toBe(1);
  });
});
