/*---
description: Sloppy-mode let and interface identifiers before division at statement start
features: [compat-non-strict-mode, compat-function]
---*/

describe("sloppy-mode let and interface identifiers before division", () => {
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
});
