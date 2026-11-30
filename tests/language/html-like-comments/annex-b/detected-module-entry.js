/*---
description: >
  ES2026 B.1.1 does not allow HTML-like comments when parsing with the goal
  symbol Module. Under compat-annex-b a detected entry is read with them
  first; its export declaration settles it on Module (ADR 0140), so it is
  parsed again without them (ADR 0222): 2 <!--y is 2 < !(--y) here. Function
  code it creates is Script code and still reads them.
features: [modules, compat-annex-b, Function, unsafe-function-constructor]
---*/

let y = 1;
const comparison = 2 <!--y
;
const topLevelThis = this;

export {};

describe("a detected Module entry under compat-annex-b", () => {
  test("is a Module", () => {
    expect(topLevelThis).toBeUndefined();
  });

  test("reads <!-- as the operators <, ! and --", () => {
    expect(comparison).toBe(false);
    expect(y).toBe(0);
  });

  test("its Function code reads HTML-like comments", () => {
    expect(Function("b", "return 2 <!--b\n")(1)).toBe(2);
  });
});
