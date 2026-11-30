/*---
description: >
  Without compat-annex-b no parse reads the HTML-like comments of ES2026
  B.1.1 (ADR 0222): in a Script entry, its functions and Function code,
  <!-- is the operators <, ! and --.
features: [Function, unsafe-function-constructor]
---*/

let y = 1;
const comparison = 2 <!--y
;

const functionBody = (b) => {
  return 2 <!--b
  ;
};

describe("HTML-like comments without compat-annex-b", () => {
  test("a Script entry reads <!-- as <, ! and --", () => {
    expect(comparison).toBe(false);
    expect(y).toBe(0);
  });

  test("a function body in the entry reads <!-- as <, ! and --", () => {
    expect(functionBody(1)).toBe(false);
  });

  test("a Function body reads <!-- as <, ! and --", () => {
    expect(Function("b", "return 2 <!--b\n")(1)).toBe(false);
  });
});
