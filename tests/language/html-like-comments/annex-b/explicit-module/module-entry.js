/*---
description: >
  ES2026 B.1.1 does not allow HTML-like comments when parsing with the goal
  symbol Module: with source-type module, compat-annex-b leaves them out, so
  <!-- is the operators <, ! and --.
features: [modules, compat-annex-b]
---*/

let y = 1;
const comparison = 2 <!--y
;

describe("a Module entry under compat-annex-b", () => {
  test("reads <!-- as <, ! and --", () => {
    expect(comparison).toBe(false);
    expect(y).toBe(0);
  });
});
