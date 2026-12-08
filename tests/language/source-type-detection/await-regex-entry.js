/*---
description: >
  A top-level statement-leading await followed by a regular expression literal
  still reads as a regular expression and selects Module during source-type
  detection (ADR 0140).
features: [async-await, modules]
---*/

const topLevelThis = this;
let tested = "";
await /x/.test((tested = "x"));

describe("top-level statement-leading await with a regular expression", () => {
  test("evaluates the regular expression operand", () => {
    expect(tested).toBe("x");
  });

  test("selects Module so top-level this is undefined", () => {
    expect(topLevelThis).toBeUndefined();
  });
});
