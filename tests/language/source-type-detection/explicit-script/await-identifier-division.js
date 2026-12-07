/*---
description: Top-level await division statements in an explicit Script entry
features: [async-await, compat-var]
---*/

var explicitScriptAwaitVar = "global";
const topLevelThis = this;

let await = 10;
let divSideEffect = 0;
await / (divSideEffect = 2);

await /= 2;
const afterDivAssign = await;
await = 10;

let chainedSideEffect = 0;
await / (chainedSideEffect = 5) / 2;

let newlineSideEffect = 0;
await
/ (newlineSideEffect = 3);

let x = 2;
let g = 5;
await /x/g;
const doubleDivQuotient = await /x/g;

describe("explicit Script entry with top-level await divisions", () => {
  test("evaluates statement-leading await division", () => {
    expect(divSideEffect).toBe(2);
  });

  test("applies division assignment to await", () => {
    expect(afterDivAssign).toBe(5);
  });

  test("evaluates chained division after await", () => {
    expect(chainedSideEffect).toBe(5);
  });

  test("evaluates division after await across a line break", () => {
    expect(newlineSideEffect).toBe(3);
  });

  test("evaluates await /x/g as two divisions", () => {
    expect(doubleDivQuotient).toBe(1);
  });

  test("keeps the entry a Script so top-level var stays on globalThis", () => {
    expect(globalThis.explicitScriptAwaitVar).toBe("global");
  });

  test("keeps the entry a Script so top-level this is globalThis", () => {
    expect(topLevelThis).toBe(globalThis);
  });
});
