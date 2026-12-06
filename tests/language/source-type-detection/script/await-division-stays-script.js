/*---
description: >
  Top-level await division statements in a detected entry parse as division
  and keep the file a Script (ADR 0140): top-level var stays a global property
  and top-level this remains globalThis.
features: [async-await, compat-var]
---*/

var scriptVarAfterAwaitDivision = "global";
const topLevelThis = this;

let await = 10;
let statementDivSideEffect = 0;
await / (statementDivSideEffect = 2);

await /= 2;
const afterDivAssign = await;
await = 10;

let ifBranchSideEffect = 0;
if (true) await / (ifBranchSideEffect = 1);

await / 2 / 5;

let chainedSideEffect = 0;
await / (chainedSideEffect = 5) / 2;

let newlineSideEffect = 0;
await
/ (newlineSideEffect = 4);

let x = 2;
let g = 5;
await /x/g;
const doubleDivQuotient = await /x/g;
const callArgQuotient = ((v) => v)(await / 2);

describe("top-level await division statements in a detected entry", () => {
  test("evaluates a statement-leading await division", () => {
    expect(statementDivSideEffect).toBe(2);
  });

  test("applies division assignment to a top-level await binding", () => {
    expect(afterDivAssign).toBe(5);
  });

  test("evaluates await division in an if consequent", () => {
    expect(ifBranchSideEffect).toBe(1);
  });

  test("evaluates chained await division with a side effect", () => {
    expect(chainedSideEffect).toBe(5);
  });

  test("evaluates await division across a line break", () => {
    expect(newlineSideEffect).toBe(4);
  });

  test("evaluates await /x/g as two divisions", () => {
    expect(doubleDivQuotient).toBe(1);
  });

  test("evaluates await / 2 in expression position at top level", () => {
    expect(callArgQuotient).toBe(5);
  });

  test("keeps the entry a Script so top-level var stays on globalThis", () => {
    expect(globalThis.scriptVarAfterAwaitDivision).toBe("global");
  });

  test("keeps the entry a Script so top-level this is globalThis", () => {
    expect(topLevelThis).toBe(globalThis);
  });
});
